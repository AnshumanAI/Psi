package psi.runtime

import org.llm4s.agent.streaming.AgentEvent
import org.llm4s.agent.{ Agent, AgentState, AgentStatus }
import org.llm4s.config.Llm4sConfig
import org.llm4s.llmconnect.LLMConnect
import org.llm4s.llmconnect.LLMClient
import org.llm4s.llmconnect.config.ProviderConfig
import org.llm4s.llmconnect.model.{ AssistantMessage, Conversation, UserMessage }
import org.llm4s.model.ModelRegistryService
import org.llm4s.toolapi.ToolRegistry
import psi.PsiError
import psi.graph.{ Graph, TurnGraph }
import psi.resources.ResourceLoader
import psi.session.{ LoadedSession, ModelChangeEntry, SessionIds, SessionStore, SessionTree }
import psi.tools.CodingTools

import java.nio.file.Path
import java.time.Instant
import java.util.concurrent.atomic.AtomicBoolean

final case class SessionSnapshot(
  session: Option[LoadedSession],
  state: Option[AgentState],
  model: String,
  cwd: Path
):
  def usageLine: String =
    state
      .map { s =>
        val u = s.usageSummary
        f"↑${u.inputTokens} ↓${u.outputTokens} $$${u.totalCost.setScale(4, BigDecimal.RoundingMode.HALF_UP)}"
      }
      .getOrElse("↑0 ↓0 $0.0000")

final class AgentSession(
  private var client: LLMClient,
  val tools: ToolRegistry,
  val cwd: Path,
  private var provider: ProviderConfig,
  private var namedProvider: String,
  persist: Boolean,
  initial: SessionState,
  private val hooks: TurnGraph.ExtensionHooks = TurnGraph.ExtensionHooks.empty
):
  private var agent     = new Agent(client)
  private val cancelled = new AtomicBoolean(false)
  private val running   = new AtomicBoolean(false)
  private var current   = initial

  def session: Option[LoadedSession] = current.loaded
  def state: Option[AgentState]      = current.agent
  def modelName: String              = provider.model
  def providerName: String           = namedProvider
  def isRunning: Boolean             = running.get()

  def snapshot: SessionSnapshot = SessionSnapshot(session, state, modelName, cwd)

  def abort(): Unit = cancelled.set(true)

  def steer(text: String): PsiError.Result[Unit] =
    val q = text.trim
    if q.isEmpty then Left(PsiError.Protocol("empty prompt"))
    else
      current = current.enqueueSteer(q)
      Right(())

  def followUp(text: String): PsiError.Result[Unit] =
    val q = text.trim
    if q.isEmpty then Left(PsiError.Protocol("empty prompt"))
    else
      current = current.enqueueFollowUp(q)
      Right(())

  def clearQueue(): (Vector[String], Vector[String]) =
    val steering = current.steering
    val follow   = current.followUp
    current = current.clearQueue
    (steering, follow)

  def thinking: ThinkingLevel = current.thinking

  def setThinking(level: ThinkingLevel): Unit =
    current = current.copy(thinking = level)

  def cycleThinking: ThinkingLevel =
    val next = current.thinking.next
    setThinking(next)
    next

  def treeText: String =
    current.loaded match
      case None    => "(no session)"
      case Some(l) => SessionTree.render(l.entries, l.leafId)

  def rename(name: String): PsiError.Result[Unit] =
    val trimmed = name.trim
    if trimmed.isEmpty then Left(PsiError.Session("name must not be empty"))
    else
      current.loaded match
        case None => Left(PsiError.Session("no session to name"))
        case Some(l) =>
          current = current.copy(loaded = Some(l.copy(header = l.header.copy(name = Some(trimmed)))))
          Right(())

  def listSessions: PsiError.Result[Vector[LoadedSession]] =
    SessionStore.list(cwd)

  def setLeaf(id: String): PsiError.Result[Unit] =
    SessionOps.setLeaf(id).run(current).flatMap { s =>
      s.loaded match
        case None =>
          current = s
          Right(())
        case Some(loaded) =>
          AgentSession.restoreState(loaded, tools).map { st =>
            current = s.copy(agent = st)
          }
    }

  def fork(atLeaf: Option[String], name: Option[String]): PsiError.Result[Unit] =
    SessionOps.fork(atLeaf, name).run(current).flatMap(adopt)

  def cloneBranch(name: Option[String]): PsiError.Result[Unit] =
    SessionOps.cloneBranch(name).run(current).flatMap(adopt)

  private def adopt(s: SessionState): PsiError.Result[Unit] =
    s.loaded match
      case None =>
        current = s
        Right(())
      case Some(loaded) =>
        AgentSession.restoreState(loaded, tools).map { st =>
          current = s.copy(agent = st)
        }

  def prompt(text: String, onEvent: AgentEvent => Unit = _ => ()): PsiError.Result[AgentState] =
    cancelled.set(false)
    running.set(true)
    try
      val act: Graph.Node[TurnGraph.TurnState] = Graph.node { t =>
        if t.cancelled() then Left(PsiError.Cancelled())
        else
          runTurn(t.session, t.input, onEvent).map { s =>
            val live = current
            t.copy(
              session = s.copy(
                steering = s.steering ++ live.steering.diff(s.steering),
                followUp = s.followUp ++ live.followUp.diff(s.followUp)
              )
            )
          }
      }
      TurnGraph
        .compile(TurnGraph.noopCompact, act, Expand.node(cwd), hooks)
        .run(TurnGraph.TurnState(current, text, () => cancelled.get()))
        .flatMap { t =>
          current = t.session
          t.session.agent.toRight(PsiError.Session("turn produced no agent state"))
        }
    finally running.set(false)

  def compact(focus: Option[String] = None): PsiError.Result[AgentState] =
    current.loaded match
      case None =>
        current.agent match
          case None => Left(PsiError.Session("no conversation to compact"))
          case Some(a) =>
            val msgs = a.conversation.messages
            if msgs.size < 2 then Left(PsiError.Session("not enough messages to compact"))
            else
              val next = a.copy(conversation = Conversation(msgs.takeRight(4)))
              current = current.copy(agent = Some(next))
              Right(next)
      case Some(loaded) =>
        Compaction
          .run(loaded, (discarded, f) => Right(Compaction.fallbackSummary(discarded, f)), focus)
          .flatMap { next =>
            AgentSession.restoreState(next, tools).map { st =>
              current = current.copy(loaded = Some(next), agent = st)
              st.getOrElse(
                AgentState(
                  conversation = next.conversation,
                  tools = tools,
                  initialQuery = None,
                  status = AgentStatus.Complete
                )
              )
            }
          }

  def lastAssistantText: Option[String] =
    state.flatMap(_.conversation.messages.reverseIterator.collectFirst {
      case m: AssistantMessage if m.content.nonEmpty => m.content
    })

  def newSession(name: Option[String]): PsiError.Result[Unit] =
    if persist then
      SessionStore.create(cwd, name).map { s =>
        current = current.copy(loaded = Some(s), agent = None, steering = Vector.empty, followUp = Vector.empty)
      }
    else
      current = current.copy(loaded = None, agent = None, steering = Vector.empty, followUp = Vector.empty)
      Right(())

  private def runTurn(
    before: SessionState,
    query: String,
    onEvent: AgentEvent => Unit
  ): PsiError.Result[SessionState] =
    val addition = ResourceLoader.systemAddition(cwd)
    val prior =
      before.agent
        .map(_.copy(conversation = before.conversation))
        .orElse {
          val msgs = before.conversation.messages
          if msgs.isEmpty then None
          else
            Some(
              AgentState(
                conversation = before.conversation,
                tools = tools,
                initialQuery = msgs.collectFirst { case UserMessage(c) => c },
                status = AgentStatus.Complete
              )
            )
        }
    val result =
      prior match
        case None =>
          agent
            .runWithEvents(
              query = query,
              tools = tools,
              onEvent = onEvent,
              systemPromptAddition = addition
            )
            .left
            .map(PsiError.Llm.apply)
        case Some(prev) =>
          agent
            .continueConversationWithEvents(
              previousState = prev,
              newUserMessage = query,
              onEvent = onEvent
            )
            .left
            .map(PsiError.Llm.apply)
    result.flatMap { next =>
      persistTurn(before, next, query).map { loaded =>
        before.copy(loaded = loaded, agent = Some(next))
      }
    }

  private def persistTurn(
    before: SessionState,
    next: AgentState,
    firstQuery: String
  ): PsiError.Result[Option[LoadedSession]] =
    if !persist then Right(before.loaded)
    else
      val base =
        before.loaded match
          case Some(s) => Right(s)
          case None    => SessionStore.create(cwd, None)
      base.flatMap { loaded =>
        val oldMsgs = before.agent.map(_.conversation.messages).filter(_.nonEmpty).getOrElse(before.conversation.messages)
        val newMsgs = next.conversation.messages.drop(oldMsgs.size)
        val toWrite =
          if oldMsgs.isEmpty && newMsgs.headOption.forall(!_.isInstanceOf[UserMessage]) then
            UserMessage(firstQuery) +: newMsgs
          else newMsgs
        toWrite.foldLeft[PsiError.Result[LoadedSession]](Right(loaded)) { (acc, msg) =>
          acc.flatMap(SessionStore.appendMessage(_, msg))
        }.map(Some(_))
      }

  def setModel(providerName: String): PsiError.Result[Unit] =
    val requested = providerName.trim
    if requested.isEmpty then Left(PsiError.Config("provider name must not be empty"))
    else if !ProviderSelect.Names.contains(requested) then
      Left(PsiError.Config(s"Unknown provider '$requested'. Known: ${ProviderSelect.Names.mkString(", ")}"))
    else
      for
        registry <- Llm4sConfig.modelRegistryService().left.map(err => PsiError.Config(err.formatted))
        given ModelRegistryService = registry
        nextProvider <- Llm4sConfig.provider(requested).left.map(err => PsiError.Config(err.formatted))
        nextClient   <- LLMConnect.getClient(nextProvider).left.map(err => PsiError.Config(err.formatted))
        _            <- persistModelChange(requested, nextProvider.model)
      yield
        client = nextClient
        provider = nextProvider
        namedProvider = requested
        agent = new Agent(client)

  private def persistModelChange(providerName: String, modelId: String): PsiError.Result[Unit] =
    if !persist then Right(())
    else
      current.loaded match
        case None => Right(())
        case Some(loaded) =>
          val entry = ModelChangeEntry(
            id = SessionIds.next(),
            parentId = loaded.lastParentId,
            timestamp = Instant.now().toString,
            provider = providerName,
            modelId = modelId
          )
          SessionStore.append(loaded, entry).map { next =>
            current = current.copy(loaded = Some(next))
          }

object AgentSession:
  def create(
    cwd: Path,
    persist: Boolean,
    existing: Option[LoadedSession],
    name: Option[String],
    hooks: TurnGraph.ExtensionHooks = TurnGraph.ExtensionHooks.empty
  ): PsiError.Result[AgentSession] =
    for
      registry <- Llm4sConfig.modelRegistryService().left.map(err => PsiError.Config(err.formatted))
      given ModelRegistryService = registry
      providerName <- ProviderSelect.name(sys.env.toMap).left.map(err => PsiError.Config(missingProvider(err)))
      provider     <- Llm4sConfig.provider(providerName).left.map(err => PsiError.Config(missingProvider(err.formatted)))
      client       <- LLMConnect.getClient(provider).left.map(err => PsiError.Config(err.formatted))
      tools        <- CodingTools.create(cwd)
      session <-
        if !persist then Right(None)
        else
          existing match
            case Some(s) => Right(Some(s))
            case None    => SessionStore.create(cwd, name).map(Some(_))
      state <- existing match
        case Some(s) => restoreState(s, tools)
        case None    => Right(None)
    yield
      val cfg = Settings.load(cwd)
      AgentSession(
        client,
        tools,
        cwd,
        provider,
        providerName,
        persist,
        SessionState(
          persist,
          cwd,
          session,
          state,
          steeringMode = cfg.steeringMode,
          followUpMode = cfg.followUpMode,
          thinking = cfg.thinking
        ),
        hooks
      )

  def restoreState(loaded: LoadedSession, tools: ToolRegistry): PsiError.Result[Option[AgentState]] =
    val msgs = loaded.conversation.messages
    if msgs.isEmpty then Right(None)
    else
      Right(
        Some(
          AgentState(
            conversation = loaded.conversation,
            tools = tools,
            initialQuery = msgs.collectFirst { case UserMessage(content) => content },
            status = AgentStatus.Complete
          )
        )
      )

  private def missingProvider(detail: String): String =
    s"""No LLM provider configured.
       |Set PSI_PROVIDER (${ProviderSelect.Names.mkString(", ")})
       |and the matching API key, or set a key and Psi will pick the provider.
       |Examples:
       |  $$env:OPENROUTER_API_KEY='...'
       |  $$env:PSI_PROVIDER='anthropic-main'; $$env:ANTHROPIC_API_KEY='...'
       |  $$env:PSI_PROVIDER='openai-main'; $$env:OPENAI_API_KEY='...'
       |Details: $detail""".stripMargin
