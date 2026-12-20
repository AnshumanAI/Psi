package psi.runtime

import org.llm4s.agent.streaming.AgentEvent
import org.llm4s.agent.{Agent, AgentState, AgentStatus}
import org.llm4s.config.Llm4sConfig
import org.llm4s.llmconnect.LLMConnect
import org.llm4s.llmconnect.LLMClient
import org.llm4s.llmconnect.config.ProviderConfig
import org.llm4s.llmconnect.model.{AssistantMessage, Conversation, UserMessage}
import org.llm4s.model.ModelRegistryService
import org.llm4s.toolapi.ToolRegistry
import psi.PsiError
import psi.graph.{Graph, TurnGraph}
import psi.resources.ResourceLoader
import psi.search.SearchBackend
import psi.session.{LoadedSession, ModelChangeEntry, SessionIds, SessionStore, SessionTree}
import psi.tools.{CodingTools, ToolMode}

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

private[psi] trait RpcSession:
  def isRunning: Boolean
  private[psi] def promptWithStarted(
      text: String,
      onEvent: AgentEvent => Unit,
      onStarted: () => Unit
  ): PsiError.Result[AgentState]
  def steer(text: String): PsiError.Result[Unit]
  def followUp(text: String): PsiError.Result[Unit]
  def clearQueue(): (Vector[String], Vector[String])
  def snapshot: SessionSnapshot
  def modelName: String
  def providerName: String
  def toolMode: ToolMode = ToolMode.ReadOnly
  def thinking: ThinkingLevel
  def state: Option[AgentState]
  def compact(focus: Option[String] = None): PsiError.Result[AgentState]
  def newSession(name: Option[String]): PsiError.Result[Unit]
  def abort(): Unit
  def setThinking(level: ThinkingLevel): Unit
  def cycleThinking: ThinkingLevel
  def setLeaf(id: String): PsiError.Result[Unit]
  def setModel(providerName: String): PsiError.Result[Unit]

final class AgentSession(
    private var client: LLMClient,
    val tools: ToolRegistry,
    val cwd: Path,
    private var provider: ProviderConfig,
    private var namedProvider: String,
    persist: Boolean,
    initial: SessionState,
    private val hooks: TurnGraph.ExtensionHooks = TurnGraph.ExtensionHooks.empty,
    override val toolMode: ToolMode = ToolMode.ReadOnly
) extends RpcSession:
  private var agent         = new Agent(client)
  private val cancelled     = new AtomicBoolean(false)
  private val running       = new AtomicBoolean(false)
  private val lifecycleLock = new AnyRef
  private val stateLock     = new AnyRef
  private var current       = initial

  private def readCurrent[A](f: SessionState => A): A = stateLock.synchronized(f(current))

  private def updateCurrent(f: SessionState => SessionState): Unit = stateLock.synchronized {
    current = f(current)
  }

  private def modifyCurrent[A](f: SessionState => (SessionState, A)): A = stateLock.synchronized {
    val (next, value) = f(current)
    current = next
    value
  }

  private def updateCurrentResult(f: SessionState => PsiError.Result[SessionState]): PsiError.Result[Unit] =
    stateLock.synchronized {
      f(current).map(next => current = next)
    }

  private def whileIdle[A](operation: String)(action: => PsiError.Result[A]): PsiError.Result[A] =
    lifecycleLock.synchronized {
      if running.get() then Left(PsiError.Protocol(s"cannot $operation while agent is running"))
      else action
    }

  def session: Option[LoadedSession] = readCurrent(_.loaded)
  def state: Option[AgentState]      = readCurrent(_.agent)
  def modelName: String              = provider.model
  def providerName: String           = namedProvider
  def isRunning: Boolean             = running.get()

  def snapshot: SessionSnapshot = readCurrent(s => SessionSnapshot(s.loaded, s.agent, modelName, cwd))

  def abort(): Unit = lifecycleLock.synchronized {
    if running.get() then cancelled.set(true)
  }

  def steer(text: String): PsiError.Result[Unit] =
    val q = text.trim
    if q.isEmpty then Left(PsiError.Protocol("empty prompt"))
    else
      updateCurrent(_.enqueueSteer(q))
      Right(())

  def followUp(text: String): PsiError.Result[Unit] =
    val q = text.trim
    if q.isEmpty then Left(PsiError.Protocol("empty prompt"))
    else
      updateCurrent(_.enqueueFollowUp(q))
      Right(())

  def clearQueue(): (Vector[String], Vector[String]) =
    modifyCurrent { state =>
      (state.clearQueue, (state.steering, state.followUp))
    }

  def thinking: ThinkingLevel = readCurrent(_.thinking)

  def setThinking(level: ThinkingLevel): Unit =
    updateCurrent(_.copy(thinking = level))

  def cycleThinking: ThinkingLevel =
    val next = thinking.next
    setThinking(next)
    next

  def treeText: String =
    readCurrent(_.loaded) match
      case None    => "(no session)"
      case Some(l) => SessionTree.render(l.entries, l.leafId)

  def rename(name: String): PsiError.Result[Unit] =
    val trimmed = name.trim
    if trimmed.isEmpty then Left(PsiError.Session("name must not be empty"))
    else
      whileIdle("rename the session") {
        updateCurrentResult { state =>
          state.loaded match
            case None    => Left(PsiError.Session("no session to name"))
            case Some(l) => SessionStore.rename(l, trimmed).map(next => state.copy(loaded = Some(next)))
        }
      }

  def listSessions: PsiError.Result[Vector[LoadedSession]] =
    if persist then SessionStore.list(cwd)
    else Left(PsiError.Session("session history is disabled by --no-session"))

  def resume(ref: String): PsiError.Result[Unit] =
    whileIdle("resume a session") {
      if !persist then Left(PsiError.Session("session history is disabled by --no-session"))
      else
        for
          saved  <- SessionStore.find(cwd, ref)
          loaded <- saved.toRight(PsiError.Session(s"session not found: $ref"))
          agent  <- AgentSession.restoreState(loaded, tools)
        yield updateCurrent(
          _.copy(loaded = Some(loaded), agent = agent, steering = Vector.empty, followUp = Vector.empty)
        )
    }

  def setLeaf(id: String): PsiError.Result[Unit] =
    whileIdle("change the active session branch") {
      updateCurrentResult(state => SessionOps.setLeaf(id).run(state).flatMap(restoreAgentState))
    }

  def fork(atLeaf: Option[String], name: Option[String]): PsiError.Result[Unit] =
    whileIdle("fork the session") {
      updateCurrentResult(state => SessionOps.fork(atLeaf, name).run(state).flatMap(restoreAgentState))
    }

  def cloneBranch(name: Option[String]): PsiError.Result[Unit] =
    whileIdle("clone the session branch") {
      updateCurrentResult(state => SessionOps.cloneBranch(name).run(state).flatMap(restoreAgentState))
    }

  private def restoreAgentState(s: SessionState): PsiError.Result[SessionState] =
    s.loaded match
      case None         => Right(s)
      case Some(loaded) => AgentSession.restoreState(loaded, tools).map(st => s.copy(agent = st))

  def prompt(text: String, onEvent: AgentEvent => Unit = _ => ()): PsiError.Result[AgentState] =
    promptWithStarted(text, onEvent, () => ())

  override private[psi] def promptWithStarted(
      text: String,
      onEvent: AgentEvent => Unit,
      onStarted: () => Unit
  ): PsiError.Result[AgentState] =
    val started = lifecycleLock.synchronized {
      if running.get() then false
      else
        cancelled.set(false)
        running.set(true)
        true
    }
    if !started then Left(PsiError.Protocol("agent is already running"))
    else
      try
        onStarted()
        val initialState     = readCurrent(identity)
        var observedSteering = initialState.steering
        var observedFollowUp = initialState.followUp
        val act: Graph.Node[TurnGraph.TurnState] = Graph.node { t =>
          if t.cancelled() then Left(PsiError.Cancelled())
          else
            runTurn(t.session, t.input, onEvent).map { s =>
              val live        = readCurrent(identity)
              val newSteering = live.steering.drop(observedSteering.size)
              val newFollowUp = live.followUp.drop(observedFollowUp.size)
              observedSteering = live.steering
              observedFollowUp = live.followUp
              t.copy(
                session = s.copy(
                  steering = s.steering ++ newSteering,
                  followUp = s.followUp ++ newFollowUp,
                  steeringMode = live.steeringMode,
                  followUpMode = live.followUpMode,
                  thinking = live.thinking
                )
              )
            }
        }
        TurnGraph
          .compile(TurnGraph.noopCompact, act, Expand.node(cwd, toolMode), hooks)
          .run(TurnGraph.TurnState(initialState, text, () => cancelled.get()))
          .flatMap { t =>
            updateCurrent { live =>
              val lateSteering = live.steering.drop(observedSteering.size)
              val lateFollowUp = live.followUp.drop(observedFollowUp.size)
              t.session.copy(
                steering = t.session.steering ++ lateSteering,
                followUp = t.session.followUp ++ lateFollowUp,
                steeringMode = live.steeringMode,
                followUpMode = live.followUpMode,
                thinking = live.thinking
              )
            }
            t.session.agent.toRight(PsiError.Session("turn produced no agent state"))
          }
      finally lifecycleLock.synchronized(running.set(false))

  def compact(focus: Option[String] = None): PsiError.Result[AgentState] =
    whileIdle("compact the session") {
      compactIdle(focus)
    }

  private def compactIdle(focus: Option[String]): PsiError.Result[AgentState] =
    readCurrent(_.loaded) match
      case None =>
        readCurrent(_.agent) match
          case None => Left(PsiError.Session("no conversation to compact"))
          case Some(a) =>
            val msgs = a.conversation.messages
            if msgs.size < 2 then Left(PsiError.Session("not enough messages to compact"))
            else
              val next = a.copy(conversation = Conversation(msgs.takeRight(4)))
              updateCurrent(_.copy(agent = Some(next)))
              Right(next)
      case Some(loaded) =>
        Compaction
          .run(loaded, (discarded, f) => Right(Compaction.fallbackSummary(discarded, f)), focus)
          .flatMap { next =>
            AgentSession.restoreState(next, tools).map { st =>
              updateCurrent(_.copy(loaded = Some(next), agent = st))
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
    whileIdle("start a new session") {
      if persist then
        SessionStore.create(cwd, name).map { s =>
          updateCurrent(_.copy(loaded = Some(s), agent = None, steering = Vector.empty, followUp = Vector.empty))
        }
      else
        updateCurrent(_.copy(loaded = None, agent = None, steering = Vector.empty, followUp = Vector.empty))
        Right(())
    }

  private def runTurn(
      before: SessionState,
      query: String,
      onEvent: AgentEvent => Unit
  ): PsiError.Result[SessionState] =
    val prior =
      before.agent.orElse {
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
              systemPromptAddition = ResourceLoader.systemAddition(cwd)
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
        val oldMsgs =
          before.agent.map(_.conversation.messages).filter(_.nonEmpty).getOrElse(before.conversation.messages)
        val newMsgs = next.conversation.messages.drop(oldMsgs.size)
        val toWrite =
          if oldMsgs.isEmpty && newMsgs.headOption.forall(!_.isInstanceOf[UserMessage]) then
            UserMessage(firstQuery) +: newMsgs
          else newMsgs
        toWrite
          .foldLeft[PsiError.Result[LoadedSession]](Right(loaded)) { (acc, msg) =>
            acc.flatMap(SessionStore.appendMessage(_, msg))
          }
          .map(Some(_))
      }

  def setModel(providerName: String): PsiError.Result[Unit] =
    whileIdle("change the model") {
      val requested = providerName.trim
      if requested.isEmpty then Left(PsiError.Config("provider name must not be empty"))
      else if !ProviderSelect.Names.contains(requested) then
        Left(PsiError.Config(s"Unknown provider '$requested'. Known: ${ProviderSelect.Names.mkString(", ")}"))
      else
        for
          registry <- Llm4sConfig.modelRegistryService().left.map(err => PsiError.Config(err.formatted))
          given ModelRegistryService = registry
          nextProvider <- ProviderRuntime.load(requested)
          nextClient   <- LLMConnect.getClient(nextProvider).left.map(err => PsiError.Config(err.formatted))
          _            <- persistModelChange(requested, nextProvider.model)
        yield
          client = nextClient
          provider = nextProvider
          namedProvider = requested
          agent = new Agent(client)
    }

  private def persistModelChange(providerName: String, modelId: String): PsiError.Result[Unit] =
    if !persist then Right(())
    else
      readCurrent(_.loaded) match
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
            updateCurrent(_.copy(loaded = Some(next)))
          }

object AgentSession:
  def create(
      cwd: Path,
      persist: Boolean,
      existing: Option[LoadedSession],
      name: Option[String],
      hooks: TurnGraph.ExtensionHooks = TurnGraph.ExtensionHooks.empty,
      toolMode: ToolMode = ToolMode.ReadOnly,
      requestedProvider: Option[String] = None,
      searchBackend: SearchBackend = SearchBackend.Keyword
  ): PsiError.Result[AgentSession] =
    for
      registry <- Llm4sConfig.modelRegistryService().left.map(err => PsiError.Config(err.formatted))
      given ModelRegistryService = registry
      providerName <- ProviderSelect
        .name(sys.env.toMap, requestedProvider)
        .left
        .map(err => PsiError.Config(missingProvider(err)))
      provider <- ProviderRuntime.load(providerName).left.map(err => PsiError.Config(missingProvider(err.formatted)))
      client   <- LLMConnect.getClient(provider).left.map(err => PsiError.Config(err.formatted))
      tools    <- CodingTools.create(cwd, toolMode, searchBackend)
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
        hooks,
        toolMode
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
    s"$detail\nRun psi --doctor for an offline setup check. Choose --provider or set PSI_PROVIDER and the matching API key."
