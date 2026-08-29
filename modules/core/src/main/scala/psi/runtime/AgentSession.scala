package psi.runtime

import org.llm4s.agent.streaming.AgentEvent
import org.llm4s.agent.{ Agent, AgentState, AgentStatus }
import org.llm4s.config.Llm4sConfig
import org.llm4s.context.{ ContextConfig, ContextManager, ConversationTokenCounter }
import org.llm4s.llmconnect.LLMConnect
import org.llm4s.llmconnect.LLMClient
import org.llm4s.llmconnect.config.ProviderConfig
import org.llm4s.llmconnect.model.{ AssistantMessage, Conversation, SystemMessage, UserMessage }
import org.llm4s.model.ModelRegistryService
import org.llm4s.toolapi.ToolRegistry
import psi.PsiError
import psi.resources.ResourceLoader
import psi.session.{ CompactionEntry, LoadedSession, SessionIds, SessionStore }
import psi.tools.CodingTools

import java.nio.file.Path
import java.time.Instant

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
  val client: LLMClient,
  val tools: ToolRegistry,
  val cwd: Path,
  val provider: ProviderConfig,
  persist: Boolean,
  var session: Option[LoadedSession],
  var state: Option[AgentState]
):
  private val agent = new Agent(client)

  def modelName: String = provider.model

  def snapshot: SessionSnapshot = SessionSnapshot(session, state, modelName, cwd)

  def prompt(text: String, onEvent: AgentEvent => Unit = _ => ()): PsiError.Result[AgentState] =
    val query = text.trim
    if query.isEmpty then Left(PsiError.Protocol("empty prompt"))
    else
      val addition = ResourceLoader.systemAddition(cwd)
      val result =
        state match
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
        persistTurn(prev = state, next = next, firstQuery = query).map { persisted =>
          state = Some(next)
          session = persisted
          next
        }
      }

  def compact(): PsiError.Result[AgentState] =
    state match
      case None => Left(PsiError.Session("no conversation to compact"))
      case Some(current) =>
        val budget = math.max(2048, provider.contextWindow - provider.reserveCompletion)
        val before = current.conversation.messages.map(_.content.length).sum
        val managed = for
          counter <- ConversationTokenCounter.forModel(provider.model)
          manager <- ContextManager.create(counter, ContextConfig.default.copy(enableLLMCompression = false), None, None)
          result  <- manager.manageContext(current.toApiConversation, budget)
        yield result
        managed.left.map(err => PsiError.Session(err.formatted))
          .flatMap { managed =>
            val summary =
              s"Compacted conversation from ~$before chars to ${managed.finalTokens} tokens."
            val compactedConv = Conversation(
              managed.conversation.messages.filterNot(_.isInstanceOf[SystemMessage])
            )
            val next = current.copy(conversation = compactedConv)
            val updatedSession =
              session match
                case None => Right(None)
                case Some(s) =>
                  val entry = CompactionEntry(
                    id = SessionIds.next(),
                    parentId = s.lastParentId,
                    timestamp = Instant.now().toString,
                    summary = summary,
                    tokensBefore = before
                  )
                  SessionStore.append(s, entry).map(Some(_))
            updatedSession.map { sess =>
              session = sess
              state = Some(next)
              next
            }
          }

  def lastAssistantText: Option[String] =
    state.flatMap(_.conversation.messages.reverseIterator.collectFirst {
      case m: AssistantMessage if m.content.nonEmpty => m.content
    })

  def newSession(name: Option[String]): PsiError.Result[Unit] =
    state = None
    if persist then SessionStore.create(cwd, name).map(s => session = Some(s))
    else
      session = None
      Right(())

  private def persistTurn(
    prev: Option[AgentState],
    next: AgentState,
    firstQuery: String
  ): PsiError.Result[Option[LoadedSession]] =
    if !persist then Right(session)
    else
      val base =
        session match
          case Some(s) => Right(s)
          case None    => SessionStore.create(cwd, None)

      base.flatMap { current =>
        val oldMsgs = prev.map(_.conversation.messages).getOrElse(Seq.empty)
        val newMsgs =
          if prev.isEmpty then next.conversation.messages
          else next.conversation.messages.drop(oldMsgs.size)
        val toWrite =
          if prev.isEmpty && newMsgs.headOption.forall(!_.isInstanceOf[UserMessage]) then
            UserMessage(firstQuery) +: newMsgs
          else newMsgs
        toWrite.foldLeft[PsiError.Result[LoadedSession]](Right(current)) { (acc, msg) =>
          acc.flatMap(SessionStore.appendMessage(_, msg))
        }.map(Some(_))
      }

object AgentSession:
  def create(
    cwd: Path,
    persist: Boolean,
    existing: Option[LoadedSession],
    name: Option[String]
  ): PsiError.Result[AgentSession] =
    for
      registry <- Llm4sConfig.modelRegistryService().left.map(err => PsiError.Config(err.formatted))
      given ModelRegistryService = registry
      provider <- loadProvider.left.map(err => PsiError.Config(missingProvider(err.formatted)))
      client   <- LLMConnect.getClient(provider).left.map(err => PsiError.Config(err.formatted))
      tools    <- CodingTools.create(cwd)
      session <-
        if !persist then Right(None)
        else
          existing match
            case Some(s) => Right(Some(s))
            case None    => SessionStore.create(cwd, name).map(Some(_))
      state <- existing match
        case Some(s) => restoreState(s, tools)
        case None    => Right(None)
    yield AgentSession(client, tools, cwd, provider, persist, session, state)

  private def loadProvider(using ModelRegistryService) =
    ProviderSelect
      .name(sys.env.toMap)
      .left
      .map(org.llm4s.error.ConfigurationError(_))
      .flatMap(_ => Llm4sConfig.provider(ProviderSelect.Name))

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
       |Set OPENROUTER_API_KEY. Optional: OPENROUTER_MODEL.
       |Example: $$env:OPENROUTER_API_KEY='...'
       |Details: $detail""".stripMargin
