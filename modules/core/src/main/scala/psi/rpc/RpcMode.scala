package psi.rpc

import org.llm4s.agent.streaming.AgentEvent
import org.llm4s.llmconnect.model.{ AssistantMessage, ToolMessage, UserMessage }
import psi.PsiError
import psi.runtime.{ AgentSession, RpcSession }

import java.io.{ BufferedReader, InputStreamReader, PrintStream }
import java.util.concurrent.{ CountDownLatch, ExecutorService, Executors, TimeUnit }
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.Try

object RpcMode:
  def run(session: AgentSession): PsiError.Result[Unit] =
    runInternal(session, new BufferedReader(new InputStreamReader(System.in)), System.out)

  private[psi] def run(session: RpcSession, in: BufferedReader, out: PrintStream): PsiError.Result[Unit] =
    runInternal(session, in, out)

  private def runInternal(session: RpcSession, in: BufferedReader, out: PrintStream): PsiError.Result[Unit] =
    val executor = Executors.newSingleThreadExecutor()
    val promptActive = new AtomicBoolean(false)
    val outputLock = new AnyRef
    val emit: String => Unit = json => outputLock.synchronized {
      out.println(json)
      out.flush()
    }
    try
      var reading = true
      while reading do
        val line = in.readLine()
        if line == null then reading = false
        else if line.trim.nonEmpty then dispatch(session, line.trim, promptActive, executor, emit)
      executor.shutdown()
      executor.awaitTermination(Long.MaxValue, TimeUnit.NANOSECONDS)
      Right(())
    catch
      case _: InterruptedException =>
        executor.shutdownNow()
        Thread.currentThread().interrupt()
        Left(PsiError.Cancelled("RPC loop interrupted"))
      case ex: Exception =>
        executor.shutdownNow()
        Left(PsiError.fromThrowable("RPC loop failed", ex))
    finally
      if !executor.isShutdown then executor.shutdownNow()

  private def dispatch(
    session: RpcSession,
    line: String,
    promptActive: AtomicBoolean,
    executor: ExecutorService,
    emit: String => Unit
  ): Unit =
    Try(ujson.read(line)).toEither match
      case Left(ex) => emit(errorResponse(PsiError.Protocol(s"invalid json: ${ex.getMessage}")))
      case Right(json) =>
        val obj = json.obj
        obj.get("type").flatMap(_.strOpt).getOrElse("") match
          case "prompt" if promptActive.get() =>
            queuePrompt(session, obj) match
              case Left(err)    => emit(errorResponse(err))
              case Right(reply) => emit(reply)
          case "prompt" if promptActive.compareAndSet(false, true) =>
            val started = new CountDownLatch(1)
            try
              executor.execute(() => {
                try
                  handleWith(session, line, emit, () => started.countDown()) match
                    case Left(err)    => emit(errorResponse(err))
                    case Right(reply) => emit(reply)
                finally
                  started.countDown()
                  promptActive.set(false)
              })
              started.await()
            catch
              case ex: InterruptedException =>
                promptActive.set(false)
                Thread.currentThread().interrupt()
                throw ex
              case ex: Exception =>
                promptActive.set(false)
                emit(errorResponse(PsiError.fromThrowable("failed to start prompt", ex)))
          case "prompt" =>
            queuePrompt(session, obj) match
              case Left(err)    => emit(errorResponse(err))
              case Right(reply) => emit(reply)
          case _ =>
            handleWith(session, line, emit) match
              case Left(err)    => emit(errorResponse(err))
              case Right(reply) => emit(reply)

  def handle(session: AgentSession, line: String): PsiError.Result[String] =
    handleWith(session, line, System.out.println)

  private[psi] def handle(session: RpcSession, line: String): PsiError.Result[String] =
    handleWith(session, line, System.out.println)

  private def handleWith(
    session: RpcSession,
    line: String,
    emit: String => Unit,
    onPromptStarted: () => Unit = () => ()
  ): PsiError.Result[String] =
    Try(ujson.read(line)).toEither.left
      .map(ex => PsiError.Protocol(s"invalid json: ${ex.getMessage}"))
      .flatMap { json =>
        val obj = json.obj
        val id  = obj.get("id").flatMap(_.strOpt)
        val tpe = obj.get("type").flatMap(_.strOpt).getOrElse("")
        tpe match
          case "prompt" =>
            val message = obj.get("message").flatMap(_.strOpt).getOrElse("")
            val queued =
              if session.isRunning then
                queuePrompt(session, obj)
              else
                session
                  .promptWithStarted(message, rpcEvents(id, emit), onPromptStarted)
                  .map(_ => response(id, "prompt", success = true))
            queued
          case "steer" =>
            val message = obj.get("message").flatMap(_.strOpt).getOrElse("")
            session.steer(message).map(_ => response(id, "steer", success = true))
          case "follow_up" =>
            val message = obj.get("message").flatMap(_.strOpt).getOrElse("")
            session.followUp(message).map(_ => response(id, "follow_up", success = true))
          case "clear_queue" =>
            val (steering, follow) = session.clearQueue()
            Right(
              response(
                id,
                "clear_queue",
                success = true,
                data = ujson.Obj(
                  "steering" -> ujson.Arr.from(steering),
                  "followUp" -> ujson.Arr.from(follow)
                )
              )
            )
          case "get_state" =>
            val snap = session.snapshot
            Right(
              response(
                id,
                "get_state",
                success = true,
                data = ujson.Obj(
                  "model"          -> snap.model,
                  "provider"       -> session.providerName,
                  "thinkingLevel"  -> session.thinking.label,
                  "isStreaming"    -> session.isRunning,
                  "sessionFile"    -> snap.session.map(s => ujson.Str(s.path.toString)).getOrElse(ujson.Null),
                  "sessionId"      -> snap.session.map(s => ujson.Str(s.header.id)).getOrElse(ujson.Null),
                  "sessionName"    -> snap.session.flatMap(_.header.name).map(ujson.Str(_)).getOrElse(ujson.Null),
                  "leafId"         -> snap.session.flatMap(_.leafId).map(ujson.Str(_)).getOrElse(ujson.Null),
                  "messageCount"   -> snap.state.map(_.conversation.messages.size).getOrElse(0)
                )
              )
            )
          case "get_messages" =>
            val msgs = session.state.toSeq.flatMap(_.conversation.messages).map(messageJson)
            Right(response(id, "get_messages", success = true, data = ujson.Obj("messages" -> ujson.Arr.from(msgs))))
          case "compact" =>
            session.compact().map(_ => response(id, "compact", success = true))
          case "new_session" =>
            session.newSession(None).map(_ => response(id, "new_session", success = true))
          case "abort" =>
            session.abort()
            Right(response(id, "abort", success = true))
          case "set_thinking_level" =>
            val raw = obj.get("level").flatMap(_.strOpt).getOrElse("")
            psi.runtime.ThinkingLevel.fromString(raw) match
              case None => Left(PsiError.Protocol(s"unknown thinking level: $raw"))
              case Some(level) =>
                session.setThinking(level)
                Right(response(id, "set_thinking_level", success = true, data = ujson.Obj("level" -> level.label)))
          case "cycle_thinking_level" =>
            val level = session.cycleThinking
            Right(response(id, "cycle_thinking_level", success = true, data = ujson.Obj("level" -> level.label)))
          case "set_leaf" =>
            val leaf = obj.get("id").flatMap(_.strOpt).getOrElse("")
            session.setLeaf(leaf).map(_ => response(id, "set_leaf", success = true, data = ujson.Obj("leafId" -> leaf)))
          case "set_model" =>
            val name =
              obj.get("provider").flatMap(_.strOpt).orElse(obj.get("model").flatMap(_.strOpt)).getOrElse("").trim
            if name.isEmpty then
              Right(
                response(
                  id,
                  "set_model",
                  success = true,
                  data = ujson.Obj(
                    "provider"  -> session.providerName,
                    "model"     -> session.modelName,
                    "providers" -> ujson.Arr.from(psi.runtime.ProviderSelect.Names)
                  )
                )
              )
            else
              session.setModel(name).map { _ =>
                response(
                  id,
                  "set_model",
                  success = true,
                  data = ujson.Obj("provider" -> session.providerName, "model" -> session.modelName)
                )
              }
          case other =>
            Left(PsiError.Protocol(s"unknown command: $other"))
      }

  private def queuePrompt(session: RpcSession, obj: collection.Map[String, ujson.Value]): PsiError.Result[String] =
    val id = obj.get("id").flatMap(_.strOpt)
    val message = obj.get("message").flatMap(_.strOpt).getOrElse("")
    obj.get("streamingBehavior").flatMap(_.strOpt) match
      case Some("steer")    => session.steer(message).map(_ => response(id, "prompt", success = true))
      case Some("followUp") => session.followUp(message).map(_ => response(id, "prompt", success = true))
      case _ => Left(PsiError.Protocol("agent is running; set streamingBehavior to steer or followUp"))

  private def errorResponse(error: PsiError): String =
    ujson.write(ujson.Obj("type" -> "response", "success" -> false, "error" -> error.formatted))

  private def rpcEvents(id: Option[String], emit: String => Unit)(ev: AgentEvent): Unit =
    val payload = ujson.Obj(
      "type"  -> "event",
      "event" -> ev.getClass.getSimpleName
    )
    id.foreach(v => payload("id") = v)
    ev match
      case AgentEvent.TextDelta(delta, _) =>
        payload("delta") = delta
      case AgentEvent.ToolCallStarted(_, name, args, _) =>
        payload("toolName") = name
        payload("args") = args
      case _ => ()
    emit(ujson.write(payload))

  private def response(id: Option[String], command: String, success: Boolean, data: ujson.Value = ujson.Null): String =
    val obj = ujson.Obj(
      "type"    -> "response",
      "command" -> command,
      "success" -> success
    )
    id.foreach(v => obj("id") = v)
    if data != ujson.Null then obj("data") = data
    ujson.write(obj)

  private def messageJson(message: org.llm4s.llmconnect.model.Message): ujson.Value =
    message match
      case UserMessage(content) =>
        ujson.Obj("role" -> "user", "content" -> content)
      case AssistantMessage(contentOpt, toolCalls) =>
        ujson.Obj(
          "role"      -> "assistant",
          "content"   -> contentOpt.getOrElse(""),
          "toolCalls" -> toolCalls.size
        )
      case ToolMessage(content, toolCallId) =>
        ujson.Obj("role" -> "tool", "content" -> content, "toolCallId" -> toolCallId)
      case other =>
        ujson.Obj("role" -> other.role.name, "content" -> other.content)
