# Psi

<p align="center">
  <img src="psi-logo.jpg" alt="Psi logo" width="180">
</p>

A local coding-agent harness in Scala 3, built on [llm4s](https://github.com/llm4s/llm4s) and [TermFlow](https://github.com/llm4s/termflow). Use it as an interactive terminal app, a one-shot CLI, or a JSONL subprocess.

## Quickstart

Use **JDK 21+** on `PATH` or set `JAVA_HOME`. From source, also install **sbt 1.11+**; the launcher stages the app on first use. A packaged ZIP only needs Java.

Run Psi from the directory you want the agent to work in. From this checkout:

```powershell
.\psi.cmd --doctor --provider ollama-local
.\psi.cmd --provider ollama-local -p "Explain the structure of this repository"
.\psi.cmd --provider ollama-local --tools workspace
```

```bash
bash ./psi --doctor --provider ollama-local
bash ./psi --provider ollama-local -p "Explain the structure of this repository"
bash ./psi --provider ollama-local --tools workspace
```

The first command is an offline setup check. It does not try to connect to Ollama or require any API keys. For a prompt you need a running local Ollama model (`--provider ollama-local`) or a configured hosted provider. Replace `ollama-local` with your provider name to check its environment settings.

### Providers

Choose a provider for one invocation with `--provider NAME`, or set `PSI_PROVIDER` (`LLM4S_PROVIDER` is an alias). Otherwise Psi picks the first configured provider in the order shown below. Set the provider's model override, such as `OPENROUTER_MODEL` or `OLLAMA_MODEL`, before launching.

| Provider | Environment |
| --- | --- |
| `openrouter-main` | `OPENROUTER_API_KEY` |
| `anthropic-main` | `ANTHROPIC_API_KEY` |
| `openai-main` | `OPENAI_API_KEY` |
| `gemini-main` | `GOOGLE_API_KEY` or `GEMINI_API_KEY` |
| `azure-main` | `AZURE_API_KEY` plus `AZURE_API_BASE` or `AZURE_ENDPOINT` |
| `deepseek-main` | `DEEPSEEK_API_KEY` |
| `mistral-main` | `MISTRAL_API_KEY` |
| `cohere-main` | `COHERE_API_KEY` |
| `zai-main` | `ZAI_API_KEY` |
| `ollama-local` | No key; `OLLAMA_BASE_URL` or `OLLAMA_MODEL` also enables autodetection. Defaults: `http://localhost:11434`, `llama3.2`. |

### Tool access

| Flag | Agent tools |
| --- | --- |
| `--tools read-only` (default) | List directories (`ls`), read files (`read`), and search code (`search_code`) in the workspace |
| `--tools workspace` | Also create, overwrite, and edit workspace files (`write`, `edit`) |
| `--tools shell` | Also run non-interactive shell commands (`bash` on Unix, `cmd.exe` on Windows) |

Choose the least access the task needs. **Shell access is not sandboxed**: commands run as your user with the inherited environment and can act outside the workspace. Psi does not ask for per-command approval in this mode. It is opt-in per invocation, including in RPC and print modes. Run Psi from a trusted workspace; project rules, selected skills, memory, and tool results can be sent to the selected model. `--no-session` disables on-disk transcripts, not provider requests.

### Code search

Use `--search` directly with no chat API key or session, or let the agent call `search_code` in any tool mode:

```powershell
.\psi.cmd --search 'SessionStore'
.\psi.cmd --search 'restore a saved conversation' --search-path modules/core
```

On Unix, use `bash ./psi` in place of `.\psi.cmd`. Keyword search ranks filenames, identifiers, and text, and returns workspace-relative file and line ranges with short previews. Use exact text search when you need every occurrence rather than a ranked shortlist. Git worktrees use `git` on `PATH` to find tracked and nonignored untracked files; plain folders use local `.gitignore` rules. Both skip links, common generated folders and secret filenames, and non-source/binary files. Results are capped and marked partial if a work limit is reached.

For semantic matches without a remote embedding API, start a local Ollama server, install the embedding model once, then opt in:

```powershell
ollama pull qwen3-embedding:0.6b
.\psi.cmd --search 'where are old chats reopened' --search-backend ollama
.\psi.cmd --provider openrouter-main --search-backend ollama
```

The last command still uses OpenRouter for chat. It uses only `127.0.0.1:11434` for embeddings, and never sends the entire index to OpenRouter. Snippets returned to a hosted chat model are tool results, just like file reads. Semantic search reuses embeddings during the current Psi process; a cold search or unavailable Ollama can yield partial results or a labeled keyword fallback. Use `--search-path` to narrow large searches.

## Interactive use

Type a prompt and press Enter. Page Up/Page Down scroll the transcript and End returns to the latest output. Submitting while a turn is running queues steering for the next turn boundary. Escape requests cancellation; it does not immediately terminate an in-flight provider call.

| Command | What it does |
| --- | --- |
| `/help` | Show commands |
| `/session` | Show the session file, tool mode, and usage |
| `/resume [id]` | List saved chats or open one and restore its transcript |
| `/new [name]`, `/name <name>` | Start or rename a chat |
| `/tree [id]`, `/fork [id]`, `/clone` | Inspect branches, switch branches, or copy a branch to a new chat |
| `/compact [focus]` | Replace older context with a local summary |
| `/model [provider]` | Show or switch providers |
| `/memory` | Show editable notes for this workspace |
| `/skill:name [args]` | Expand a skill into the prompt |
| `!command` | Run a shell command and add its output to the prompt; requires `--tools shell` |
| `/quit` or Ctrl+C | Exit |

### Sessions and memory

- Sessions are JSONL files under `~/.psi/agent/sessions/` (Windows: `%USERPROFILE%\.psi\agent\sessions\`). Use `-c` or `-r` to continue the most recent chat for the current directory, `--session <id-or-path>` to open a specific chat, or `--fork <id-or-path>` to copy it. Pass `-n "my task"` to name a new or forked chat.
- Put project rules in `AGENTS.md` or `PSI.md`. Put reusable skills in `.psi/skills/<name>/SKILL.md` and prompt templates in `.psi/prompts/<name>.md`, then invoke them with `/skill:<name>` or `/<name>`.
- Edit `.psi/memory.md` to keep durable decisions and notes for this workspace. New chats include up to 16 KiB of those notes. Use `/memory` to inspect what would be loaded and `/new` to start a chat with updated notes. Keep credentials and other sensitive information out of the file.

## Print and RPC modes

Use `-p` / `--print` for a single prompt and `--json` for JSONL events. Use `--rpc` for UTF-8 JSONL on stdin/stdout. Supply a string `id` to correlate responses:

```powershell
'{"type":"get_state","id":"setup"}' | .\psi.cmd --rpc --provider ollama-local --no-session
```

```bash
printf '%s\n' '{"type":"get_state","id":"setup"}' | bash ./psi --rpc --provider ollama-local --no-session
```

The `prompt` request takes `message`. Psi streams events during a turn and sends a response at the end; `steer`, `follow_up`, and `abort` can be sent meanwhile. Other requests include `get_messages`, `new_session`, `compact`, `set_leaf` (with `leafId`), and `set_model`. Malformed requests receive errors without closing the connection.

## Build and package

Run `sbt test` for the offline Scala test suite. Run `sbt "psi-cli/stage"` after updating a staged checkout. Build a standalone archive with `sbt "psi-cli/Universal/packageBin"`; the ZIP is under `modules/cli/target/universal/`. After extraction, use `bin/psi` on Unix or `bin\psi.cmd` on Windows. The build pipeline tests the packaged launchers on Linux and Windows.

## Layout

- `modules/core` — tools, JSONL sessions, `AgentSession`, print/RPC
- `modules/tui` — TermFlow interactive UI
- `modules/cli` — `psi` entrypoint
- `psi` / `psi.cmd` / `psi.ps1` — launchers (stage once, then `java`)

Dependencies are Maven Central only: `org.llm4s %% core % 0.3.4` and `org.llm4s %% termflow % 0.4.0`.

Psi is currently a local harness, not a hosted platform. Per-action approvals, interactive PTYs, diff review, MCP, delegated agents, and scheduled runs are future milestones; there is no desktop app or messaging gateway.
