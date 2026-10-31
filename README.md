# Psi

<p align="center">
  <img src="psi-logo.jpg" alt="Psi logo" width="180">
</p>

A Pi-style coding-agent harness in Scala 3, built on published [llm4s](https://github.com/llm4s/llm4s) and [termflow](https://github.com/llm4s/termflow).

Psi is a product on top of llm4s, not a second LLM SDK. Default tools are `read`, `write`, `edit`, and `bash`.

## Run the harness (step by step)

### 1. Install prerequisites

- **JDK 21+** on `PATH` (or set `JAVA_HOME`)
- **sbt 1.11+** on `PATH` (only needed the first time, to stage the app)
- An API key for at least one provider

Check:

```bash
java -version
sbt --version
```

```powershell
java -version
sbt --version
```

### 2. Open the repo root

All commands below assume you are in the Psi checkout (the directory that contains `psi`, `psi.cmd`, and `build.sbt`).

```bash
cd /path/to/Psi
chmod +x psi
```

```powershell
cd C:\path\to\Psi
```

### 3. Set a provider

Psi picks the first matching API key unless you set `PSI_PROVIDER`. OpenRouter is the usual default.

**Bash / Linux / macOS / Git Bash**

```bash
export OPENROUTER_API_KEY="sk-or-..."
export OPENROUTER_MODEL="anthropic/claude-sonnet-4.5"
```

**PowerShell**

```powershell
$env:OPENROUTER_API_KEY = "sk-or-..."
$env:OPENROUTER_MODEL = "anthropic/claude-sonnet-4.5"
```

**cmd.exe**

```bat
set OPENROUTER_API_KEY=sk-or-...
set OPENROUTER_MODEL=anthropic/claude-sonnet-4.5
```

To pin a named provider instead:

| `PSI_PROVIDER` | Required env |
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
| `ollama-local` | `OLLAMA_BASE_URL` or `OLLAMA_MODEL` |

`LLM4S_PROVIDER` is accepted as an alias for `PSI_PROVIDER`.

### 4. Confirm the launcher

First launch may take a few minutes: `sbt` stages jars under `modules/cli/target/universal/stage`. Later launches skip sbt.

**Bash / Linux / macOS / Git Bash**

```bash
./psi --help
./psi --version
```

**PowerShell or cmd.exe**

```bat
psi.cmd --help
psi.cmd --version
```

You should see `psi 0.1.0-SNAPSHOT` and the flag list. These two commands do not call the model.

### 5. Run one prompt (print mode)

Use this to check tools and the provider without the TUI.

**Bash**

```bash
./psi -p "list files in this directory"
```

**PowerShell / cmd**

```bat
psi.cmd -p "list files in this directory"
```

Add `--json` to emit JSONL events. Add `--no-session` if you do not want a session file.

### 6. Start the interactive harness

**Bash**

```bash
./psi
```

**PowerShell / cmd**

```bat
psi.cmd
```

Type a task and press Enter. The agent can `read` / `write` / `edit` files and run `bash` in the current directory.

Useful TUI commands:

| Command | What it does |
| --- | --- |
| `/help` | Command list |
| `/session` | Session path and token usage |
| `/resume` | List sessions for this directory |
| `/new` | Start a new session |
| `/compact [focus]` | Compress conversation context |
| `/thinking [level]` | Show, cycle, or set thinking |
| `/model [name]` | List or switch provider |
| `/skill:name [args]` | Expand a skill into the prompt |
| `!cmd` | Run a shell command and send stdout to the model |
| `/quit` | Exit |

Enter while a turn is running queues a steer. Escape aborts. Ctrl+C also exits.

### 7. Continue later

Sessions are JSONL files under `~/.psi/agent/sessions/` (on Windows, `%USERPROFILE%\.psi\agent\sessions\`).

```bash
./psi -c
./psi --session <path-or-id>
```

```bat
psi.cmd -c
psi.cmd --session <path-or-id>
```

`-c` / `-r` resume the most recent session for the current directory. `-n "my task"` names a new session.

### Optional: run through sbt

If you prefer not to use the launchers:

```bash
sbt "psi-cli/run -- --help"
sbt "psi-cli/run -- -p \"list files in this directory\""
sbt "psi-cli/run"
```

```powershell
sbt "psi-cli/run -- --help"
sbt "psi-cli/run -- -p ""list files in this directory"""
sbt "psi-cli/run"
```

### Flags

- `-p` / `--print` one-shot prompt
- `--json` JSONL events with print mode
- `--rpc` stdin/stdout JSONL protocol (`prompt`, `get_state`, `get_messages`, `compact`, `new_session`, `abort`, `steer`, `follow_up`, `set_model`, …)
- `-c` / `-r` continue the most recent session for this directory
- `--no-session` ephemeral
- `-n` session name
- `--session` load a session file path or id
- `--fork` fork a session file path or id into a new session

In `--rpc` mode, prompts run in the background while Psi continues reading JSONL
commands. Prompt events stream as they occur and the prompt response is emitted
when the turn finishes, so `abort`, `steer`, and `follow_up` can be sent while a
turn is active.

## Layout

- `modules/core` — tools, JSONL sessions, `AgentSession`, print/RPC
- `modules/tui` — TermFlow interactive UI
- `modules/cli` — `psi` entrypoint
- `psi` / `psi.cmd` / `psi.ps1` — launchers (stage once, then `java`)

Dependencies are Maven Central only: `org.llm4s %% core % 0.3.4` and `org.llm4s %% termflow % 0.4.0`.

## Kleisli graphs

LangGraph-style workflows live in `psi.graph`. Nodes are `Kleisli[Result, S, S]`; the llm4s agent loop stays inside a node (`CodingGraph` is plan then act). This is orchestration, not a second tool runtime.
