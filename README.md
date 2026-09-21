# Psi

<p align="center">
  <img src="psi-logo.jpg" alt="Psi logo" width="180">
</p>

A Pi-style coding-agent harness in Scala 3, built on published [llm4s](https://github.com/llm4s/llm4s) and [termflow](https://github.com/llm4s/termflow).

Psi is a product on top of llm4s, not a second LLM SDK. Default tools are `read`, `write`, `edit`, and `bash`.

## Requirements

- JDK 21+
- sbt 1.11+
- An API key for at least one llm4s provider

## Configure

Set `PSI_PROVIDER` to a named block, or just set the matching API key (first match wins: OpenRouter, Anthropic, OpenAI, Gemini, Azure, DeepSeek, Mistral, Cohere, Z.ai, Ollama).

```powershell
$env:OPENROUTER_API_KEY = "sk-or-..."
$env:OPENROUTER_MODEL = "anthropic/claude-sonnet-4.5"
```

```powershell
$env:PSI_PROVIDER = "anthropic-main"
$env:ANTHROPIC_API_KEY = "sk-ant-..."
```

```powershell
$env:PSI_PROVIDER = "openai-main"
$env:OPENAI_API_KEY = "sk-..."
```

Other named providers: `gemini-main`, `azure-main`, `deepseek-main`, `mistral-main`, `cohere-main`, `zai-main`, `ollama-local`.

## Run

```powershell
sbt "psi-cli/run --help"
sbt "psi-cli/run --version"
sbt "psi-cli/run -p ""list files in this directory"""
sbt "psi-cli/run"
```

Flags:

- `-p` / `--print` one-shot prompt
- `--json` JSONL events with print mode
- `--rpc` stdin/stdout JSONL protocol (`prompt`, `get_state`, `get_messages`, `compact`, `new_session`, `abort`)
- `-c` / `-r` continue the most recent session for this directory
- `--no-session` ephemeral
- `-n` session name

Sessions are JSONL files under `~/.psi/agent/sessions/`.

## Layout

- `modules/core` — tools, JSONL sessions, `AgentSession`, print/RPC
- `modules/tui` — TermFlow interactive UI
- `modules/cli` — `psi` entrypoint

Dependencies are Maven Central only: `org.llm4s %% core % 0.3.4` and `org.llm4s %% termflow % 0.4.0`.

## Kleisli graphs

LangGraph-style workflows live in `psi.graph`. Nodes are `Kleisli[Result, S, S]`; the llm4s agent loop stays inside a node (`CodingGraph` is plan then act). This is orchestration, not a second tool runtime.
