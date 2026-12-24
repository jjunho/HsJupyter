# Repository Guidelines

## Project Structure & Module Organization

HsJupyter is documentation-first while the kernel takes shape. Keep architecture decisions in `docs/architecture.md`, roadmap updates in `docs/roadmap.md`, and contributor process notes in `docs/developer/`. When adding implementation drafts, stage them under clearly named branches and mirror the planned components (`KernelProcess`, `JupyterBridge`, `RuntimeManager`) so the eventual `src/` tree remains predictable. Update diagrams or reference tables alongside the written guidance they support.

## Build, Test, and Development Commands

Linux is the supported platform. Use only the ghcup `recommended` GHC and cabal
toolchain; follow the [build prerequisites](README.md#prerequisites) to set it up.

Use `cabal build lib:hs-jupyter-kernel` for a quick compilation check and
`cabal test unit --test-option="--match=/ModuleName/"` for a targeted test.
For linker overrides and optimization flags, see the
[build performance guide](docs/developer/build-performance.md).

Before opening a PR, run `cabal build all --enable-tests`, `cabal check`, and
`markdownlint docs/**/*.md README.md`. Record extra build flags in the PR.
Prototype scripts (e.g., ZeroMQ harnesses) should live under `.specify/scripts/`
with executable bits set and usage documented.

## Coding Style & Naming Conventions

Follow four-space indentation for Haskell and keep modules under the `HsJupyter.*` namespace. Prefer descriptive, singular record names (`KernelProcessConfig`) and camel-cased constructors. Rely on total, pure functions where possible, and annotate tricky sections with brief Haddock comments. Document formatting choices in the same PR if you introduce new tooling.

## Testing Guidelines

Use `hspec` suites under `test/`, with files such as `RequestRouterSpec.hs`.
Run `cabal test all` before opening a PR and report any failures. CI runs the
legacy suite without blocking until issue #17. For interim prototypes, include
deterministic reproduction steps and expected responses in the PR description.

## Commit & Pull Request Guidelines

Write commit subjects in the imperative mood (`Add runtime manager sketch`) and keep bodies focused on rationale or follow-ups. Reference roadmap checklist items (see `docs/roadmap.md`) or related issues directly in the PR. Each PR should summarise behaviour changes, list any doc updates, and include screenshots or logs for user-visible work. Flag open questions or future tasks as Markdown checklists so reviewers can track them.

## Agent Workflow & Prompt Usage

Codex agents must follow the Specify toolkit prompts before running `/speckit` commands: review the matching files in `.codex/prompts/` (`speckit.specify.md`, `speckit.plan.md`, `speckit.tasks.md`, `speckit.implement.md`) and apply their checklists verbatim. Always invoke the helper scripts under `.specify/scripts/bash/` from the repo root with the documented flags, keep feature branches numbered (`001-name`), and update generated checklists when validation status changes.

## Active Technologies

- **Haskell toolchain**: ghcup `recommended` GHC and cabal
- **Core Libraries**: hint >= 0.9.0 (GHC API), zeromq4-haskell, aeson, katip, stm, cryptonite, optparse-applicative
- **Testing**: hspec >= 2.10 for unit and integration tests
- **Concurrency**: STM for job queues and cancellation tokens
- **Logging**: katip for structured observability
- **Persistence**: In-memory interpreter state via hint InterpreterT monad + filesystem-based kernelspec directories
- **Protocol**: ZeroMQ sockets with HMAC-SHA256 authentication
- **Build System**: Cabal with unoptimized development builds and the default linker
- **CLI**: optparse-applicative for command parsing, directory/filepath for system integration

### Phase-Specific Technologies

- **001-protocol-bridge**: zeromq4-haskell, aeson, bytestring/text, katip, cryptonite for HMAC
- **002-runtime-core**: STM-based concurrency, ResourceGuard with RTS statistics, session state management
- **003-ghc-evaluation**: hint library for GHC integration, TMVar-based cancellation, memory monitoring
- **004-install-cli**: optparse-applicative for CLI parsing, directory/filepath for system integration, unix for platform support

## Recent Changes

- 005-fix-jupyter-kernel-bug: Fixed log level configuration, message delimiter parsing, and the reply signature payload.
- 001-protocol-bridge: Added `zeromq4-haskell` for sockets, `aeson` for JSON, `bytestring`/`text`, and `katip` for structured logging.
