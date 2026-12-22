# Stability & Experimental Surfaces

> Atlas is **alpha** overall — see the status banner in the README. This file
> classifies stability *within* the repo so you know what to depend on.

## Stable-ish (core semantic kernel)

The compound-identity model and its primary operations are the most settled part
of Atlas and the intended public surface:

- `atlas.core` — public API facade
- `atlas.registry` — registration, compound identity
- `atlas.query` — query by aspect
- `atlas.ontology` — entity types, data-flow resolution
- `atlas.invariant` (+ `atlas.invariant.dsl.*`) — architectural validation
- `atlas.datalog` — Datascript projection & graph queries
- `atlas.source` — **the way to define a system**: entries in EDN registry
  files, functions naming theirs with `^{:atlas.source/id …}`, loaded with
  `load!`. `atlas.meta-source/pack`, atlas's registry for
  [meta-source](https://github.com/semantic-namespace/meta-source) in the
  editor and CI, is its own library,
  [atlas-meta-source](https://github.com/semantic-namespace/atlas-meta-source). See [docs/source.md](docs/source.md).

APIs may still change before 1.0, but these are exercised by the test suite and
the example apps in `test/app/`.

## Experimental

Usable, but interfaces are unsettled and may move or be extracted into separate
modules. Marked `EXPERIMENTAL` in their namespace docstrings.

### Adapters — moved to [atlas-adapters](https://github.com/semantic-namespace/atlas-adapters)
Bridges to third-party libraries and formats (integrant, tilakone,
port-workflow, spec-qualifier, Overarch, YAML-LD, Allium, Claude Code) are a
separate library, so core carries no optional dependencies.

### Extension ontologies — `atlas.ontology.*`
Higher-level vocabularies beyond the built-in entity types:

- `atlas.ontology.deployment` — deployment snapshots linked to `:atlas/system`
- `atlas.ontology.shapeup` — Shape Up process artifacts
- `atlas.ontology.system` — product/application root of the business-value graph
- `atlas.ontology.allium-rule` — Allium rules carried in the registry, linked to the code that implements them

### LLM / IDE tooling
- `atlas.llm-ide` + `atlas.llm-ide.view` — LLM-facing tools (MCP)
- `atlas.ide` + `atlas.ide.narrative`, `atlas.ide.trace` — IDE-facing tools

`atlas.ide` and `atlas.llm-ide` overlap and are a consolidation candidate.

### Upgrade check — `bb upgrade-check`
Builds a project's registry with two atlas versions and diffs the registries
and the `atlas.llm-ide` tools' answers. Options and report format may change.
See [docs/upgrade-check.md](docs/upgrade-check.md).

### Tooling surfaces
- **UI** — moved to [atlas-ui](https://github.com/semantic-namespace/atlas-ui). Three client generations exist; **v3** (SSE browser) is the
  current direction and is experimental. v1/v2 are older PoCs.
- **Emacs** — moved to [atlas-emacs](https://github.com/semantic-namespace/atlas-emacs); experimental, and `atlas-llm-daemon.sh` is a
  machine-specific example script, not a turnkey tool.
- **dev-tools** (`dev-tools/`) — `atlas.source-tracker` is on-demand only (no file
  watchers), assumes the JVM cwd is the repo root.

## Not part of the published library

- `cloud/` — the team-sync service (separate repo; planned as a paid service).
- `dev/` — monorepo dev harness (not shipped in any JAR).
- `docs/internal/` — internal design notes and working documents.
- [atlas-js](https://github.com/semantic-namespace/atlas-js) — ClojureScript→ES-module build of core, in its own repo.
- [atlas-store](https://github.com/semantic-namespace/atlas-store) and [atlas-review](https://github.com/semantic-namespace/atlas-review) — registry versioning, and the review server and `bb registry` built on it, in their own repos.
