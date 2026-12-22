> **Status: Proof of Concept (Alpha)**
>
> Atlas is in early development. APIs may change. Feedback welcome!

# Atlas

> "There is no reason to limit our specifications to what we can prove, yet that is primarily what type systems do. There is so much more we want to communicate and verify about our systems."
>
> — [clojure.org/about/spec](https://clojure.org/about/spec#_expressivity_proof)

A semantic registry for software architecture. Describe your system's components, functions, and relationships using **compound identities** (sets of semantic aspects), then query, validate, and visualize your architecture as a single queryable graph.


## The Problem

Understanding, maintaining, and communicating system design are constant challenges in any medium-to-large project. Complexity grows with every new feature, rule, or condition, eventually overwhelming developers with unmanageable cognitive load.

In most software systems, "identity" is bound to **place** - a thing's name implies where it lives (folder, file, namespace, memory address). This is an accident of hardware history, not a conceptual necessity.

What if identity was determined by **semantics** - what something means and how it relates to other things?

## What Atlas Does

Atlas offers a semantic registry and tooling layer for software architecture: you describe any system entities,  like components, functions, endpoints, protocols,  business concepts ...  as **compound identities** (sets of aspects) plus structured properties - without thinking about implementation details.

```clojure
;; registry/functions.edn: what the function is, as data
{:fn/validate-token                         ; dev-id (for humans)
 {:atlas/type :atlas/execution-function     ; entity type
  :atlas/aspects #{:domain/auth             ; semantic aspects
                   :operation/validate
                   :tier/service}
  :execution-function/context [:auth/token]
  :execution-function/response [:auth/valid? :auth/user-id]
  :execution-function/deps #{:component/oauth-provider}}}
```

```clojure
;; src/app/auth.clj: the code stays a plain defn, naming its entity
(defn ^{:atlas.source/id :fn/validate-token} validate-token
  [{:auth/keys [token]}]
  ...)
```

From this registry, Atlas can:
- **Query** - Find all entities in `:domain/auth`, all `:tier/service` functions, etc.
- **Validate** - Check that data flows are satisfiable, dependencies exist, tiers are respected
- **Visualize** - Explore the semantic graph interactively
- **Document** - Generate architecture docs from the registry
- **Diff** - Compare with previous registry version

It's a **data-first approach** where the system's structure is queryable, visualizable, and validated via a shared ontology - rather than hard-coded diagrams or ad-hoc documentation.

## Technical Approach

Atlas embraces Clojure namespaced keywords (like `clojure.spec`) and depends on a mutable global registry (also like `clojure.spec`). Beyond that, Atlas pursues two intents:

1. **Entities as Datalog facts** - Represent your system entities (functions, components, endpoints, etc.) as Datalog facts, making them queryable via Datalog.

2. **Semantics as Datalog facts** - Represent semantic relations as Datalog facts, so entities and their meanings become a single queryable graph.

Every identity and relation lives in a global registry that can be translated into a graph database, queryable via Datalog.

## Defining a System

A system is defined in **EDN files under `registry/`**, and the code that
implements it stays plain Clojure, naming its entity with one metadata key.
The files are the definition; two things read them:

- **[meta-source](https://github.com/semantic-namespace/meta-source)**, with
  atlas's pack, reads them without running anything: in the editor (hover,
  `M-.` to an entry or its function, `M-?` for what uses it, problems as you
  type) and in CI (`meta-source check --fail-on error`).
- **`atlas.source/load!`** reads them at startup and registers each entity
  with its var, so the REPL, invariants and every tool answer from the same
  registry.

The pieces:

- **`registry/*.edn`**: maps of dev-id to entry, with `:atlas/type`,
  `:atlas/aspects` and the entity's properties. People and LLMs write them.
  An entry adds to whatever else describes the same id: several files may
  describe one entity, each giving the keys it owns. Their facts merge per
  key, aspects are unioned, and two values for one key are a conflict that
  names both places, never last-write-wins
  (see [Sources](docs/source.md#sources-and-how-they-merge)).
- **The code**: `^{:atlas.source/id :fn/validate-token}` on a plain `defn`.
  Nothing else changes and nothing requires atlas, so clj-kondo, clojure-lsp,
  docstrings and the REPL work as before, and a team can adopt it one
  function at a time.
- **`meta-source.edn`**, at the project root, enables atlas's pack,
  `atlas.meta-source/pack` from
  [atlas-meta-source](https://github.com/semantic-namespace/atlas-meta-source).
  meta-source then cross-references the registry with everything else it
  reads (integrant, spec, malli, Pathom, re-frame and the other
  [meta-source-packs](https://github.com/semantic-namespace/meta-source-packs)),
  and checks atlas's invariants as rules.

Both catch a registry that doesn't hold together: conflicting files, a var
naming an entity no file defines, an execution function with no var.
meta-source reports them as errors; `load!` refuses to register.

![Defining a system: an EDN entry, the defn that names it, meta-source checking both](docs/images/atlas-the-way.gif)

*An execution function with an entry and no defn naming it is marked; naming
it in the defn clears the mark; the describe buffer shows its entry, its
function, what it reads, returns and depends on, and what uses it.*

The same works for **JavaScript and TypeScript** code that implements or
calls entities: a declaration names its id in its JSDoc,
`/** @atlas.source/id :endpoint-call/order */`, and meta-source's JavaScript
reader indexes it. [atlas-js](https://github.com/semantic-namespace/atlas-js)
adds a pack checking a service's calls against the endpoints of another
service's registry
([its README](https://github.com/semantic-namespace/atlas-js#meta-source-pack-endpoint-calls)).

![VS Code: one registry, a Clojure and a TypeScript implementation](https://github.com/semantic-namespace/meta-source/blob/main/docs/images/vscode-polyglot.gif?raw=true)

`registry/register!` stays the registry's own API, for the REPL, for tests,
and for code that generates entities; meta-source also reads `register!`
calls written as data. A project defines its system in files.

## Quick Start

### Installation

Add to your `deps.edn`:


```clojure
{:deps {io.github.semantic-namespace/atlas {:mvn/version "0.1.16"}}}
```


### Basic Usage

```clojure
;; registry/system.edn
{:component/database
 {:atlas/type :atlas/structure-component
  :atlas/aspects #{:tier/foundation :domain/storage}
  :component/provides [:db/query :db/transact]}

 :fn/get-user
 {:atlas/type :atlas/execution-function
  :atlas/aspects #{:domain/users :tier/service}
  :execution-function/context [:user/id]
  :execution-function/response [:user/data]
  :execution-function/deps #{:component/database}}

 :endpoint/get-user
 {:atlas/type :atlas/interface-endpoint
  :atlas/aspects #{:domain/users :tier/api :http/get}
  :interface-endpoint/context [:http/path-params]
  :interface-endpoint/response [:http/response]
  :interface-endpoint/deps #{:fn/get-user}}}
```

```clojure
;; src/app/users.clj
(ns app.users)

(defn ^{:atlas.source/id :fn/get-user} get-user
  [{:user/keys [id]}]
  {:user/data {:id id}})
```

Check it, with no REPL, in the editor and in CI:

```clojure
;; meta-source.edn: registry/ and src/ are read by default
{:packs {atlas.meta-source/pack {}}
 :deps {io.github.semantic-namespace/atlas-meta-source
        {:git/url "https://github.com/semantic-namespace/atlas-meta-source" :git/sha "<sha>"}}}
```

```sh
bbin install io.github.semantic-namespace/meta-source
meta-source check --brief       # where the files and the code disagree
meta-source uses :fn/get-user   # what names it, and what calls its var
```

Load it at startup, to query it from the running system:

```clojure
(require '[atlas.ontology :as ont]
         '[atlas.source :as source]
         '[atlas.registry :as registry]
         '[atlas.query :as query]
         'app.users)

(ont/register-entity-types!)
(source/load! ["registry/system.edn"] '[app.users])
```

### Querying

```clojure
;; Find all entities in auth domain
(query/find-by-aspect @registry/registry :domain/auth)

;; Find by multiple aspects
(query/find-by-aspect @registry/registry #{:domain/users :tier/service})

;; Get an entity's semantic identity
(first (query/find-by-dev-id @registry/registry :fn/get-user))
;; => #{:atlas/execution-function :domain/users :tier/service}
```

### Checking Invariants

```clojure
(require '[atlas.invariant :as inv])

;; Check all architectural invariants
(inv/check-all)

;; Get human-readable report
(inv/report)
```

## Core Concepts

### Compound Identity

Every entity has a **compound identity** - a set of qualified keywords:

```clojure
#{:atlas/execution-function :domain/auth :operation/validate :tier/service}
```

This set **is** the entity's semantic meaning. It enables:
- Multi-dimensional querying (find by any aspect combination)
- Semantic similarity (how related are two entities?)
- Architectural reasoning (what domains touch what tiers?)

### Entity Types

Built-in types (register your own with `:atlas/type`):
- `:atlas/execution-function` - Business logic functions
- `:atlas/interface-endpoint` - API endpoints
- `:atlas/structure-component` - Infrastructure components
- `:atlas/data-schema` - Data structures
- `:atlas/interface-protocol` - Protocols/interfaces

### Data Flow

Functions declare what data they consume and produce:

```clojure
{:execution-function/context [:user/id :auth/token]   ; inputs
 :execution-function/response [:user/data :user/roles] ; outputs
 :execution-function/deps #{:component/db}}            ; dependencies
```

Atlas validates that every input is produced somewhere and every output is consumed or terminal.

### Tiers

Standard architectural tiers:
- `:tier/foundation` - Components (DB, cache, external APIs)
- `:tier/service` - Business logic functions
- `:tier/api` - HTTP endpoints

Atlas enforces tier boundaries (services can't skip to foundation, etc.).

## Repositories

atlas is kept thin: this repo is the registry and its ontologies, and each
tool is a library of its own, so a project plugs in only what it uses.

| Repo | What it is | Depends on |
|---|---|---|
| **atlas** (this repo) | `core/`: registry, query, invariants, datalog, ontologies, `atlas.source`. `dev-tools/`: source tracking | |
| [atlas-meta-source](https://github.com/semantic-namespace/atlas-meta-source) | `atlas.meta-source/pack`: the registry files and code read by [meta-source](https://github.com/semantic-namespace/meta-source), in the editor and CI | atlas, meta-source |
| [atlas-js](https://github.com/semantic-namespace/atlas-js) | core compiled to an ES module, and a meta-source pack for JS/TS endpoint calls | atlas |
| [atlas-adapters](https://github.com/semantic-namespace/atlas-adapters) | to and from other formats and libraries: Overarch, YAML-LD/JSON-LD, Allium, integrant, tilakone and others | atlas |
| [atlas-store](https://github.com/semantic-namespace/atlas-store) | a registry's versions recorded in git or GitHub | nothing |
| [atlas-review](https://github.com/semantic-namespace/atlas-review) | the PR review server, and `bb registry` / `bb registry-mcp` over a store | atlas, atlas-store |
| [atlas-ui](https://github.com/semantic-namespace/atlas-ui) | browser-based visual explorer (PoC) | atlas |
| [atlas-emacs](https://github.com/semantic-namespace/atlas-emacs) | Emacs over CIDER: browse, query, author; the LLM-driven Emacs daemon (PoC) | atlas, at runtime |

Each pins atlas by sha and has its own CI.

### Visual explorer (PoC)

`(atlas.atlas-ui.server/start!)` from the REPL that holds the registry, with
[atlas-ui](https://github.com/semantic-namespace/atlas-ui) on the classpath:
graph, aspect and entity maps, and an SSE browser that follows the editor.

### Emacs (PoC)

![Emacs transient menu](https://github.com/user-attachments/assets/1af2d36d-6fb9-44b8-b77d-2b262e396da0)

With [atlas-emacs](https://github.com/semantic-namespace/atlas-emacs), explore
the registry of the connected REPL:

```elisp
(add-to-list 'load-path "/path/to/atlas-emacs")
(require 'atlas)
;; M-x atlas opens the transient menu
```

Entity browsing, data flow tracing, invariant checking, completion. For the
registry files and code without a REPL, use meta-source's `meta-source.el`.

## Documentation

- [Getting Started](docs/getting-started.md) - 5-minute tutorial
- [Core Concepts](docs/concepts.md) - Detailed concept explanations
- [API Reference](docs/api-reference.md) - Function reference
- [Examples](docs/examples.md) - Annotated example registries
- [Sources](docs/source.md) - Defining a system: registry files, how they merge, `^{:atlas.source/id …}`, loading, meta-source

## Example Applications

See `test/app/` for complete examples:
- `calendar_availability.clj` - Calendar system with OAuth, users, events
- `cart.clj` - Shopping cart with sessions, payments
- `pet_shop.clj` - Multi-domain system with external integrations

## Development

### Core Library

```bash
# Start REPL with everything loaded
clojure -M:dev

# Run tests
clojure -M:test

# Build JAR
clojure -T:build jar
```

## License

MIT - See [LICENSE](LICENSE)

## Status & Roadmap

This is an early proof-of-concept exploring semantic approaches to architecture description. Current limitations:

- API stability not guaranteed
- Documentation in progress
- Tooling (UI, Emacs) is experimental
- Performance not yet optimized for large registries

Feedback, ideas, and contributions welcome!
