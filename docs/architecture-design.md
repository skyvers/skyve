# Skyve Architecture & Design

## 1. Why Skyve Exists

AI can now generate code at extraordinary speed. But speed without structure produces sprawl — thousands of lines of procedural code that no human (and no AI) can confidently reason about, validate, or secure. The bottleneck in 2026 is not writing code; it's **knowing that what was written is correct, secure, and maintainable**.

Skyve was designed for exactly this constraint — long before AI agents made it urgent. The core insight: **the nature of your data implies the system required to maintain it**. Instead of generating mountains of code to handle persistence, security, UI, search, and content for every entity, you *declare* a domain model in concise XML metadata. Skyve interprets that declaration at runtime — validating it exhaustively, enforcing security universally, rendering UIs across multiple targets, and managing schema evolution — all from that single source of truth.

This is not a legacy low-code platform. Skyve is a **metadata engine with a compiler-grade validation pipeline**. Every declaration is statically verified before deployment. When you need custom behaviour, you drop into Java with full framework support — but only at the exact point of divergence, not across the entire surface area.

The result: whether a human or an AI writes the metadata, the system guarantees correctness at build time, security at runtime, and maintainability over the life of the application.

### Design Principles

Six principles govern every architectural decision:

| Principle | What It Means | Developer Impact |
|-----------|--------------|-----------------|
| **Parsimony** | Only the minimum information required to declare a system should be needed to build it. Intelligent defaults fill the gaps. | You write less. Far less. No HTML, no JavaScript, no SQL — unless you choose to. |
| **Authority** | Each element of declaration is authoritative — it exists in exactly one place. | No contradictions. No shotgun changes across layers. A single business concept lives in a single document package. |
| **Independence** | Application declarations are independent of platform, database, device, and browser. | Move between databases, switch rendering targets, or deploy to new infrastructure without refactoring. |
| **Security** | Best-practice security cannot be compromised by simple error or omission. Permissions are declarative, not programmatic. | You cannot accidentally expose data. Row-level scoping, CRUD permissions, and action privileges are enforced transparently. |
| **Scalability** | Declarations must not limit future growth. Best-practice data techniques are applied transparently. | Normalised schemas, proper transaction demarcation, and connection management happen automatically. |
| **Maintainability** | Changes are made with minimum effort and minimum risk, backed by extensive validation. | Skyve validates the entire metadata model on every build. Change impact analysis is immediate and exhaustive. |

A seventh implicit principle — **Exit** — ensures that all data remains accessible in open formats and that the system declaration is self-describing, enabling replacement or incorporation into other systems at end-of-life.

### What This Means In Practice

Whether a human developer or an AI agent is building the application:

1. **Declares a document** (business entity) in XML — attributes, relations, constraints, and a business key.
2. **Gets a complete application immediately** — Skyve generates default list views, edit views, CRUD actions, security enforcement, full-text search, and persistence with no additional effort.
3. **Overrides only where needed** — custom views, bizlet lifecycle hooks, actions, and interceptors refine behaviour at the precise point of divergence.
4. **Never maintains generated code** — domain classes are regenerated on every metadata change; custom code lives in bizlets, actions, and extension classes that the framework calls.
5. **Deploys once for all tenants** — customer overrides allow any metadata element to be tailored per tenant without forking the codebase.

The platform integrates 80+ open-source libraries (Hibernate, Spring Security, PrimeFaces, Lucene, Quartz, JTS, Tika, and many more) behind a high-level API. A single developer — or a single AI agent — working with Skyve produces the same robust, secure output that would traditionally require a team with persistence, security, frontend, and DevOps specialists.

### How Skyve Differs

| Code-Heavy Approach (human or AI-generated) | Skyve Approach |
|---------------------|---------------|
| Write entity classes, then DAO layers, then DTOs, then controllers, then views | Declare a document; everything else is derived |
| Hand-code security checks at every endpoint | Declare roles with document-scoped CRUD + action permissions; enforcement is automatic and universal |
| Build separate mobile and desktop UIs | One view metadata declaration renders across four pipelines (Faces, SmartClient, Vue, Flutter) |
| Write migration scripts when schemas change | Skyve dialect extensions detect and coerce schema changes automatically |
| Content management is a separate system | Content is a first-class attribute type — transactionally linked, text-extracted, and federated-searchable |
| Spatial is a bolt-on library | Geometry is a primary attribute type with native database support, query predicates, and map rendering built in |
| Multi-tenancy requires custom middleware | Every Skyve application is multi-tenant from the first line of metadata, with per-customer override of any element |
| Validation happens at runtime (if at all) | Skyve validates the *entire* metadata model at build time — cross-document, cross-module, cross-customer |

### Static Validation as a Development Discipline

Skyve does not wait until runtime to discover problems. **Domain generation (`generateDomain`) is a mandatory step in the development cycle** — and it validates the *entire* metadata model exhaustively before producing any code:

- Every document attribute type is checked for consistency with its converter, validator, and widget.
- Every binding expression in views, queries, conditions, and actions is resolved against the document model.
- Every role permission is confirmed to reference real documents and actions.
- Cross-module references, customer overrides, and inheritance hierarchies are all validated as a unit.
- If validation fails, no code is generated — the developer gets precise, actionable error messages.

This means the application is always in a **known-correct state**. There is no "it compiles but does it work?" gap. Domain generation acts as a continuous integration gate that catches structural errors, broken references, and security misconfigurations before a single request is served. Developers run `generateDomain` reflexively — after every metadata change — and trust that a clean generation means a deployable system.

### Built for AI-Assisted Development

Skyve's architecture makes it exceptionally well-suited to AI-driven development:

- **Minimal code surface** — most application capability is declared in concise XML metadata, not sprawling procedural code. AI agents produce less output, stay within context windows, and make fewer mistakes.
- **Immediate static feedback** — AI-generated metadata is validated instantly by `generateDomain`. Errors are structural and deterministic, giving AI agents a clear signal to self-correct without guesswork.
- **Constrained decision space** — the metadata schema limits what can be expressed, dramatically reducing the search space for valid solutions compared to freeform code generation.
- **Open source and well-documented** — AI models have trained on Skyve's public codebase, dev guide, and cookbook. Pattern recognition is strong; hallucination rates are low.
- **High leverage per token** — a 20-line document XML declaration produces a fully functional entity with persistence, UI, security, search indexing, and API exposure. The ratio of declared intent to delivered capability is orders of magnitude higher than traditional frameworks.

The result: AI agents can scaffold entire modules, add documents, wire up relations, and define security roles — then validate their own output by running `generateDomain` and inspecting the result. The tight declare → validate → deploy loop is a natural fit for agentic workflows.

### Security by Declaration, Not by Discipline

In traditional frameworks, security is opt-in — developers must remember to check permissions at every endpoint, filter queries by tenant, validate payloads against allowed fields, and prevent forced browsing. A single omission creates a vulnerability.

Skyve inverts this model. Security is **declarative, universal, and impossible to accidentally bypass**:

- **Role-based CRUD + scope** — each role declares exactly which documents it can Create, Read, Update, and Delete, scoped to Global, Customer, DataGroup, or User level. This is enforced transparently on every persistence operation, every query, and every UI interaction.
- **Action permissions** — custom actions are only executable if the user's role explicitly grants execute privilege. The UI won't render the button; the server won't accept the request.
- **Payload shaping** — REST and UI payloads are shaped by the framework according to the user's permissions. Fields the user cannot see are never serialised. Fields the user cannot modify are ignored on input. There is no over-posting vulnerability through the UI. The one exception is `RestService`'s insert, update and delete routes, which check no document permissions: they are blocked by default (below) and must not be enabled for untrusted callers.
- **Access vectors and forced-browsing prevention** — `UserAccess` keys are computed from menus, roles, routes, and view metadata by `AccessProcessor`. `EXT.checkAccess()` rejects any request that doesn't match a declared access vector — meaning users cannot reach documents or actions by guessing URLs.
- **Row-level isolation** — `bizCustomer`, `bizDataGroupId`, and `bizUserId` fields on every bean enforce tenant and ownership boundaries at the persistence layer. Queries are automatically filtered; no developer intervention required.
- **Fail-closed by default** — REST endpoints are blocked (`ForbiddenFilter`) unless explicitly enabled. Security headers (CSP, X-Frame-Options, MIME-sniffing, Referrer-Policy) are applied to every response. Each session has one CSRF token, checked on PrimeFaces postbacks and SmartClient changes (see [OWASP Protections](#owasp-protections)).

The net effect: a developer cannot accidentally ship an unsecured application. The only way to weaken security is to deliberately override the framework's protections — and even then, metadata validation will flag many unsafe configurations.

### The Business Component Model

Skyve organises applications as **modules** containing **documents**. A module is a self-contained reusable segment of capability (presented as a menu section). A document is a business concept — like an invoice, a timesheet, or a contact — that owns its attributes, views, actions, bizlets, queries, and security declarations in a single package.

This *business component* approach means everything related to a concept lives together. When requirements change, you modify one package — and Skyve's validation confirms the change is consistent across the entire application.

### Conversation-Based Interactions

Unlike stateless REST-centric frameworks, Skyve manages **conversations** — server-side state representing a user's in-progress interaction within a single browser tab. Conversations support n-level zoom (navigating into related documents), with proper transaction demarcation at every level. The first-in-wins optimistic locking model prevents conflicting concurrent edits, and the conversation cache ensures that partial work is never lost.

This model gives developers rich transactional semantics without manual state management — the framework handles serialisation, session binding, conflict detection, and cache lifecycle.

---

## 2. Architecture at a Glance

### Scope

Skyve is a metadata-driven enterprise application platform that interprets XML declarations into secure, multi-tenant business applications with generated domain code, runtime UI rendering, and integrated persistence, search, content, and job orchestration.

### Stakeholders

| Stakeholder | Primary Concern |
|-------------|-----------------|
| Platform maintainers | Reliability, backward compatibility, operability |
| Application developers | Speed of feature delivery with low boilerplate |
| Security reviewers | Strong tenant isolation and fail-closed defaults |
| Operators/SRE | Predictable scaling, observability, recovery |
| Architects | Long-term evolvability and open exit path |

### Constraints

| Constraint | Architectural Implication |
|-----------|---------------------------|
| Single metadata source of truth | Runtime and generated code must remain metadata-aligned |
| Multi-tenant by default | All access paths must enforce customer/data-group/user scope |
| Multiple UI pipelines | View metadata must be renderer-agnostic |
| Database portability | Persistence layer must isolate dialect-specific behaviors |
| Customer overrides | Metadata resolution order must support tenant-first lookup |

### Top Architecture Decisions

| Decision | Why It Exists | Consequence |
|----------|----------------|-------------|
| Metadata-first model | Minimise boilerplate and centralise authority | Requires strict validation and metadata governance |
| Static validation gate (`generateDomain`) | Catch structural faults before runtime | Build pipeline is mandatory for safe change |
| Declarative authorization model | Prevent omission-based security defects | Higher up-front role/permission modeling effort |
| Conversation-oriented UI state | Preserve rich transactional user interactions | Requires cache/session integrity controls |
| Renderer-isomorphic view model | One declaration for multiple clients | Renderer-specific parity testing is required |

### Traceability to Quality Goals

The architecture is optimized for seven top-level outcomes:
1. Deterministic correctness before deploy.
2. Fail-closed security under misconfiguration.
3. Predictable multi-tenant isolation.
4. Controlled schema and API evolution.
5. Horizontal scalability under read-heavy and mixed workloads.
6. Fast recovery from service and data-plane failures.
7. Operational visibility sufficient for SLO-based incident response.

## 3. Quality Attributes and Measurable Targets

Architecture claims are only valid if testable. The following are platform-level targets for production-grade deployments.

| Attribute | Target | Measurement Method | Review Cadence |
|-----------|--------|--------------------|----------------|
| Availability | 99.9% monthly for core interactive services | Uptime checks against authenticated critical flows | Monthly |
| Request latency | p95 <= 300 ms for metadata-driven CRUD requests under baseline load | APM percentiles, stratified by endpoint class | Weekly |
| Error rate | <= 0.5% 5xx over 5-minute windows | Gateway and application metrics | Continuous |
| Throughput | Sustain baseline 200 req/s per app node without breaching latency SLO | Load tests per release candidate | Per release |
| Metadata validation reliability | 100% of releases run `generateDomain` and fail on validation errors | CI policy check | Per build |
| Multi-tenant isolation | 0 unauthorized cross-tenant reads/writes in regression suite | Security integration tests + audit sampling | Per release |
| Recovery objectives | RTO <= 60 minutes, RPO <= 15 minutes | Restore drills from production-like backups | Quarterly |

### Capacity Assumptions

- Baseline sizing assumes read-heavy enterprise workloads with periodic write bursts.
- Stateful conversation cache pressure is expected to scale with concurrent active tabs rather than only active sessions.
- Content indexing throughput is workload-dependent and must be benchmarked separately for Lucene and Elastic deployments.

### Validation Policy

- No architecture change is complete unless it states its expected impact on at least one SLO.
- Capacity and resilience tests are required for changes to persistence, caching, routing, or security filters.

---

## 4. Deployment Topologies

Skyve supports progressive deployment models from local development to highly available production clusters.

### Topology A: Single-Node Development

```mermaid
graph TD
    U[Developer Browser] --> A[Skyve App Process]
    A --> D[(Single Database)]
    A --> C[(Local Content Store)]
```

Characteristics:
1. Fast startup and debugging.
2. No high-availability guarantees.
3. Suitable for metadata and UX iteration.

### Topology B: Standard Production (HA)

```mermaid
graph TD
    U[Users] --> WAF[WAF/Reverse Proxy]
    WAF --> LB[Load Balancer - sticky session]
    LB --> A1[Skyve Node 1]
    LB --> A2[Skyve Node 2]
    A1 --> DB[(Primary Database)]
    A2 --> DB
    A1 --> OBJ[Skyve Shared Content Store Node]
    A2 --> OBJ
```

Characteristics:
1. N+1 app-node redundancy.
2. Shared state dependency for content.
3. Rolling deployments with health-gated traffic shifts.

### Topology C: Resilient Multi-Zone Production

```mermaid
graph TD
    U[Users] --> G[Global Traffic Manager]
    G --> Z1[Zone A Ingress]
    G --> Z2[Zone B Ingress]
    Z1 --> A1[App Pool A]
    Z2 --> A2[App Pool B]
    A1 --> DBP[(DB Primary)]
    A2 --> DBR[(DB Replica/Failover)]
    DBP --> DBR
    A1 --> O1[(Object Store Region A)]
    A2 --> O2[(Object Store Region B)]
```

Characteristics:
1. Zone-level fault tolerance.
2. Explicit failover runbooks for database and content access.
3. Requires tested replication lag and consistency thresholds.

### Deployment Guardrails

- Terminate TLS at the edge and re-encrypt in transit where required by policy.
- Isolate admin interfaces and operational endpoints on restricted networks.
- Configure per-environment cache expiry and size limits, not hard-coded defaults.

---

## 5. Architecture Decision Records (ADR) Index

The following ADRs define currently accepted architecture decisions. Status values: `Accepted`, `Proposed`, `Superseded`.

| ADR | Title | Status | Summary |
|-----|-------|--------|---------|
| [ADR-001](adr/ADR-001-metadata-first-system-definition.md) | Metadata-First System Definition | Accepted | Business capabilities are declared in metadata, with runtime interpretation and optional generation. |
| [ADR-002](adr/ADR-002-mandatory-generatedomain-validation-gate.md) | Mandatory `generateDomain` Validation Gate | Accepted | Build and release paths must run full metadata validation before deployment. |
| [ADR-003](adr/ADR-003-declarative-role-and-scope-authorization.md) | Declarative Role and Scope Authorization | Accepted | Security permissions are modeled declaratively and enforced centrally. |
| [ADR-004](adr/ADR-004-conversation-oriented-web-interaction-model.md) | Conversation-Oriented Web Interaction Model | Accepted | Rich tab-local state is preserved server-side for multi-step interactions. |
| [ADR-005](adr/ADR-005-multi-renderer-view-interpretation.md) | Multi-Renderer View Interpretation | Accepted | A single metadata view model feeds Faces, SmartClient, Vue, and Flutter pipelines. |
| [ADR-006](adr/ADR-006-database-portability-via-dialect-delegation.md) | Database Portability via Dialect Delegation | Accepted | Vendor-specific behavior is encapsulated in dialect and delegate layers. |
| [ADR-007](adr/ADR-007-fail-closed-rest-exposure.md) | Fail-Closed REST Exposure | Accepted | REST endpoints are blocked by default and explicitly enabled by deployment choice. |
| [ADR-008](adr/ADR-008-pluggable-content-indexing-strategy.md) | Pluggable Content Indexing Strategy | Accepted | Content indexing/storage providers are selected through a stable SPI boundary. |

---

## 6. Threat Model and Trust Boundaries

### Primary Trust Boundaries

| Boundary | Crossing Actors | Main Risks | Controls |
|----------|-----------------|------------|----------|
| Internet edge -> web tier | End users, API clients | Injection, forced browsing, token replay | Security headers, access vectors, CSRF controls, auth filters |
| Web tier -> persistence | Application runtime, DB | Unauthorized row access, privilege escalation | Scope-aware permissions, filtered queries, transaction demarcation |
| Web tier -> content/index | App runtime, storage/index backends | Data leakage, stale index views, tampering | Tenant metadata linkage, controlled SPI, authenticated service calls |
| Admin/operator plane -> runtime | Operators, deployment automation | Misconfiguration, accidental exposure | Environment separation, least privilege, change control |

### Key Abuse Cases

| Abuse Case | Example | Primary Mitigation |
|------------|---------|--------------------|
| Forced browsing | Guessing module/document/action URLs | `UserAccess` vector checks and route enforcement |
| Over-posting | Client submits non-editable fields | Payload shaping and permission-filtered input processing |
| Cross-tenant access | Manipulated IDs or query filters | Scope enforcement via `bizCustomer`/`bizDataGroupId`/`bizUserId` |
| Session misuse | Reusing stale conversation state | Session ownership checks in conversation restore |
| REST surface drift | Unintended endpoint availability | Fail-closed REST filter with explicit opt-in |

### Security Review Triggers

- New endpoint categories or transport protocols.
- Changes to authentication providers or token lifecycle.
- Any modification to permission-scope merge semantics.

---

## 7. Operability, Observability, and Incident Response

### Telemetry Model

| Signal | Minimum Requirement | Example Use |
|--------|---------------------|-------------|
| Logs | Structured request, auth, and error events with correlation IDs | Trace request failures across filters and handlers |
| Metrics | RED metrics (rate, errors, duration) and resource saturation | Alert on SLO breach risk before outage |
| Traces | End-to-end request spans including persistence and content calls | Diagnose latency hotspots and retry storms |
| Audit | Security-sensitive action audit trail | Investigate access and change history |

### SLO Alerting Policy

| Alert Class | Trigger | Initial Response Time |
|-------------|---------|-----------------------|
| Critical | Availability or error budget burn indicates imminent SLO breach | <= 15 minutes |
| High | Sustained p95 latency violation or auth failure spike | <= 30 minutes |
| Medium | Non-critical dependency degradation | <= 4 hours |

### Minimum Runbooks

1. Node saturation and horizontal scaling response.
2. Database failover and rollback procedure.
3. Cache corruption or cache-thrashing remediation.
4. Content/index desynchronisation recovery.
5. Credential/key rotation and incident containment.

### Operational Ownership

- Platform team owns framework-level SLO definitions and telemetry standards.
- Application teams own module-level performance budgets and release verification.
- Security function owns policy baselines, exception process, and periodic control testing.

---

## 8. Evolution, Versioning, and Compatibility Policy

### Compatibility Guarantees

| Surface | Compatibility Goal | Breaking Change Policy |
|---------|--------------------|------------------------|
| Metadata schema | Backward compatible within major version | Breaking changes require major-version uplift and migration tooling |
| Public Java APIs | Source compatibility for supported extension points | Deprecated first, removal only after documented window |
| Runtime behavior | Stable semantics for permission scope and validation | Any semantic change requires ADR + migration notes |
| REST contracts | Additive by default | Field removals/renames require versioned endpoint strategy |

### Deprecation Lifecycle

1. Mark as deprecated with explicit replacement path.
2. Emit build-time or startup warning where feasible.
3. Maintain compatibility for at least one minor release train.
4. Remove only with release note migration instructions and automated checks where possible.

### Data and Schema Evolution Rules

- Schema coercion support does not replace migration planning for high-volume production datasets.
- All schema-impacting changes must be tested with representative data volumes and rollback plans.
- Backup and restore validation is mandatory before production rollout of structural changes.

### Contract Testing Expectations

- Maintain regression suites for metadata validation, role scope enforcement, and persistence mappings.
- Include compatibility tests for customer overrides and multi-UI route selection.

---

## 9. Architecture Governance Checklist

Use this checklist before merging architecture-significant changes:

1. Decision recorded in ADR index (new or amended).
2. Impact on SLOs and capacity assumptions documented.
3. Threat model impact reviewed.
4. Deployment and rollback implications verified.
5. Observability and alert coverage updated.
6. Compatibility/deprecation implications documented.
7. Recovery drill or test evidence attached for data-plane changes.

The remainder of this document is the implementation-oriented reference section that maps these governance controls to concrete modules, runtime paths, and extension points.


## 10. Module Layout

Skyve is structured as a multi-module Maven project (Java 17, version 10.0.0-SNAPSHOT). Dependencies flow strictly downstream: `skyve-core` → `skyve-ext` → `skyve-web` → `skyve-war`, with `skyve-sail` (the SAIL test harness) after `skyve-web` and taken by `skyve-war` and apps at test scope.

```mermaid
graph TD
    core["skyve-core<br/><i>Contracts, metadata model,<br/>type system, binding, generation</i>"]
    ext["skyve-ext<br/><i>Persistence (Hibernate), security,<br/>jobs, reporting, content integration</i>"]
    web["skyve-web<br/><i>JSF/PrimeFaces rendering,<br/>servlet filters, REST endpoints</i>"]
    war["skyve-war<br/><i>Deployable WAR assembly<br/>+ reference application</i>"]
    content["skyve-content<br/><i>Content store abstraction:<br/>Lucene, Elastic, text extraction</i>"]
    plugin["skyve-maven-plugin<br/><i>DomainGenerator, scaffold,<br/>report compilation mojos</i>"]
    tools["skyve-tools<br/><i>Offline tooling: backup,<br/>restore, document creator</i>"]
    jar["skyve-jar<br/><i>Standalone fat-JAR packaging</i>"]
    sail["skyve-sail<br/><i>SAIL test harness<br/>(test scope)</i>"]
    coverage["skyve-coverage<br/><i>JaCoCo multi-module<br/>coverage aggregation</i>"]

    core --> ext
    content --> ext
    ext --> web
    web --> war
    web --> jar
    web --> sail
    sail -.->|test scope| war
    plugin --> core
    tools --> core
    coverage -.-> core
    coverage -.-> ext
    coverage -.-> web
```

| Module | Package Roots | Purpose |
|--------|--------------|---------|
| `skyve-core` | `org.skyve`, `org.skyve.metadata`, `org.skyve.impl`, `org.skyve.domain`, `org.skyve.util` | Public API, metadata interfaces, domain types, binding, expression evaluation, domain generation |
| `skyve-ext` | `org.skyve.impl.persistence`, `org.skyve.impl.security`, `org.skyve.job`, `org.skyve.report` | Hibernate persistence, security providers, job scheduling, reporting engines |
| `skyve-web` | `org.skyve.impl.web`, `org.skyve.impl.web.faces` | JSF managed beans, servlet filters, REST endpoints, push infrastructure |
| `skyve-content` | `org.skyve.content` | Content manager SPI, Lucene/Elastic implementations, text extraction |
| `skyve-sail` | `org.skyve.sail` | SAIL test harness, test scope |
| `skyve-war` | Application code | WAR assembly with Spring Security configuration |
| `skyve-maven-plugin` | `org.skyve.impl.tools` | Maven mojos for domain generation, scaffolding, report compilation |
| `skyve-tools` | `org.skyve.impl.tools` | Backup/restore utilities, document creator |
| `skyve-jar` | — | Standalone packaging (shaded JAR) |
| `skyve-coverage` | — | JaCoCo aggregation (no production code) |

---

## 11. Metadata-Driven Architecture

All application behaviour derives from XML metadata that is validated, converted to runtime objects, and optionally used to generate Java source code. This eliminates boilerplate and ensures static validation before deployment.

```mermaid
flowchart TD
    XML["XML Metadata<br/>(customer, module, document,<br/>view, query, role, router)"]
    CMeta["ConvertibleMetaData<br/>JAXB binding layer"]
    Runtime["Runtime Model<br/>(Customer, Module, Document,<br/>View, Role objects)"]

    DomGen["DomainGenerator<br/>validate() → generate()"]
    Java["Generated Java<br/>(domain classes, enums,<br/>HBM mappings)"]
    App["Deployed Application<br/>(runtime metadata +<br/>generated code)"]

    XML --> CMeta
    CMeta -->|"convert()"| Runtime
    Runtime --> DomGen
    DomGen --> Java
    Java --> App
    Runtime --> App
```

### Static Validation Pipeline

Validation occurs at two levels before any application runs:

1. **Isolated file validation** — each `ConvertibleMetaData` implementation validates and converts itself:
   - `CustomerMetaData` → runtime `Customer`
   - `ModuleMetaData` → runtime `Module`
   - `DocumentMetaData` → runtime `Document`
   - `ViewMetaData` → runtime `ViewImpl`
   - `ActionMetaData`, `BizletMetaData` → self-validate only
   - `Router` → validated route configuration

2. **Cross-metadata validation** — `ProvidedRepository` validates dependencies between metadata files:
   - `validateCustomerForGenerateDomain()` — customer-level consistency
   - `validateModuleForGenerateDomain()` — module references and roles
   - `validateDocumentForGenerateDomain()` — document relations and attributes
   - `validateViewForGenerateDomain()` — view bindings against document model

`DomainGenerator.validateCustomer()` iterates all modules, documents, and views (including per-UX/UI variants) calling these four methods, ensuring complete consistency before code generation. It also runs the EL gate over the metadata `{el:...}` and `{rtel:...}` expressions and prints a warning for each that gives a wrong answer, then a count per rule (`MetadataExpressionWarnings`).

Additionally, `ValidateMetaDataJob` runs asynchronously on startup to validate all customers in the background, logging the same warnings to the server log. Startup also schedules `ExpressionScanJob` once per Skyve release, on an instance that schedules jobs, to list the stored rows whose expressions the gate refuses.

---

## 12. Layered Architecture

```mermaid
graph TD
    subgraph Contracts["Layer 1: Contracts (skyve-core)"]
        direction LR
        A1[Metadata Interfaces] ~~~ A2[Domain Types] ~~~ A3[Binding & Expressions] ~~~ A4[Extension Point APIs]
    end

    subgraph Services["Layer 2: Runtime Services (skyve-ext)"]
        direction LR
        B1[Hibernate Persistence] ~~~ B2[Security Providers] ~~~ B3[Job Scheduler] ~~~ B4[Reporting Engines]
    end

    subgraph Delivery["Layer 3: Web Delivery (skyve-web)"]
        direction LR
        C1[JSF/Faces Pipeline] ~~~ C2[SmartClient Pipeline] ~~~ C3[REST Endpoints] ~~~ C4[Servlet Filters]
    end

    subgraph Assembly["Layer 4: Application (skyve-war)"]
        direction LR
        D1[Spring Security Config] ~~~ D2[Application Modules] ~~~ D3[Customer Overrides]
    end

    Contracts --> Services
    Services --> Delivery
    Delivery --> Assembly
```

Each layer depends only on layers above it. Application code in `skyve-war` interacts exclusively through public APIs defined in `skyve-core`, with runtime services injected via CDI or Spring.

---

## 13. Request Lifecycle

```mermaid
sequenceDiagram
    participant B as Browser
    participant SS as Spring Security
    participant FC as Filter Chain
    participant R as Router
    participant WC as WebContext
    participant FV as FacesView / Servlet
    participant P as Persistence
    participant DB as Database

    B->>SS: HTTP Request
    SS->>SS: Authenticate (DB/OAuth/SAML/SPNEGO)
    SS->>FC: Authenticated request
    FC->>FC: UTF8 → Logging → SkyveFaces → CacheControl → SecurityHeaders
    FC->>R: Route resolution (module/document/action)
    R->>WC: Restore or create conversation
    WC->>FV: Dispatch to rendering pipeline
    FV->>P: begin() transaction
    P->>DB: Execute queries / persist
    DB-->>P: Results
    P-->>FV: Domain beans
    FV-->>WC: Cache conversation state
    WC-->>B: Rendered response (HTML/JSON)
    Note over WC,P: commit() on success, rollback() on error
```

### Filter Chain (Registration Order)

| Order | Filter | Scope | Purpose |
|-------|--------|-------|---------|
| 1 | `DelegatingFilterProxy` | `/*` | Spring Security authentication/authorization |
| 2 | `UTF8CharacterEncodingFilter` | `/*` | Force UTF-8 encoding |
| 3 | `RequestLoggingAndStatisticsFilter` | `/*` | Request logging, per-user web stats |
| 4 | `SkyveFacesFilter` | `FacesServlet`, `*.jsp` | Login gating, unsecured-path checks |
| 5 | `CacheControlFilter` | `FacesServlet` | `no-cache, no-store, must-revalidate` |
| 6 | `ResponseHeaderFilter` (NeverExpires) | `*.js`, fonts, `*.wasm` | One-year public cache |
| 7 | `ResponseHeaderFilter` (PublicCache) | `*.css`, images | `Cache-Control: public` |
| 8 | `ResponseHeaderFilter` (SecurityHeaders) | `/*` | CSP, X-Frame, Referrer-Policy, MIME-sniffing |
| 9 | `ForbiddenFilter` (RestFilter) | `/rest/*` | Fail-closed REST by default |

### Routing

`Router` (loaded from `router.xml`) contains ordered per-UX/UI `Route` lists. A `RouteCriteria` tuple (`WebAction`, `ViewType`, module, document, query, customer, data-group, user) is matched against routes; `selectRoute()` returns the first match. URL parameters `a`, `m`, `d`, `q`, `i` resolve to action, module, document, query, and bean identity respectively.

---

### 13.a Core Class Relationships

```mermaid
classDiagram
    direction TB

    %% Row 1
    class MetaData {
        <<interface>>
    }

    %% Row 2
    class Customer {
        <<interface>>
        +getModules()
        +getRoles()
        +getInterceptors()
    }
    class Module {
        <<interface>>
        +getDocuments()
        +getQueries()
        +getRoles()
    }
    class Document {
        <<interface>>
        +getAttributes()
        +getViews()
        +getBizlet()
    }
    class View {
        <<interface>>
        +getWidgets()
        +getActions()
    }

    %% Row 3
    class ProvidedRepository {
        +validateCustomerForGenerateDomain()
        +validateModuleForGenerateDomain()
        +validateDocumentForGenerateDomain()
        +validateViewForGenerateDomain()
    }
    class Persistence {
        <<interface>>
        +begin()
        +commit()
        +rollback()
        +save(Bean)
        +delete(Bean)
        +retrieve(Document, String)
    }
    class Bizlet~T~ {
        +newInstance(T)
        +preSave(T)
        +postSave(T)
        +preDelete(T)
        +validate(T, ValidationException)
    }
    class Interceptor {
        <<interface>>
        +beforeSave(Bean)
        +afterSave(Bean)
        +beforeDelete(Bean)
        +afterDelete(Bean)
    }

    %% Inheritance (Row 1 → Row 2)
    MetaData <|-- Customer
    MetaData <|-- Module
    MetaData <|-- Document
    MetaData <|-- View

    %% Dependencies (Row 2 ← Row 3)
    Customer <-- ProvidedRepository : resolves
    Module <-- ProvidedRepository : resolves
    Document <-- ProvidedRepository : resolves
    Document <-- Persistence : queries
    Document <-- Bizlet~T~ : extends
    Customer --> Interceptor : declares
```

---

## 14. Metadata Model

| Metadata Type | Runtime Class | Validation Path | Description |
|---------------|--------------|-----------------|-------------|
| Customer | `CustomerImpl` | `validateCustomerForGenerateDomain()` | Tenant root: modules, roles, interceptors, converters, branding |
| Module | `ModuleImpl` | `validateModuleForGenerateDomain()` | Groups documents, queries, roles, menu; supports cross-module refs via `DocumentRef` |
| Document | `DocumentImpl` | `validateDocumentForGenerateDomain()` | Business entity: attributes, relations, views, actions, bizlets, unique constraints |
| View | `ViewImpl` | `validateViewForGenerateDomain()` | Screen declaration (edit/create/list); per-customer and per-UX/UI overrides |
| Role | Aggregated into `UserImpl` | Module-level validation | Document permissions with CRUD + scope; union semantics across assigned roles |
| Query | `MetaDataQueryDefinitionImpl` | Module-level validation | Projected tabular result set with filter criteria relative to a driving document |
| Router | `RouterImpl` | Isolated conversion | UX/UI selectors, route lists, unsecured URL prefixes |

### Resolution Order

`ProvidedRepository` resolves metadata with customer-override-awareness: `FileSystemRepository` populates customer override keys first, then vanilla module keys. This means any tenant can override any module's documents, views, or actions without modifying the base application.

```mermaid
flowchart TB
    Request["Metadata Request<br/>(customer + module + document)"]
    CustOverride{"Customer<br/>override exists?"}
    Override["Load customer-specific<br/>metadata file"]
    Default["Load default<br/>module metadata"]
    Runtime["Runtime metadata object"]

    Request --> CustOverride
    CustOverride -->|Yes| Override
    CustOverride -->|No| Default
    Override --> Runtime
    Default --> Runtime
```

---

## 15. Type System

### Scalar Attribute Types

| Skyve Type | Java Type | Notes |
|------------|-----------|-------|
| `text` | `String` | Plain text |
| `memo` | `String` | Long text |
| `markup` | `String` | Rich HTML content |
| `colour` | `String` | Colour code |
| `date` | `DateOnly` | Date without time |
| `time` | `TimeOnly` | Time without date |
| `dateTime` | `DateTime` | Date and time |
| `timestamp` | `Timestamp` | Full precision timestamp |
| `integer` | `Integer` | 32-bit integer |
| `longInteger` | `Long` | 64-bit integer |
| `decimal2` | `Decimal2` | Fixed 2-decimal-place arithmetic |
| `decimal5` | `Decimal5` | Fixed 5-decimal-place arithmetic |
| `decimal10` | `Decimal10` | Fixed 10-decimal-place arithmetic |
| `bool` | `Boolean` | Boolean |
| `enumeration` | Generated `Enum` | Code/description duality via `Enumeration` interface |
| `id` | `String` | UUID primary key |

### Special Storage Types

| Skyve Type | Java Type | Special Behaviour |
|------------|-----------|-------------------|
| `content` | `String` (content ID) | References blob in content store; text-extracted and indexed for federated search |
| `image` | `String` (content ID) | Same as content but typed for image rendering |
| `geometry` | `Geometry` (JTS) | First-class spatial type; persisted via Hibernate Spatial; indexed by spatial DB extensions |

### Relational Types

| Skyve Type | Java Type | Semantics |
|------------|-----------|-----------|
| `association` | `Bean` | Many-to-one reference (aggregation or composition) |
| `collection` | `List` | One-to-many or many-to-many (composition or aggregation) |
| `inverseOne` | `Bean` | Inverse of a to-one association |
| `inverseMany` | `List` | Inverse of a to-many collection |

### Extension Points

- **`Converter<T>`** — bidirectional type↔display-string conversion; includes optional `Format` mask and `Validator` post-parse.
- **`Validator<T>`** — appends `Message`s to `ValidationException`; invoked after converter parse.
- **`Decimal`** — abstract base enforcing fixed-scale arithmetic; subclasses `Decimal2`, `Decimal5`, `Decimal10`.
- **`Enumeration`** — contract for generated enums; stable `code` for persistence, localised `description` for UI.

---

## 16. Persistence & Data Model

### Supported Relation and Inheritance Strategies

```mermaid
graph TD
    subgraph Relations
        MTO["Many-to-One<br/>(association)"]
        OTM["One-to-Many<br/>(collection bags)"]
        MTM["Many-to-Many<br/>(join table aggregation)"]
        OTO["One-to-One<br/>(unique many-to-one)"]
        ARC["Arc / Many-to-Any<br/>(relate to anything)"]
        HIER["Hierarchical<br/>(parent_id + ordered children)"]
    end

    subgraph Inheritance
        JOINED["Joined Subclass<br/>(table-per-subclass)"]
        SINGLE["Single Table<br/>(discriminator column)"]
        MAPPED["Mapped Superclass<br/>(generation path only)"]
    end
```

| Strategy | Skyve Mapping | Database Artefact |
|----------|--------------|-------------------|
| Many-to-one aggregation | `<association type="aggregation">` | FK column on owning table |
| Many-to-one composition | `<association type="composition">` | FK column with cascade delete |
| One-to-many composition (joining) | `<collection type="composition" joining>` | Join table |
| One-to-many composition (owning) | `<collection type="composition">` | FK on child table |
| Many-to-many aggregation | `<collection type="aggregation">` | Dedicated join table |
| One-to-one | `<association>` with unique constraint | Unique FK |
| Arc (relate to anything) | `<any>` / `<many-to-any>` | Type discriminator + ID columns |
| Hierarchical | `parentId` + ordered children | Self-referencing FK |
| Joined inheritance | `<persistent strategy="joined">` | Per-subclass table with shared PK |
| Single-table inheritance | `<persistent strategy="single">` | Discriminator column |
| Mapped superclass | `<persistent strategy="mapped">` | No table; fields inherited into subclass tables |

### Persistence API

`Persistence` is thread-confined (one per request thread via `ThreadLocal`). Key operations:

- `begin()` / `commit()` / `rollback()` — transaction lifecycle
- `save(Bean)` / `delete(Bean)` / `retrieve(Document, String)` — CRUD
- `newDocumentQuery(Document)` — metadata-driven JPQL query builder
- `newSQL(String)` / `newBizQL(String)` — native SQL and Skyve query language
- `newNamedQuery(Module, String)` — execute metadata-defined queries

Query types:
- **`DocumentQuery`** — fluent metadata-driven query with joins, projections, grouping, ordering, paging.
- **`DocumentFilter`** — fluent predicate builder (null-aware, collection-size, spatial predicates).
- **`SQL`** — native SQL with Skyve-type-aware parameter binding; supports scalar/tuple/bean/dynamic results and streaming iterables.
- **`BizQL`** — Skyve object query language (JPQL-like over domain beans) with parameters, paging, and DML.

Results are lazy `Map` instances exposing the domain interface until a real bean is required — avoiding unnecessary instantiation.

### Dialect Extensions & Schema Evolution

`SkyveDialect` extends Hibernate dialects with spatial conversion and schema-evolution hooks. `DDLDelegate` supplements Hibernate's DDL with alter-column coercion when type, length, or precision changes.

| Dialect | Database | Notable Capabilities |
|---------|----------|---------------------|
| `AbstractH2SpatialDialect` | H2 (GeoDB) | Test-oriented spatial; `NULLS DISTINCT` unique constraints (H2 2.2+) |
| `MySQL8InnoDBSpatialDialect` | MySQL 8 | Spatial index DDL tuning; `LONGVARCHAR` false-positive suppression |
| `PostgreSQL10SpatialDialect` | PostgreSQL (PostGIS) | `lower()` `text_pattern_ops` index exporter |
| `SQLServer2012SpatialDialect` | SQL Server | Geometry conversion; `TRANSACTION_SNAPSHOT` isolation |

---

## 17. Security Architecture

```mermaid
flowchart TD
    Auth["Authentication<br/>(Spring Security)"]
    Principal["Principal Resolution<br/>(WebUtil → UserImpl)"]
    Session["Session/Thread Binding<br/>(Persistence)"]
    AccessProc["AccessProcessor<br/>(menu + role + router + view)"]
    CheckAccess["EXT.checkAccess()<br/>(UserAccess + uxui)"]
    RowFilter["Row-Level Filtering<br/>(DocumentPermissionScope)"]
    CustOverride["Customer Override<br/>(FileSystemRepository)"]

    Auth --> Principal
    Principal --> Session
    Session --> AccessProc
    AccessProc --> CheckAccess
    CheckAccess --> RowFilter
    RowFilter --> CustOverride

    Auth -.- DB["Database Auth<br/>(SkyveLegacyAuthenticationProvider)"]
    Auth -.- OAuth["OAuth 2.0<br/>(Google, Facebook, GitHub, Microsoft Entra)"]
    Auth -.- SAML["SAML 2.0<br/>(SpringSecurityConfig)"]
    Auth -.- SPNEGO["SPNEGO/Kerberos<br/>(ProvidedRepositoryFactory)"]
```

### Security Components

| Component | Location | Responsibility |
|-----------|----------|---------------|
| `User` | skyve-core | Authenticated principal: identity, customer, roles, permissions, access checks |
| `UserImpl` | skyve-core | Stores resolved permissions, action/content permissions, executes `canReadBean`/`canAccess` |
| `Role` | skyve-core | Module-declared permission group; union semantics across multiple assigned roles |
| `DocumentPermission` | skyve-core | CRUD + scope (global/customer/dataGroup/user/none); merge semantics for aggregation |
| `DocumentPermissionScope` | skyve-core | Row visibility hierarchy enforcing data-group and user ownership boundaries |
| `UserAccess` | skyve-core | Immutable access-request key (singular, aggregate, report, content, dynamic image) |
| `AccessProcessor` | skyve-core | Builds per-user access vectors from menu, role, router, and view metadata |
| `BasicAuthFilter` | skyve-web | REST HTTP Basic auth; validates credentials; establishes persistence user context |
| `SkyveSpringSecurity` | skyve-web | Spring Security wiring: JDBC user details + OAuth client registrations |
| `SkyveLegacyAuthenticationProvider` | skyve-ext | Direct-SQL credential authentication (legacy database auth) |
| `SkyveRememberMeTokenRepository` | skyve-ext | JDBC remember-me token persistence |
| `SkyveRememberMeServices` | skyve-web | Remember-me services whose sign out removes only the signing-out browser's token series, not the user's other devices' |
| `SignOut` (`modules.admin.User`) | skyve-war | Ends a user's remember-me tokens and sessions for every device, or every device but the current browser's (admin's Sign out everywhere and Sign out of all other sessions); `UserBizlet` calls it when a user is disabled, deleted or renamed |

### Multi-Tenancy Model

Row-level isolation is enforced via `Bean` ownership fields: `bizCustomer`, `bizDataGroupId`, `bizUserId`. `DocumentPermissionScope` controls which rows a user can see based on their relationship to these fields. `MetaDataQueryDefinitionImpl` automatically substitutes `{DATAGROUPID}` tokens to restrict query results to the user's data group.

### OWASP Protections

- A CSRF token per HTTP session (see [CSRF token](#csrf-token) below)
- CSP, X-Frame-Options, Referrer-Policy, X-Content-Type-Options headers (SecurityHeadersFilter)
- Input encoding via `org.owasp.encoder`
- Fail-closed REST (ForbiddenFilter blocks `/rest/*` by default)
- Session fixation prevention (conversation-session binding in `StateUtil`)

#### CSRF token

Each HTTP session has one CSRF token: 128 random bits held in the session (`StateUtil.getSessionToken`), compared in
constant time, and never rotated, so requests in flight together (SmartClient sends several at once) all carry a valid
token. `SkyveSessionListener` drops it when the session id changes at sign in, so a token seen before sign in does not
work after it. A bad or missing token is refused, logged without the session id, and does not sign the user out.

- **PrimeFaces.** A view that renders the token (`<s:csrfForm>`, the templates' UX/UI form, and the content upload,
  BizPort import, image markup and map pages) is marked in its view map (`FacesUtil.getCsrfToken`). Each render is
  a fresh mask of the token (a random pad and the token XORed with it, `StateUtil.maskToken`), so a compressed page
  never repeats the secret, which is what the BREACH attack needs. Every postback of a
  marked view must send the token back: `SkyveFacesPhaseListener` checks it when the view is restored, before any value
  is applied or action run, and refuses with the expired page. The server-side view state is a second protection
  for every postback.
- **SmartClient.** Every response carries the token in the `X-CSRF-TOKEN` header, which the widgets, the Vue grid
  and the Flutter client send back as `_csrf` (headers are not compressed, so the header is not masked). Unless they
  are a POST and carry the token, these are refused (`SmartClientListServlet.checkCsrfToken`) with SmartClient's
  login-required marker, on which a SmartClient page goes to the home page with the session's current token and
  user, as after a session timeout (a page left open while the user signed in again in another tab recovers this
  way; the Vue grid and the Flutter client just see a failed request): add, update, remove, custom actions and the
  inline grid's New in the
  edit and list servlets, snapshot create, update and delete (`N`, `U`, `D`), and tag, untag, clear, create and
  delete (`T`, `U`, `C`, `N`, `D`). Fetches and listings are not checked, and the SmartClient edit view's fetches
  and the snapshot menu's list (a GET) send no token.
- **Not covered:** GET requests other than the checked changes, which are refused as a GET (a GET must not change
  state), the other servlets (downloads, reports, the map, REST,
  which has its own authentication), and the sign-in form. The session cookie is also `SameSite=Strict`
  (`undertow-handlers.conf`), which stops modern browsers sending it with a cross-site request.

**Why not Spring Security's CSRF filter.** Spring's `CsrfFilter` (off in `SpringSecurityConfig`) is not tied to JSP:
it also keeps a token in the session and reads `_csrf` or `X-CSRF-TOKEN`. It was not used because:

- it checks every POST, fetches included (the Vue grid and the snapshot and tag menus post theirs), but the SmartClient,
  Vue grid and Flutter clients get the token from their first response, so every client would need the token before
  its first request;
- its refusal is an HTTP 403, where SmartClient needs a status -1 JSON response and PrimeFaces AJAX a partial-response
  redirect, so each client would need its own access-denied handler;
- some POSTs cannot easily send it: multipart uploads (the filter runs before the parts are parsed, so the token must
  go in a header or the URL), the SAIL recorder's `sendBeacon` (no headers), and REST with Basic authentication.

Protecting the sign-in form from login CSRF could still use Spring's filter for the login URL alone
(`requireCsrfProtectionMatcher`), with the token added to `login.jsp`.

---

## 18. UI Rendering Pipelines

```mermaid
graph TD
    ViewMeta["View Metadata<br/>(XML)"]

    subgraph Faces["JSF / PrimeFaces"]
        FV["FacesView<br/>(@ViewScoped)"]
        FVR["FacesViewRenderer"]
        PF["PrimeFaces<br/>Component Tree"]
    end

    subgraph SC["SmartClient"]
        DV["DesktopView<br/>(request-scoped)"]
        SCVR["SmartClientViewRenderer"]
        MDS["MetaDataServlet<br/>(JSON bootstrap)"]
    end

    subgraph Vue["Vue / PrimeVue"]
        LG["ListGrid Component"]
        SS["SnapshotService"]
        SM["smartlist endpoint"]
    end

    subgraph Flutter["Flutter"]
        SRC["SkyveRestClient"]
        CVP["containerViewProvider"]
        SVM["SkyveViewModel"]
        LW["LoaderWidget"]
    end

    ViewMeta --> FVR
    FVR --> PF
    FV --> PF

    ViewMeta --> SCVR
    SCVR --> MDS
    DV --> MDS

    ViewMeta --> SM
    SM --> LG

    ViewMeta --> CVP
    CVP --> SVM
    SVM --> LW
    SRC --> LW
```

### Pipeline Characteristics

| Pipeline | Entry Point | Rendering Model | State Management |
|----------|-------------|-----------------|------------------|
| **JSF/Faces** | `FacesView` (`@Named("skyve")`, `@ViewScoped`) | Server-side component tree built by `FacesViewRenderer` from metadata | Conversation cached via `StateUtil`; `SkyveFacesPhaseListener` restores/caches per request |
| **SmartClient** | `DesktopView` (request-scoped) | `SmartClientViewRenderer` generates JavaScript; `MetaDataServlet` serves JSON | Conversation via `SmartClientEditServlet`/`SmartClientListServlet` |
| **Vue** | `SKYVE.listgrid` in the `listgrid.js` entry module (skyve-vue) | PrimeVue `ListGrid` mounted into server-provided container; POSTs to `smartlist` | Snapshots persisted via `SnapshotService` (`type=vue`) |
| **Flutter** | `SkyveRestClient` | `containerViewProvider` fetches view JSON; `SkyveViewModel` interprets into widgets | Client-side; `LoaderWidget` fetches `smartedit` payloads |

### Isomorphic Rendering

All pipelines render from the same view metadata. The `UxUiSelector` chooses the active renderer based on `UserAgentType` detection and servlet context. Router metadata declares per-UX/UI route variants, enabling device-specific view selection from a single definition.

### Conversation State Model

Each browser tab/popup is a `WebContext` — a server-side conversation holding the current bean, cached beans, pending messages, and persistence state. `AbstractWebContext` carries `sessionId`, bean map, and the derived `webId` (conversation UUID + current bean ID). `StateUtil` serializes conversations into an EHCache region; session ownership is validated on restore to prevent cross-session hijacking.

---

## 19. Content Management & Search

```mermaid
flowchart LR
    Upload["File Upload<br/>(content attribute)"]
    TE["TextExtractor<br/>(Tika: PDF, Office, etc.)"]
    FS["FileSystemContentManager<br/>(blob + metadata sidecar)"]
    LI["LuceneContentManager<br/>(full-text index)"]
    EI["ElasticContentManager<br/>(Elasticsearch index)"]
    BCI["Bean Content Indexing<br/>(textual fields from domain)"]
    FS2["Federated Search<br/>(google() API)"]
    UI["Search UI<br/>(combined results)"]

    Upload --> TE
    TE --> FS
    FS --> LI
    FS --> EI
    BCI --> LI
    BCI --> EI
    LI --> FS2
    EI --> FS2
    FS2 --> UI
```

### Content Architecture

- **`ContentManager`** — SPI with `put(BeanContent)`, `put(AttachmentContent)`, `getAttachment(String)`, `removeBean(String)`, `removeAttachment(String)`, `google(String, int)` for federated search.
- **`AbstractContentManager`** — base with filesystem/metadata helpers; metadata ties content to `bizCustomer`, `bizModule`, `bizDocument`, `bizId`, `attributeName`.
- **`FileSystemContentManager`** — default store: assigns `contentId`, sniffs MIME via `TextExtractor`, writes bytes + sidecar metadata.
- **`LuceneContentManager`** — extends filesystem; indexes both `BeanContent` and `AttachmentContent` into a single Lucene `CONTENT` field.
- **`ElasticContentManager`** — Elasticsearch-backed implementation (two-index search shape).
- **`DelegatingContentManager`** — facade forwarding to the configured implementation.
- **`TikaTextExtractor`** — PF4J plugin using Apache Tika for PDF, Office, and other format extraction.

### Transactional Content Relations

Content is stored transactionally alongside database operations:
- `HibernateContentPersistence` opens a `ContentManager` and calls `putBeanContent`/`removeBeanContent` so index updates track persistence work.
- `AbstractHibernatePersistence` builds `BeanContent` from fields marked `IndexType.textual` or `IndexType.both`, running markup through `TextExtractor`.
- `AttachmentContent` carries full bean linkage (`bizCustomer`, `bizModule`, `bizDocument`, `bizDataGroupId`, `bizUserId`, `bizId`, `attributeName`).

### Federated Search

`google(String, int)` searches across both structured bean data and file content, returning `SearchResult` DTOs with `contentId`, `bizId`, excerpt, score, and document coordinates. The UI presents combined results from both indexes transparently.

---

## 20. Jobs & Background Tasks

| Concept | Class | Scheduling | Persistence Mode | UI Context |
|---------|-------|-----------|------------------|------------|
| **Job** | `Job` / `CancellableJob` / `IteratingJob<T>` | Cron, one-shot, ad-hoc via UI | Async timeouts (`setAsyncThread(true)`) | None — runs under a designated user |
| **ViewBackgroundTask** | `ViewBackgroundTask<T>` | Triggered from UI action | Async timeouts | Full — `execute(bean)` against cached conversation |

### Job Infrastructure

- **`JobScheduler`** — scheduling facade for one-shot, dated, cron, scheduled reports, background tasks, restore orchestration, and content GC.
- **`QuartzJobScheduler`** — Quartz-backed implementation registering module-declared jobs at startup; triggers via `runOneShotJob()` / `runBackgroundTask()`.
- **`AbstractSkyveJob`** — Quartz bridge wrapping transaction lifecycle and persisting execution history.
- **`JobMetaData`** — module XML descriptor carrying display name, class, and owning module.
- **`NaturalCronExpressionParser`** — converts human-readable phrases (e.g., "every weekday at 9am") to validated six-field cron expressions.

### ViewBackgroundTask vs Job

A `ViewBackgroundTask` is a short-running asynchronous process kicked off from a UI interaction. It operates against the same persistence instance and conversation cache as the originating request — same L1 cache, same local UI mutations. A `Job` is a long-running scheduled process with its own transaction lifecycle, independent of any UI conversation.

---

## 21. Reporting

```mermaid
flowchart TD
    subgraph Jasper["Jasper Reports"]
        JR["JasperReportUtil"]
        SDS["SkyveDataSource<br/>(fields → bindings)"]
        SDE["SkyveDocumentExecuter<br/>(document query language)"]
        JRXML["JRXML templates"]
    end

    subgraph FM["FreeMarker"]
        FRU["FreemarkerReportUtil"]
        RT["ReportTemplate<br/>(persisted markup)"]
        RD["ReportDataset<br/>(BizQL/SQL/class)"]
    end

    subgraph Compile["Build-Time"]
        CJM["CompileJasperReportMojo<br/>(Maven)"]
    end

    JRXML --> CJM
    CJM --> JR
    JR --> SDS
    JR --> SDE
    RT --> FRU
    RD --> FRU
```

### Jasper Integration

- `JasperReportUtil` — runs bean, SQL, or metadata-driven reports; injects `RESOURCE_DIR`/`SUBREPORT_DIR`; resolves compiled reports via repository metadata.
- `SkyveDataSource` — binds Jasper fields to Skyve bindings; field descriptions yield formatted values; `THIS` and `USER` expose current bean/user.
- `SkyveDocumentExecuter` — custom query executer for document-language JRXML.
- `CompileJasperReportMojo` — Maven mojo compiling `.jrxml` to `.jasper` at build time.

### FreeMarker Integration

- `FreemarkerReportUtil` — template loading, HTML-to-PDF conversion, download support.
- `ReportTemplate` — persisted report template with markup, parameters, and dataset definitions.
- `ReportDataset` — typed dataset metadata (BizQL, SQL, constant, class-backed via `BeanReportDataset`).
- `ReportParameter` — typed parameter with `setReportInputValue()` for execution-time overrides.

Reports are declared in module metadata and resolved by `ProvidedRepository.getReportFileName()` using customer/document/report name with Jasper/FreeMarker suffix conventions.

---

## 22. Import / Export

### BizPort (Full Graph Exchange)

- **`BizPortWorkbook`** — workbook root for bulk Excel exchange; owns sheets by module/document key with validations, dropdowns, and FK constraints.
- **`StandardGenerator`** — derives workbook structure from document metadata; recursively exports object graphs via collection/join sheets + FK columns.
- **`StandardLoader`** — reconstructs beans from document sheets; links associations via FK columns; links collections from collection sheets.
- **`BizExportAction`** / **`BizImportAction`** — metadata action extension points.

### Quick Import/Export (Tabular)

- **`AbstractDataFileLoader`** — simpler metadata-driven tabular import mapping columns to bindings with referential integrity support.
- **`CSVLoader`** — CSV implementation with text/date/numeric coercion.
- **`DataFileField`** — per-column mapping rule (binding, required flag, converter, load action: SET_VALUE, LOOKUP_EQUALS, LOOKUP_LIKE, CONFIRM_VALUE).
- **`POISheetGenerator`** — tabular export writing bindings/query results to styled `.xlsx`.

### Backup / Restore

- **`BackupJob`** / **`RestoreJob`** — cancellable jobs producing/consuming versioned ZIP archives with schema handling and content restore.
- **`BackupUtil`** — platform-independent backup/restore (backup from SQL Server, restore to H2).
- **`ExternalBackup`** / **`AzureBlobStorageBackup`** — off-site storage integrations.
- **`ExportedReference`** — tracks cross-module references for dependency ordering during restore.

---

## 23. Spatial

Geometry is a **first-class attribute type** in Skyve — not an add-on. Spatial capabilities are woven through the type system, persistence layer, query API, and UI rendering.

```mermaid
flowchart LR
    Attr["Geometry Attribute<br/>(JTS Geometry)"]
    Dialect["Skyve Hibernate Dialect<br/>(per-database spatial)"]
    DB["Native Spatial Column<br/>(PostGIS / GeoDB / etc.)"]
    Filter["DocumentFilter<br/>(spatial predicates)"]
    MapModel["MapModel / MapFeature"]
    UI["Map Widget<br/>(viewport query)"]

    Attr --> Dialect
    Dialect --> DB
    DB --> Filter
    Filter --> MapModel
    MapModel --> UI
```

### Spatial API

- **`DocumentFilter`** — fluent spatial predicates: `within`, `contains`, `crosses`, `disjoint`, `intersects`, `overlaps`, `touches`.
- **`MapModel<T>`** — SPI returning map features for a viewport geometry.
- **`DefaultMapModel`** — binds geometry field, clips by map bounds, emits `MapItem`/`MapFeature`.
- **`DocumentQueryMapModel`** — drives map directly from metadata query.
- **`ReferenceMapModel`** — maps collection/association from current bean into features.
- **`GeometryConverter`** — converts JTS Geometry values to/from WKT text.

### Database Spatial Support

| Dialect Delegate | Database | Capabilities |
|-----------------|----------|--------------|
| `PostgreSQLSpatialDialectDelegate` | PostgreSQL/PostGIS | EWKB conversion, PostGIS typing, DDL checks |
| `MySQLSpatialDialectDelegate` | MySQL | WKB conversion, index adaptations |
| `SQLServerSpatialDialectDelegate` | SQL Server | Geometry encoding/decoding, uniqueness handling |
| `AbstractH2SpatialDialect` | H2 (GeoDB) | Test-oriented spatial base |
| `MySQL5SpatialFunctions` / `MySQL8SpatialFunctions` | MySQL | Registered spatial function sets (distance, buffer, intersection, union) |

---

## 24. Extension Points

```mermaid
flowchart TD
    subgraph Lifecycle["Bean Lifecycle (Bizlet)"]
        NI["newInstance()"]
        PS["preSave()"]
        POS["postSave()"]
        PD["preDelete()"]
        V["validate()"]
        PR["postRender()"]
    end

    subgraph Intercept["Interceptor Chain"]
        BI["beforeSave()"]
        AI["afterSave()"]
        BD["beforeDelete()"]
        AD["afterDelete()"]
    end

    subgraph Plugin["Plugin Architecture (PF4J)"]
        AI2["AddIn base class"]
        AIM["AddInManager"]
        P4J["PF4JAddInManager"]
    end

    subgraph DI["Dependency Injection"]
        CDI["SkyveCDIProducer"]
        SI["Spring @Autowired"]
    end

    NI --> PS --> POS
    PD --> V
    BI --> BD
    AI --> AD
```

| Extension Point | Mechanism | Declaration |
|----------------|-----------|-------------|
| **Bizlet** | Subclass `Bizlet<T>` per document; lifecycle callbacks from `newInstance` through `postRender` | Convention: `{module}.{document}.{Document}Bizlet` class |
| **Interceptor** | Implement `Interceptor`; before methods can short-circuit; after methods run in reverse order | Declared in customer XML metadata |
| **Observer** | Implement `Observer` for startup, shutdown, login, logout, backup, restore events | Declared in customer XML metadata |
| **Converter** | Implement `Converter<T>` for custom type↔display conversion | Referenced in attribute metadata |
| **Validator** | Implement `Validator<T>` for custom validation rules | Referenced in converter or attribute metadata |
| **AddIn (Plugin)** | Extend `AddIn` base class; discovered via PF4J `AddInManager` at runtime | Packaged in separate Maven module; placed in add-ins directory |
| **CDI/Spring** | `SkyveCDIProducer` exposes `Persistence`, `Repository`, `Caching`, `JobScheduler`, `AddInManager` | Standard `@Inject` / `@Autowired` |

### CDI Proxies

`PersistenceInjectable` and `RepositoryInjectable` are stateless, serializable proxies that delegate injected calls to `CORE` at use time — ensuring CDI-injected services always resolve to the current thread's active instance.

---

## 25. Caching

| Cache Region | Implementation | Purpose |
|--------------|---------------|---------|
| Conversations | `ConversationCacheConfig` → EHCache | Serialized `WebContext` per browser tab (idle-expiring) |
| GeoIP | `DefaultCaching` | Cached geolocation lookups |
| Session | `DefaultCaching` | Session-scoped application data |
| App | `DefaultCaching` | Application-scoped shared data |
| Hibernate L2 | `HibernateCacheConfig` | Entity and collection caching (declared in document metadata via `<persistent>` cache element) |

### Cache API

- **`Caching`** — management API for creating, retrieving, destroying, and inspecting cache regions (EHCache and JCache).
- **`CacheConfig`** — abstract descriptor declaring name, sizing, expiry, key/value types.
- **`EHCacheConfig`** — Ehcache-specific: disk/persistence options, heap/off-heap sizing.
- **`JCacheConfig`** — provider-neutral shared caches.
- **Conversation caching** — `StateUtil` serializes `WebContext` into the conversations region keyed by conversation UUID; validates session ownership on restore.
- **Document metadata** — `<persistent>` element declares a named cache region; `<collection>` elements can specify shared cache names.
- **`SingletonCachedBizlet`** — memoises singleton document `bizId`s; relies on Hibernate L2 cache for actual bean retrieval.
- **`SkyveContextListener`** — initializes conversation cache sizing/expiry from `state.conversations` deployment configuration.

---

## 26. Web Services & APIs

### REST Endpoints

- **`RestService`** (`@Path("/api")`) — generic CRUD REST endpoint for document instances (JSON retrieval, creation, update, deletion). Blocked by `ForbiddenFilter` by default; deployments opt-in by swapping filter configuration.
- **`JaxRsActivator`** — JAX-RS `Application` subclass activating endpoint registration.
- **`MetaDataServlet`** — serves document/view/menu metadata as JSON for JavaScript clients.
- **`DocsServlet`** — forwards `/docs` to Swagger UI page.

### Shaped Payloads

`JSON` utility class in `org.skyve.util` marshals beans with optional property-name projection, enabling shaped payloads that expose only the fields needed by a particular client.

### Push Infrastructure

- **`PushMessage`** — server-to-client command envelope for growls, message displays, rerenders, and named JavaScript function invocations.
- **`SseApplication`** — JAX-RS `/sse` bootstrap for server-sent events.
- **`SseClientHandler`** — `PushMessageReceiver` streaming messages over SSE with bounded queueing, keep-alives, reconnection IDs, and per-user/global connection caps.

### JavaScript API & Injection

- **`Inject`** — view metadata element inserting custom script at the tag location during rendering.
- **`InjectBinding`** — injects bound field values into surrounding layout/script.
- **`HTMLResources`** — tenant extension hook for injecting customer-specific CSS.

### Content Remoting

- **`RestRemoteContentManagerServer`** — JAX-RS endpoint at `/rest/content` for inter-Skyve-server attachment operations (explicitly not internet-facing).
- **`RestRemoteContentManagerClient`** — HTTP client forwarding content manager calls to another Skyve server.
- **`JDBCRemoteContentManagerServer`** — JDBC-callable function bridge for remote content operations.

### Agent service

An AI agent acts for a user, with that user's permissions or fewer, through a bearer token the user issued. It is off
unless the customer lists roles in `<agentRoles>` (`User.canUseAgents()`). A `read` token's agent reads; a `write`
token's agent also works on records through their views, in conversations.

```mermaid
flowchart LR
    Client["MCP client<br/>(agent)"] -->|"POST /mcp<br/>Bearer token"| Mcp["McpServlet<br/>(transport)"]
    Mcp -->|"authenticate, tools,<br/>call, confirm"| Service["AgentService<br/>(EXT.getAgentService)"]
    Service --> Tokens["AgentTokens<br/>(ADM_AgentToken)"]
    Service --> Gate["Gate: scope,<br/>rate limit, log"]
    Gate --> Tools["Read tools<br/>(AgentDiscovery, AgentQuery)"]
    Gate --> Engine["ConversationEngine<br/>(conversation tools)"]
    Engine --> Store["AgentConversations<br/>(agentConversations cache)"]
    Engine --> Guard["ViewGuard, ActionAvailability<br/>+ bizlets, persistence"]
    Tools --> Access["UserImpl access checks<br/>+ document permission scopes"]
```

- **`AgentService`** (skyve-ext, `org.skyve.agent`) — the protocol-neutral contract: `authenticate` a token to an
  `AgentPrincipal` (the user, a stable key per token, who acted, the token's scopes), list the `tools` a principal may
  call, `call` one, `confirm` an operation the person confirmed, and the `instructions` that tell an agent where to
  start. An `AgentAnswer` is a result or a refusal (a code, a plain-text message, and perhaps a `detail` and an
  `AgentConfirmation`). Installed by `SkyveContextListener` as a static singleton (`AgentServiceStaticSingleton`);
  every transport goes through it, so every tool passes one gate.
- **`DefaultAgentService`** (skyve-web) — finds the token by its SHA-256 hash, refuses an expired one, then loads a
  fresh copy of its user (`retrieveUser`, so an inactive user or one with no roles is refused) and refuses the public
  user, a user with no agent role and one who must change their password. A `write` token's principal holds both
  scopes. It marks the user with who is acting (`User.getActedBy()`), which `RDBMSAuditInterceptor` writes to
  `ADM_Audit.actedBy`, and `SuperUser(User)` keeps. Each authenticated request counts once against a limit of
  `agent.requestsPerMinute` requests a minute per user (`skyve.json`, 120 by default), all of the user's tokens
  together (in `UtilImpl.AGENT_REQUESTS_PER_MINUTE`; in memory, per node; over it, `authenticate` throws
  `AgentRateLimitException`, which `/mcp` answers 429 with `Retry-After`). Each call is checked against the token's scope, run with the user as the persistence's
  user, and logged once; Skyve's `SecurityException`, `ConversationEndedException` and validation messages are
  answered as refusals (`security`, `conversationEnded`, `invalid` with the messages as text).
- **The read tools** — `describeSystem`, `describeDocument`, `searchMetadata` and `query`. They see what the user's
  menus and document permissions allow, through the same access checks (`UserAccess`) and query scopes as the UI,
  and answer a document or list the user cannot see as one that does not exist. `query` reads a query, a document's
  default list, or a document's list model that a list item of the module's menu offers the user (document and
  model), checking the model as the browsers' list servlets do: `UserAccess.modelAggregate` in the agent UX/UI, then
  `canReadDocument` of the model's driving document. A model only a view's list widget lists answers `notFound`,
  though the widget grants its `modelAggregate` access: such a model may read the view's bean, which `query` does not
  give it, so it is read through its grid in a conversation (`rows`). `describeSystem` lists those lists, and the menu's edit items (`edits`) whose documents `open`
  would open, by the checks `open` makes (the agent UX/UI's singular access and `canAccessDocument`), so a document
  the user cannot read but can open is reached through its edit item. A date (yyyy-MM-dd) compared with a dateTime or timestamp column compares with that whole day, as
  both browsers filter a column shown as a date (`notEquals` is before it, after it, or no value). Values are typed
  JSON by attribute type (`AgentValues`), never display text. A read's transaction is the caller's, which rolls it
  back.
- **The conversation tools** (`write` scope) — `open`, `observe`, `set` (one binding or an ordered list, all or nothing;
  a cell of an inline grid by `grid` and `row`), `get`, `action`, `find`, `save`, `ok`, `cancel` and `delete`, the
  grid and zoom tools `rows`, `select`, `add`, `remove`, `zoomIn` and `zoomOut`, `answer`, and the file tools `attach`
  and `download`, defined with their JSON schemas in
  `AgentTools` and run by `ConversationEngine` (skyve-web, package-private). The tools' names, argument and answer keys
  and limits are the public `AgentToolNames`, which the SAIL engine executor and its endpoints use too, so a client
  cannot keep a stale copy. The engine drives a view as a browser
  would, with the view as the guard: `ViewGuard` (skyve-core) records what the view shows, hides and disables, with each
  field's label, help and group titles; `ActionAvailability.directOffer` decides which actions the view offers, and
  which of them it shows but disables (a toolbar action in the action panel, or a button in a visible container, that
  is visible but disabled), which the observation lists with `disabled: true` and `action`, `save`, `ok`, `delete`
  and `zoomOut` refuse `disabled`, as a disabled field is refused (an action the view hides, or the user's role may not
  run by `ViewActionPrivileges`, stays out, and running the latter is refused `security`; `cancel` always runs);
  a combo's, radio group's or lookup's value must be one the widget would offer (`find` lists a lookup's candidates
  through its own list model and filter parameters). Views are selected for the `agent` UX/UI (`UxUi.AGENT_NAME`),
  which admin's router declares and `DefaultUxUiSelector` never chooses for a person, and every access check is made
  in it (`User.canAccess(access, UxUi.AGENT_NAME)`), so a menu item whose `<uxui>` list omits `agent` is not an
  agent's and a module with nothing for one is left out of `describeSystem`. A `secret` attribute is never observed,
  set or got, and `admin.AgentToken` cannot be opened. A handler's client-only event actions (`setDisabled`,
  `setInvisible`, `toggleDisabled`, `toggleVisibility`) are emulated as SmartClient runs them: each frame keeps a
  record (`ViewGuard.ClientOverrides`) of the states they forced, whose conditions are read from a snapshot of the bean
  taken at the view's last server answer; the observation lists it as `clientOverrides`, and the guard refuses a field
  it hides or disables and lets the agent read and set one it shows or enables, whatever the field's own condition,
  as SmartClient's server (`ViewJSONManipulator`) sends and takes every client-only action's target. A server event
  action on a widget that only such an action shows is refused `actionNotOffered`, as SmartClient's server refuses it
  (`ActionAvailability.check`, made while the record is not empty). Every server answer to the view (a rerender or server event action, an action, a save, an
  inline add, a zoom in from it or a zoom out back to it) clears the record and retakes the snapshot
  (`ConversationEngine.answered`), and a handler list ending in a rerender or server action skips its client-only
  actions. A `listMembership` or `checkMembership` is set by `members` (bizIds, each a member or one of the domain's
  candidates), a geometry as WKT, and the view's visible blurbs, labels, links and progress bars are observed,
  read-only, as `display` (`ViewGuard.Display`). The view's visible tabs are listed in view order as `tabs`
  (`ViewGuard.TabState`, collected in the same walk): each with its title, its group and `disabled: true` when it,
  its tab pane or an enclosing tab or tab pane is disabled, as SmartClient disables a tab (a box passes enabled
  through); a tab hidden by itself, its tab pane or an enclosing tab, tab pane or box is left out. The engine shows every tab's fields at once, so a tab's state changes nothing an agent can do; it tells
  the SAIL engine executor's `tabSelect` and `testWidget` of a tab what the renderer would do. Client-only event
  actions target a binding, never a tab, so they never change one. Around each operation the engine sets the persistence's audit context
  (`AbstractPersistence.setAuditContext`), from which `RDBMSAuditInterceptor` fills `ADM_Audit.actionName` (the action's
  class name, `Save` for both `save` and `ok`, or `Delete`; none for `open`, or for a `set` whose change handlers run
  no action), `conversationId`, and `taskRun`, the task run of the call's principal (`AgentPrincipal.taskRun`, which
  `DefaultAgentService` hands to the engine; null for a call no task run made, and a run longer than the column is
  refused). `find` matches its text as PrimeFaces' lookup does (a `LIKE`, so case follows the database).
- **Grids and zoom** — an observation lists the view's visible grids last (`grids`): a data grid's rows (bizId,
  column values, `canZoom`, `canRemove`) and a list or tree grid's (with module, document and, for a tree, `parentId`),
  at most 50 a grid with `total` and `truncated`; `rows` pages one grid (at most 200 a page) and filters and sorts a
  list grid on its filterable and sortable columns (a query's pages are in a total order, bizId breaking ties; a list
  model's are in the model's own order). A list whose model has no filter (as admin's backups) is listed and its rows
  found by reading it a page at a time, up to its first 10,000 rows (`ConversationEngine.MAX_SCAN_ROWS`; a row after
  them is `notFound`), but a filtered page of it is refused `badRequest`. A data grid's column of a combo or radio
  group whose domain is constant or variant lists its `options`, as a field does (a dynamic domain's are each row's
  own, so none are listed). A secret column is never listed. Each observation reads every list grid of the view
  again, so a view with several list grids costs a query each per call. `select` without a row deselects, as each
  browser's Deselect does: it clears the grid's selected id binding and runs its selected handlers, after the same
  guard and policy checks as a select; a grid whose binding holds no id runs nothing, as a browser sends nothing.
  `ViewGuard.Grid` decides what a grid offers and `ActionAvailability.frameOffer` the OK, Cancel, ZoomOut and
  Remove buttons (OK and ZoomOut listed disabled when the view disables them; Cancel never, as it always runs; Remove only
  when it can run). Zooming
  pushes a frame on the conversation's `AgentWebContext` (`Frame`: a data grid row, an association's `zoomIn`, a
  lookup's Edit or New, or a list grid row in a `continueConversation` list grid); the observed record, view and
  guard are the top frame's, and its bean is reached from the root each call. `zoomIn` and `add` run the child's
  bizlet `preExecute` (`Edit` or `Add`). A frame the agent could not leave is refused up front: `zoomIn` and `add` are
  refused `notForAgents` when the handlers zooming out would run (the grid's edited, or the lookup's edited or added
  handlers) hold a `never` action, and a lookup's Edit whose edited handlers do gives way to a `zoomIn` widget on the
  same binding. A list grid that continues the conversation opens a record (zoom or add) only while the record
  below, and any list grid record opened above it, has no unsaved changes (`Bean.hasChanged()`, SmartClient's
  `_changed` test), refused `disabled` otherwise, as SmartClient refuses: the record shares the conversation's
  persistence, so its save would also write the changes below it. Cancelling or deleting such a record clears the
  conversation's session and reads the conversation below again from the database, so that nothing the record changed
  or reached is written by a later save of the record below; a change below that is not the record's own (made by
  application code while it was open; the record's graph stops at the records below, which it usually references) refuses
  the cancel or delete `unsupported` rather than lose it, and a record below that is gone, or that the user may no
  longer read, ends the conversation (`notFound`, `security`). The re-read keeps what the database holds: values the
  records below held only in memory (non-persistent or untracked attributes, and what their `preExecute(Edit)` set)
  are not kept, unlike SmartClient. Every delete clears the session first, as both browsers do, so
  its flush writes no other record's unsaved change. `zoomOut` runs `preExecute(ZoomOut)`, validates the child against its
  document and bizlet (an invalid child keeps the frame), pops it, orders a data grid's collection, and runs the
  grid's edited or the lookup's edited or added handlers; `remove` runs `preExecute(Remove)` and the grid's removed
  handlers. `remove` with no row removes the row zoomed into only as SmartClient's zoomed-in view offers it: a data
  grid's row of a grid that offers remove, not yet saved or with the user's right to delete it (an association is
  cleared with `set` to null, never removed). Save, ok and delete are refused `zoomedIn` below the record, and
  zoomOut `notZoomedIn` at it. A list grid
  that does not continue the conversation opens its row (zoom) or a new record (add, with the grid's filter
  parameters as new parameters) in a new conversation whose answer names the one it came from (`openedFrom`); the
  old one is unchanged. Every operation checks the user's rights on the row's document as the renderers do (read to
  zoom, update to edit through a lookup or to set an inline cell, create to add, delete to remove a row from its grid
  or a saved row from its zoom), and not the record's: the right to update the record is what `save` checks, as for
  a field's `set`.
- **Files** — a content or image field's value in an observation is the stored file's description (`AgentContent`:
  name, media type, size; never its bytes or content id), left out for a file the user may not access
  (`canAccessContent`); each observation looks each shown file up in the content store. `attach` checks the view guard (a `contentSignature` is refused `notForAgents`; a `content`
  widget with `editable="false"` is disabled), the shared upload checks (`UploadChecks` in
  `org.skyve.impl.web.content`, which the Faces upload pages also call: the size limit, file-name whitelist and media
  kind of the category the upload page opens with for the widget), `UserAccess.content` in the `agent` UX/UI and `canAccessContent` on the
  owner, then the handlers' agent policy and hold, and only then stores the file (`FacesContentUtil.handleFileUpload`)
  and sets its id through `set` (`AgentValues.ContentId`, which no JSON decodes to), so the file is never stored for a
  held call. A refusal or rollback after the store leaves a file that nothing references, for the content clean-up.
  `download` checks the same access, then the stored length against 1 MiB (`AgentContent.DOWNLOAD_MAXIMUM_BYTES`)
  before reading the bytes. Download, upload, BizPort, report and print actions are refused `unsupported` by kind
  (`PolicyGate.transferKind`), as a button and as a handler's action, and a background task names its class.
- **Agent policy** — `AgentPolicy` (skyve-core, `org.skyve.metadata.controller`) is an enum, `allow`, `human` or
  `never`, that `ServerSideAction.getAgentPolicy()` returns (a default method returning `allow`; a Java action
  overrides it with a constant). A metadata action declares it in its behaviour `<action>`'s `agentPolicy` attribute
  (`ActionMetaData` holds exactly what the XML says, null when absent), and `ServerSideMetaDataAction` returns it,
  `allow` when absent. The engine reads it from the action the customer resolves
  (`Document.getServerSideAction(customer, className, true)`), Java or metadata alike; an `allow` action runs on 1b's
  rule (offered, and confirmed when the view asks). The engine
  checks it, before any handler or action of the call runs, wherever the call can reach the action: its button, a `server` event
  handler during `set` (every value's focus and change handlers), and a grid's or lookup's handlers during `select`,
  `remove` and `zoomOut`; and again as each handler runs, against the document then in hand. `never` is refused
  `notForAgents` (an action the view declares is refused so even when the view does not offer it), checked across
  everything the call reaches before any `human` action is held, as is a handler's action the user may not run
  (`security`); `human` holds the whole call before any of its
  handlers or actions runs (for `set`, the dry pass that sets the call's own values runs only the code that reads or
  assigns a value: conditions, lookup queries and list models, dynamic domains and setters), and the person is asked about the record the handlers run on, as the conversation has it
  (below the frame, for `zoomOut` and a zoomed-in `remove`; for `set`, with the call's own values set, none of their
  handlers run, so that a value the call would refuse refuses it first), naming each action with how many times the
  call runs it ("Run Human Action (3 times)?"), followed by each action's question: its view action's `agentConfirm`
  property (an i18n key or text) formatted against that record, when every `{binding}` part is one an agent may see
  (`AgentDiscovery.isExpressionDescribed`, as for the record's title), else its view `confirm` text; the question is
  plain text, a formatted value data. `agentConfirm` is for the agent's hold only: the browsers show `confirm` as it is
  and format no binding in it, so `confirm` stays free of them (`Share`'s names whom it shares with:
  "This shares Kitchen Sink.SavedClaim with the user bob."). The confirmation covers that many runs of each action, keyed by module,
  document and class, and a run beyond them is held again. A policy that cannot be read
  (a class that is not a server-side action) is refused `unsupported`, never taken as `allow`. The observation lists
  each offered action with its `policy` (`human` or `never`; absent when `allow`), so an agent knows that a person
  will be asked, or that only the person can run it in Skyve.
- **`AgentWebContext` and `AgentConversations`** (skyve-web) — a conversation is an `AgentWebContext`, an
  `AbstractWebContext` with no HTTP session: it keeps growls and messages as text, refuses background tasks, holds
  the principal key that opened it, a pending confirmation and a pending question, and its `cacheConversationAndCycleTransaction()` keeps
  it in the agents' cache, never the browser's. `AgentConversations` keeps them serialised in the `agentConversations`
  Ehcache (`UtilImpl.AGENT_CONVERSATION_CACHE`, the required `state.agentConversations` of `skyve.json`), keyed by the
  conversation's key; only the principal key that opened one may resume it (anything else is `conversationEnded`). An
  in-memory index keeps at most 20 open conversations per principal key, forgetting the oldest, and a lock per
  conversation refuses a second concurrent request (`busy`). Each conversation runs on its own persistence
  (`AbstractPersistence.newInstance()`), made the thread's for the call, after the service has rolled back the
  caller's transaction, so that a call holds one database connection: a call that changed the conversation commits
  and keeps it; a refused or failed call rolls back and leaves it as it was, except a held delete's pending
  confirmation and what application code had already kept with `cacheConversationAndCycleTransaction()`. The index
  and locks are in the node's memory (a restart forgets them), so a cluster routes `/mcp` by the `Authorization`
  header.
- **Confirmations** — an action, a save or a delete with a view confirmation text is refused `confirmationRequired`
  (with the text in `detail`) until the agent sends `confirmed: true`. A delete, and any call that reaches a `human`
  action, then waits for the person: every other action runs on `confirmed: true` alone. A held call is rolled back
  (nothing of it is kept); for a delete the engine reads the record as stored (a record changed or deleted elsewhere is
  refused `invalid` there, before the person is asked). It stores a `PendingConfirmation` in the conversation (5
  minutes, bound to the tool, a digest of the call's arguments that ignores their order, the operations confirmed with
  how many runs of each, and the root record's bizId and optimistic lock, titled with the business key of the record
  the call works on, as the conversation has it, or for a delete as stored) and the service answers
  `humanConfirmationRequired` with an `AgentConfirmation`, keeping only that write; any kept change to the conversation
  clears it. `AgentService.confirm`, with the confirmation's id, the same tool and the refused call's arguments, checks
  the pending entry (compared in constant time) against the conversation as cached, clears it, and runs the whole call
  again with those operations allowed, so the confirmation is used up whatever the call answers; another `human` action
  the call then reaches is held in turn. Nothing withdraws it otherwise: a person's decline, which the transport answers
  itself, leaves it until it expires. A transport that cannot ask the person never shows the id.
- **Questions** — the engine asks application code's questions (`Dialogs.ask`) as SmartClient does: `set`, `action`,
  `save`, `ok`, `delete`, `add`, `remove`, `select` and `zoomOut` mark the request askable
  (`DialogsProtocol.markAskable`), and the engine unmarks it before the observation and `postRender`, when it opens a
  list grid's record (a form load), and in `AgentWebContext.cacheConversationAndCycleTransaction()` (what was committed
  cannot be rolled back), so a question there fails loudly (`IllegalStateException`). Each conversation call unmarks and
  clears the answers at its start and end. `DefaultAgentService` catches the `QuestionException` by the cause chain
  (application code may wrap it), rolls the call back, and stores a `PendingQuestion` on a re-read copy of the cached
  conversation, as a hold is stored: the client call's tool and argument digest, the root record's bizId and optimistic
  lock, 5 minutes, single use, the replay (the call that asked, its arguments as JSON, and the answers so far, as
  `DialogsProtocol.Answer`s), the runs the person confirmed for it, and what was asked (title from the engine's current
  frame, message as text, buttons, the ones that end the call). It answers `questionPending` with the question (`asked:
  true`), typed for a transport as `AgentAnswer.question()` (an `AgentQuestion`, with the buttons that go on), and the
  observation shows it. While it waits only `observe`, `get`, `find`, `rows`, `download`, `cancel`
  (which drops it) and its answer run; anything else is refused `questionPending` (`asked: false`). The agent answers
  with the `answer` tool (by id); a transport answers for the person with `AgentService.answer`, which also checks the
  tool and arguments of the call it retries. Either uses the question up, then sets every answer on the request
  (`DialogsProtocol.setAnswers`, which `DefaultDialogs` reads before the browsers' `_q` parameter) and runs the stored
  call again; an answer that declines (none, or a button that ends the call) runs nothing. A hold raised in a replay,
  and a question in a confirmed replay, carry the replay and the confirmed runs, so nothing is asked twice. The rollback
  undoes only the transaction: `addAfterCommit` work is dropped and runs once after the answer, but work the asking code
  started outside it before it asked (`EXT.runAsync`, asynchronous mail, calls to other systems, stored content) is not
  undone and runs again on the replay, as on a browser's resent request. A `human` action reached at run time after
  `cacheConversationAndCycleTransaction()` fails loudly rather than being held, as a question there does (the cached
  conversation is half applied; `AgentWebContext.isCycled()`). The replay keeps the call's arguments, so an `attach`
  whose field handler asked would keep its file (base64) in the cached conversation until the question is answered,
  cancelled or expires; no content widget takes handlers today. Each answer is logged with the call it replays:
  principal, conversation, person or agent, the question's dialogs id and the code.
- **`McpServlet`** (skyve-web, `/mcp`) — the Model Context Protocol's Streamable HTTP transport with JSON answers, for
  both protocol eras on one endpoint (revision 2026-07-28, and 2025-03-26 to 2025-11-25 through `initialize`). It is
  stateless towards clients: Spring Security gives `/mcp` a chain of its own (`mcpFilterChain`, before the main chain)
  that permits the path, creates and reads no HTTP session, takes no remember-me cookie and saves no request, because
  the servlet authenticates the `Authorization: Bearer` token itself (never one in the URL).
  `RequestLoggingAndStatisticsFilter` neither reads the session nor counts a hit for it, and its HTTP trace masks
  credential headers and token parameters. It checks, in order, the `Origin` (a browser page of another site is
  refused), the remote address (20 failed authentications a minute, then 429 before the token is looked up; a 401 or 403
  counts), the token, so that no body is read without a good token and those refusals carry no id, then the body (one
  JSON-RPC message, read as typed JSON so no class is instantiated, of at most 64 KiB for a `read` principal and, for a
  `write` one, 64 KiB plus a file at the content upload limit in base64 with a sixteenth for escaped slashes,
  `McpServlet.bodyLimit`; a declared `Content-Length` over it is refused unread; WildFly's listener `max-post-size`,
  10,485,760 bytes by default, refuses a larger body with an HTML 413 before the servlet, capping an attachment at about
  7.8 MB unless it is raised, which raises it for every request on that listener, browser uploads included, see
  [The agent service](skyve-12-changes.md#the-agent-service)), then the request metadata headers
  (`MCP-Protocol-Version`, `Mcp-Method` and `Mcp-Name`, checked in `McpHeaders`), even for a notification.
  `tools/list` gives each tool's MCP annotations, hints that no check reads: a tool that changes nothing is read-only
  and closed; one that opens, zooms in or adds is additive; one that may overwrite or remove in the application is
  destructive, `select` and `zoomOut` included, as they run the view's handlers, which may set values and run server
  actions as `set` does; `action`, `answer`, `runTask` and `endTask` are destructive and open world; no tool that
  changes something is idempotent. A client may keep `tools/list` for up to 5 minutes (`ttlMs`), so its tools can lag
  the user's roles and the customer's overrides by that long; every call is checked afresh. A refusal is
  a tool error whose JSON carries the code, the message and the detail's members. A held call is asked of the
  person through MCP's multi round-trip form elicitation when the request is of revision 2026-07-28 and declares form
  elicitation: `input_required` with one boolean field and the confirmation's id as `requestState`, its message naming
  the operation and the record; the retry's `accept` with `true` calls `confirm`, any other answer is refused
  `humanDeclined` without calling the service. A question is asked the same way: `input_required` with one string field
  whose `enum` is the buttons that go on, titled with the record, and the question's id as `requestState`; the retry's
  choice calls `AgentService.answer`, and a decline, cancel or acceptance without a choice uses the question up through
  it and is refused `humanDeclined`. A retry with a `requestState` that answers nothing asks again: a task run's wait
  is answered again as the run answered it (`DefaultTaskRunner.askedOf`), never by running the task afresh, a
  `runTask` retry whose wait is gone is refused `confirmationExpired`, and any other call is made again. A `download` result's base64 `data` is taken out of the structured content and sent
  as a second content block: an `image` block for PNG, JPEG, GIF and WebP whose bytes start with that format's
  signature, otherwise an embedded `resource` with a `skyve:content/<binding>/<file name>` URI and the file's `text` for
  a text, JSON, XML or CSV type whose bytes decode strictly in the charset its type names (UTF-8 when it names none
  or one Java does not support), else its `blob` (the server declares no
  `resources` capability: the URI names the file and cannot be read). The request's own transaction ends in a rollback
  (a conversation tool has already ended it); only the token's last use and a conversation's own work are written. An
  unexpected failure answers a logged reference, never its message.
- **Tokens** — `admin.AgentToken` rows, issued by the user (`admin.AgentUser`) with the scope `read` or `write`, shown
  once and stored as a hash, at most 10 live per user and 90 days each; revoking deletes the row. See
  [The agent service](skyve-12-changes.md#the-agent-service) for switching it on.

#### Tasks

A task is a named, described job an agent runs in one call instead of driving views step by step: a module's
`tasks/<Name>.xml` file of steps (or a Java class), with typed inputs and outputs, or the same XML stored as data in
`admin.Task` (a stored task, below). A run takes the same engine calls, through the same gate and guard, as the agent
would take itself, as the same principal, so a task can do nothing its caller could not.

```mermaid
flowchart LR
    Tools["searchTasks, describeTask (read)<br/>runTask, endTask (write)"] --> Catalogue["TaskCatalogue<br/>(WholeTaskCatalogue)"]
    Catalogue --> Files["FileTaskCatalogue<br/>(task files)"]
    Catalogue --> Stored["DatabaseTaskCatalogue<br/>(admin.Task rows)"]
    Tools --> Runner["TaskRunner<br/>(EXT.getTaskRunner)"]
    Runner --> Runs["TaskRuns<br/>(waiting runs)"]
    Runner --> Interpreter["TaskInterpreter<br/>(statements) / JavaTasks"]
    Interpreter --> Caller["TaskCaller<br/>(budget, conversations)"]
    Caller -->|"AgentService.call<br/>(as the principal)"| Service["DefaultAgentService<br/>gate + ConversationEngine"]
```

- **`TaskCatalogue`** (skyve-ext `org.skyve.agent`; `AgentTasks.CATALOGUE` is skyve-web's `WholeTaskCatalogue`,
  over `FileTaskCatalogue` and skyve-ext's `DatabaseTaskCatalogue`) — the tasks a user may run, keyed `module.Name`
  (task files, read from the repository with `getTaskNames` and `getTask`, each replaced by its customer's override)
  or `saved:<module>.<Name>@<owner bizId>` (saved tasks), every store through the same visibility. A task is listed only if the user holds
  one of its roles (when it names any; a role is the task module's or `module.role`) and can open the document of its
  first `new` or `open` (`AgentDiscovery.canOpen`, the conversation's own check). `search` matches text in the title
  and description, ignoring case, and filters by module and by effect ("at most", in the order `reads`, `creates`,
  `updates`, `deletes`, `external`); `find` answers `null` for a task the user may not see, so an agent cannot tell it from one that does not exist.
  A task's title is its name split at its capitals; its summary is its description's first sentence, at most 200
  characters.
- **The tools** (`AgentTasks`, registered in `AgentTools`) — `searchTasks` and `describeTask` are read tools,
  `runTask` and `endTask` write tools, so a `read` token lists the first two only. `describeTask` answers the contract: the inputs
  and outputs as JSON Schema from one mapper (`AttributeSchemas`, the same attribute shapes the runner decodes inputs
  by, so the two cannot drift), each property with an `x-skyve` object (attribute type, domain type, constant or
  enumerated values, document, display binding, group and bound attribute) for a form drawn from the contract, plus
  the confirms and holds the validator's scan finds and, for a task that does not validate, its problems under
  `invalid`. An input or output bound to a `secret` or view-only attribute is drawn empty, and a related document the
  user cannot open is not named. The `x-skyve` keyword is Skyve's own, so a client that compiles these schemas with
  Ajv's strict mode must register it (`addKeyword('x-skyve')`) or compile them non-strict; the TypeScript MCP SDK
  (2.x and 1.x), the Inspector and Claude Code take them as they are. One check (`AgentTasks.check`) runs before a run, before each `call` (once per callee
  in a run) and in `describeTask`: a task file the repository cannot read is a `load` problem (the catalogue lists it
  as an `UnreadableTask`, so one bad file never hides its module's other tasks); else the validator's problems; else
  the scan with Java actions' policies read (`TaskValidator.scan(..., true)`), whose effect must not exceed the declared
  one and, at `deletes` or more, needs `confirm="human"`. `describeSystem` lists up to 20 of the user's tasks, and the instructions tell an agent to look for a task
  before driving views.
- **Surfaced tasks** (`SurfacedTasks`) — a task file with `surface="tool"` is also a tool of its own, named
  `<module>_<Name>`, listed after the fixed tools to a `write` principal whose user the catalogue's `find` gives the
  task's key to (no copy of its rules), so anyone else, a `read` token included, finds no such tool (`notFound`). Its
  input schema is `describeTask`'s inputs and its output schema `runTask`'s with the task's outputs, each output also
  allowing `null`, both without `x-skyve`; its annotations follow the declared effect, except that a task declared
  `reads` whose steps make a view's handlers run a server action (`TaskScan.handlerActions`, which the derived effect
  does not count for an `allow` action) is annotated as `updates`, never read-only. A call runs the task exactly as
  `runTask` with its key would (`TaskRunner.run`), so its waits, preview, `endTask`, `answer` and audit `taskRun` are
  `runTask`'s, and a reply sent with the tool's name reaches the run. A customer's override of the file is what the
  tool runs and describes; an override that is not valid is listed and refused `taskInvalid`. A stored task is never
  surfaced (the validator refuses `surface` in one), and a Java task may not call a surfaced tool. The validator
  refuses a surfaced task whose tool name is not a valid MCP name (`surfaceName`: at most 128 ASCII letters, digits
  and underscores, with no underscore in the task's name, so no two surfaced tasks make one name); such a name that
  reaches `SurfacedTasks` anyway fails the listing and every call of a surfaced name, loudly. A call looks up its one
  name (`AgentService.tool`), so a fixed tool's call reads no task file. Override, started from a surfaced file, drops
  `surface` from the copy, since a stored task may not carry it, and the tool runs the override.
- **`DefaultTaskRunner`** (skyve-web; `EXT.getTaskRunner()`, installed by `SkyveContextListener`) — finds and checks
  the task, decodes the inputs (unknown, missing or over-long inputs are `badRequest` before any step runs), then runs
  it under a run id. Every call carries `taskRun` (the run id, then the task's key, at most 254 characters) on a derived
  principal, and the agent log line names it after the user, so the log ties each step to its run. A run answers `{run, status: "done", outputs, saved}`. A
  refused step ends it `taskFailed` with the step's path (`steps[2]`, `steps[4].body[1]`,
  `steps[5].call(kitchensink.X).steps[0]`), its statement and the inner refusal under `cause` (because MCP's refusal
  flattens the detail beside its own code and message); a bad expression is `taskExpression`, a budget limit
  `taskLimit`. The task's `onFailure` steps run after `taskFailed` and `taskExpression` (a failure there is reported
  as `cleanup`), never after `taskLimit`. What the run saved before it failed stays saved, and every failure's detail
  lists it under `saved` (a Java task's saves included, as `TaskCaller` records every `ok` and `save`) with the run
  id; an unexpected exception is logged with the run id and answered `taskFailed` with the cause `exception`. Every
  conversation it left open is cancelled when it ends. A Java task's call that would hold for a person or ask a
  question fails the run with the hold or question inside and nothing attached; a file task's run waits instead (see
  below). In `onFailure`, a `cancel` with no record open does nothing.
- **Waits and the run store** (`TaskRuns`, `TaskRun`) — a file task's run can wait: at an `ask` (`<ask variable
  title message>` with `<option code label/>` children; a title and a label at most 100 characters, a message at most
  500, checked at validation) or a `find` that found 2 to 20 candidates (each candidate's bizId as the code, its
  description as the label, candidates that share a description told apart as `Fares (1)`, `Fares (2)`, a number
  skipped when its label is already taken, so no two labels are alike; none is `noMatch`, more than 20 `tooMany`),
  answered
  `questionPending` with an `AgentQuestion`; at a hold or a question of application code inside one of its calls,
  passed on as `humanConfirmationRequired` or `questionPending`; and at its preview or its confirmation (below). Each
  wait gets a new runner id (a UUID); the inner call's id stays in the store, and the person's or agent's reply resumes
  the inner call in-process. The interpreter keeps an explicit cursor (the frame, each statement list and index, each
  loop's items and iteration, each `call`) and a resumed run goes on from the statement after the wait, or reruns the
  statement whose call waited, never an earlier statement, with its frames, variables, conversations, budget (whose
  `maxSeconds` counts working time only), `saved` list and `taskRun`. The store is node-local, per principal key: at
  most 2 runs (`maxRuns`) and 10 conversations held by runs between them (`maxRunConversations`, checked with a place
  held under the store's lock for each call that may open one, so two runs of a key cannot pass it together); a run is refused
  before it starts when its key keeps 15 conversations (`maxConversationsAtStart`), all `taskLimit`. A wait is kept 5
  minutes, a preview 30 minutes from when it was answered; then the run is forgotten and its conversations removed.
  A run that one request is working on is `busy` to any other; a run that is unknown, expired, or lost one of its
  conversations is `taskEnded`. `endTask {run, commit: false}` ends any run of the key that is not busy, at its preview
  or waiting for an answer or a person (its wait withdrawn, so a late reply is `confirmationExpired`), so a run waiting
  for a person who cannot be asked does not hold its place until it expires. A fault while a request checks a run it
  took ends the run, so a run is never left busy. A run that ends any way cancels every conversation it still holds.
  Nothing waits inside `onFailure`: an `ask` there, or a `call` there of a task whose steps ask, is refused at
  validation (`ask`); a hold there fails it, and a `find` there with candidates fails `ambiguous`. No task calls a
  saved task (`saved:` key, P18): a task file, an override or a saved task is refused at the `call` (`storedCall`),
  as validation has no caller whose visibility would resolve it; a saved task may call a task file.
- **Replies** (`DefaultAgentService.gate`) — a confirmation or an answer whose id the runner keeps
  (`TaskRunner.isRunWait`) goes to the runner (`confirm`, `answer`); every other stays the conversation's, so the MCP
  retry paths are unchanged. The agent answers a run's question with `answer` and no `c`; a person's answer comes
  through form elicitation, a decline failing the `ask` so that its `onFailure` runs (over MCP the agent then hears the
  run's failure, with what it saved). The agent's `answer` names the wait by its `id`; any other reply is a person's,
  even one retrying an earlier `answer`, and must retry the call whose answer issued the wait (its tool and a digest of
  its arguments, recorded by the gate), else `confirmationExpired` and the run waits on; a person's reply to a wait
  that is gone is `confirmationExpired` too, whichever call issued it. Each request that resumes a run carries the run's `taskRun`, so its
  audit rows name the run.
- **Preview and `endTask`** (`confirm="preview"`) — the run stops before its first committing statement (`save`,
  `ok`, `delete`, `action`, or the first such statement inside a `call`) and answers `{run, status: "previewed",
  pending, stoppedBefore: {step, statement}, c}`, `pending` being each open conversation's changes as `observe` with
  `changes: true` lists them. The caller may edit those conversations with the ordinary tools; `endTask {run, commit:
  true}` runs the rest from where it stopped and answers as `runTask`, and `commit: false` cancels the conversations
  and saves nothing more (`commit: true` on a run that is not at its preview is a `badRequest`). Over MCP a preview and
  its commit are four calls: `searchTasks`, `describeTask`, `runTask`, `endTask`. A preview can end early if the
  caller opens many conversations while it waits: the key's oldest conversations, which are the run's, are the first
  the cache forgets, and the run is then `taskEnded`. A preview is not a guarantee that nothing was committed: a
  field's server handler, which a `set` runs, can persist, as it can when a person types.
- **The run's confirmation** (`confirm="human"`) — the run stops before its first committing statement (or at the
  first hold met before it; a view confirmation text is asked only by a committing statement, so never before it) and
  asks the person once: the pending changes so far, the view
  confirmation texts the run will meet, and each `human`-policy action it may reach (from the validator's scan, so one
  reached only through a handler too), with its count where the inputs fix it (an `action` inside `forEach` over an
  input), else "as many times as the run reaches it"; the confirmation's `operations` hold the fixed counts. The
  confirmation is bound to a digest of the run's open conversations: an edit to one of them before the person answers
  expires it and ends the run. Once confirmed, the run passes `confirmed` only for a confirmation text the person was
  shown and confirms a `human` hold in-process only when its operations are within what was shown; any other hold is
  asked again, and each delete is asked of the person as it is met, titled with its record. A client without
  elicitation is refused `humanConfirmationRequired` with the run named, and nothing is committed; the run waits until
  it expires or `endTask {run, commit: false}` ends it. Over MCP a person's decline is not passed on, as for a
  conversation's hold: the agent hears `humanDeclined` naming the run, which waits on likewise.
- **`observe` with `changes`** (`ConversationEngine.observeChanges`) — every changed bean of the conversation's graph:
  `{module, document, bizId, created, values: [{binding, from, to}], added: [{binding, bizId}], removed: [{binding,
  bizId}]}`, values as the wire writes them, rows diffed against the collection's stored snapshot, filtered by the view
  guard; a change no frame shows, or of a `secret` attribute, is counted under `hiddenChanges`, never listed.
- **The person's question form** (`McpServlet`) — a question, a run's or a bizlet's, is asked as one required string
  whose choices are `oneOf` of `{const, title}` (the code and its label), the titled single-select form of the
  2025-11-25 elicitation schema; form elicitation is offered only on revision 2026-07-28.
- **`TaskInterpreter`, `TaskCaller`, `JavaTasks`** — the interpreter walks the statements, keeping a stack of the
  conversations it opened and each task level's variables and base (the conversations open when it started); a called
  task starts with no record of its own: a level's current record is never one of its base, so neither its steps nor
  its `onFailure` see its caller's records; when it returns or fails every conversation it left open is cancelled
  (`TaskCaller.cancelOpenedSince`), so the caller's record is current again, as the validator models it; a variable a statement assigns is assigned in the innermost
  scope that defines its name (`onFailure`'s or a `forEach` item's, else the task level's); `if`, `set` and `forEach`
  run against its `StatementHost` through `runIf`, `set` and `runForEach`, as behaviour's do (a grid `forEach`
  snapshots the rows' bizIds, paging to the grid's `total`, or to a page that is not full or is empty, and defines `var` as each,
  without zooming: the body zooms itself); `TaskCaller` makes each engine
  call in-process (JSON round trip, the caller's persistence restored afterwards) and enforces the budget
  (`skyve.json` `agent.task`: `maxSteps` 500 engine calls, `maxIterations` 200, `maxSeconds` 45 checked before every
  statement, `maxDepth` 5 of `call`, at least `TaskValidator.MAX_CALL_DEPTH`, `maxOpenConversations` 10, at most
  `AgentConversations.MAX_PER_PRINCIPAL` (and no open, list grid add or zoom in once the principal keeps that many, so
  a run never evicts the agent's own conversations), `stepsPerMinute` 3,000 per user, and `maxStatements` 10,000
  statements). A limit once reached is sticky: every later call is refused with it, and a Java task that caught it
  still ends `taskLimit`, whatever it throws after. A Java task (`TaskImplementation`) gets a
  `TaskContext` whose `call` is one engine call as the caller; it may not call `runTask`, `endTask`, `answer`, the
  catalogue tools or a surfaced task's tool.

##### Stored tasks

A stored task is a task's XML kept as a row of `admin.Task`, so that a user can keep a task without a deployment, or
an agent administrator can change a task file for one customer.

- **The documents** — `admin.StoredDefinition` is an abstract, mapped base (no table of its own) of what any stored
  definition has: `namespace` (`saved` or `system`), `module`, `name`, `xml` (at most 65,536 characters, no
  `<!DOCTYPE`), `version` (one more for each saved change of the XML, worked out from the stored version so a refused
  save adds nothing), `description` (from the XML), `enabled`, `sharing` and `sharedWith`, the validation state (`state`,
  `errors`, `validatedTime`, `errorsDigest`, written by SQL) and an override's `overridesDigest` and
  `fileChangedTime`; the owner is `bizUserId`. `admin.Task` (`ADM_Task`) extends it with the derived `effect`, unique
  for a user on namespace, module and name. The shared code is a plain helper over the generated base class
  (`StoredDefinitions`), as Skyve finds Bizlets, actions and views by a document's own name. The store
  (`StoredDefinitionStore`, skyve-ext) reads by document name, so another kind of stored definition reuses it.
- **Namespaces** — a `saved` row is its owner's (`AgentUser` keeps its own, user scope). A `system` row overrides the
  task file of its module and name for its customer only, one per customer: only the `Override` action of
  `admin.AgentAdministrator` (customer scope) writes one, from the file's text, with the SHA-256 of that text in
  `overridesDigest`; overriding a user's saved task copies its module, name and XML into a new row the administrator
  owns, and the saved task stays its owner's. Only an agent administrator deletes a `system` row (`preDelete`). A
  save that only disables a row withdraws it without validation, so an invalid row or an override can be withdrawn;
  an agent never withdraws an override that way (withdrawing it can widen what the customer runs): a person does,
  or the agent deletes it, which is held.
  A saved task never masks a task file: its key is its own. An override, valid or not, replaces
  the file for its key; an invalid one refuses the task (`taskInvalid`) and the file never runs in its place.
- **Sharing (P16)** — a plain save never changes `namespace`, `sharing` or `sharedWith`; the `Share` action does. An
  agent's plain save of a row shared beyond its owner that changes its module, name or XML, or enables it again, is
  refused naming `Share`, which saves the row as it stands once a person confirms it (the engine holds actions, not
  plain saves); disabling it, which narrows what its sharees run, goes through, as does a person's own save. It
  sets one target: a user of the owner's data group or a group the owner belongs to, or, for an agent administrator,
  a role or the whole customer. "Shared With" offers at most 100 targets (`StoredDefinitions.MAX_SHARE_TARGETS`: users
  and groups by name, roles in the modules' order), and the row's own target in place of the last when it is past
  them, so the view names it and keeps it. `Share` tests the target chosen against the rule itself, not against the
  list: a target the rule allows is accepted, one outside it refused. The engine accepts an agent's `set` of a combo
  only for a value the combo offers. So a new target past the first 100 cannot yet be chosen through the view, by a
  person or by an agent; a row already shared with one keeps it. This is a known limit, open for a choice of how to
  reach such a target (a search beside "Shared With", say). The catalogue (what agents list,
  describe and run) shows a row to its owner, to the user, group members or role holders it is shared with, and to
  everyone of the customer for `customer`: an agent administrator's agent included, as for anyone else; a row whose
  module is gone, only to its owner and agent administrators. The catalogue reads by the sharing predicate, not the
  `admin.Task` privilege, so the share is the grant. An agent administrator sees every row of the customer in the
  Tasks list (the document's customer scope), the export and the startup check. Every read is in customer scope,
  never the document's scope alone. A shared task runs as the user who runs it, with their permissions; the
  owner's roles do not count. `Share` and `Override` have the agent policy `human`, so an agent's call is held for a
  person, after the agent confirms the action's `confirm` text. The person's question for `Share` names whom it shares
  with (its `agentConfirm`, through `Task.shareTarget`, a read-only, never-stored attribute that `TaskExtension`
  computes from the sharing and the target's name as "Shared With" shows it); for `Override`, that every user of the
  customer will run it in place of the task file.
- **Validation, at four points** — (1) the save (`TaskBizlet.preSave`, one parse): the XML is validated with
  `TaskValidator` and the rules of its namespace's store (`saved` or `system`, P18: no Java implementation, no
  literal bizId, no `confirmed="true"`, no `surface`, no `call` of a saved task, and every expression through the
  expression gate, never full EL), its name must be the XML's and one segment, and the policies of Java actions are
  read as a run reads them (`StoredTasks.javaActionProblems`: an effect past the declared one, or deletes and more
  without `confirm="human"`); (2) the build: the `Export` action exports the stored tasks as task
  files (`<customer>/system/modules/<module>/tasks/<Name>.xml`, `<customer>/saved/<owner>/modules/...`) and the
  Maven goal `validateStoredDefinitions` validates such an export, or a backup zip's tables, against the project's
  metadata (`StoredDefinitionFiles`, finding the tables of the base's derived documents from metadata); (3) startup:
  `StoredDefinitionCheckJob`, scheduled once beside the cockpit job on an instance that schedules jobs, for the
  customers with agent roles, validates every row (Java actions' policies read, as at the save) and writes its state
  by a conditional SQL update (only when the
  errors' digest changed), marks an override whose file changed, and tells the owners, the agent administrators
  (cockpit notifications) and the security log (emailed) only of the rows it changed, so a restart or a second node
  tells no one twice; an owner who cannot use the cockpit (`User.canUseCockpit()`) is emailed at their contact's
  address through Skyve's mail service, naming the tasks and "Agent Tasks", never the XML or the problems, and one who
  is not emailed (no address, no mail service (`MailServiceStaticSingleton.isMailUnconfigured()`: the no-op service,
  or SMTP with no server or `localhost`, the marker `SecurityUtil` also skips), or a send that was not handed off) is
  named in the security log entry as not told, with the reason (at most 20 and a count); a send that fails later, on
  the mail thread, is logged by the mail service, and the owner counts as told; a failure while telling one owner is
  logged at ERROR and the others are still told; (4) every run and `describeTask`: `AgentTasks.check` re-validates the
  row against the current metadata, so the startup mark is for people, and a row a later deployment fixes runs again.
  A row whose XML cannot be read, whose module is gone, that a write past Skyve left without a required column, or
  that is one of two enabled overrides of a task, is listed as an `UnreadableTask` stand-in naming its problem,
  refused `taskInvalid`, never skipped; one whose first document is gone stays listed and the validator reports it.
  The startup check marks such a row invalid with its problem and goes on to the next. An export holds one customer's
  rows; a backup holds every customer's, and the goal validates each row against its own customer.
- **Reading at scale** — a listing reads no XML for rows its query leaves out: the database half filters on
  namespace, enabled, module, effect, name or description text (its wildcards escaped) and the sharing predicate in
  its query, then reads the XML of a page of 50 rows at a time until the search's limit (`describeSystem`'s few tasks
  stop early). `searchTasks` counts the saved rows from that query and parses only the page's rows; a row on the page
  that its roles hide is counted but not shown, so a page can be short while there are more. Parsed tasks, and
  the stand-ins of XML that cannot be read (logged once per content), are kept in a least-recently-used map of 1,000
  by row bizId, module, name and the SHA-256 of the XML, so a change of the row is seen at the next read however it
  was written: a save, or a write past Skyve that leaves `bizVersion` alone.
- **A customer whose admin module does not list `Task`** (its own copy of `admin.xml`) has no stored tasks: the
  catalogue lists its task files only, and the startup check logs it at WARN.

##### Session log and drafts

An agent that did something by hand asks `draftTask` for a task that does it again (P19). It drafts from the session
log, and the agent and the person refine the draft and save it as a stored task.

- **The session log** — `AgentSessionLog` (skyve-web, package-private) keeps every call through the gate, after it
  answers (`DefaultAgentService.gate`; keeping one never throws, and a call it fails to keep is a step that says so), in
  node memory per principal key: at most 500 calls and 4 Mi characters of text in them a key (the oldest dropped first),
  forgotten as a whole once the key has been idle as long as an agent conversation may be (the conversation cache's time
  to idle, read each time), never persisted, never logged with a value, and read only by the key that made it. A call is
  kept as a `DraftCall`: its sequence, conversation (the key, never the bizId part of its web id) and the one it was
  opened from, the module and document it acted on, its tool and arguments, its refusal, the person's confirmation or
  answer it carried, and what its answer showed, diffed against the last observation kept for the conversation (every
  field of a frame it entered, else the fields that changed), the text a lookup showed and the rows it offered or made.
  A file's bytes are never kept: an `attach`'s base64 (a `base64` beside a `fileName`) becomes its size and SHA-256,
  worked out before the log's lock is taken; one that does not decode makes the call a step that says so. A refused call
  keeps only the arguments that are never data (an allow-list: what it acted on and how, such as `c`, `binding`, `name`,
  `task`), and a refused surfaced task's call none, so a value a tool refused (a `secret` field's) is never kept; the
  tools never show one. One call keeps at most 64 Ki characters of text (its rows dropped first, else it is kept as a
  step that says it was too large, with its conversation beside it, so that only its conversation's span takes it), and
  arguments nested at most 32 deep (else the same); the last observation of a conversation is kept for the diffs only
  within the same 64 Ki characters. A task run's own calls (`principal.taskRun()` set) take no place in the log, as its
  `runTask` stands for them, but their observations still feed the diffs; the calls of `draftTask`'s own preview replay
  (a run id starting `draft:`) leave nothing at all. A span that lost calls to the key's bounds (a call of its
  conversations, or one naming none just before its first; never a `draftTask` call) is drafted with an `<unresolved>`
  step in their place that says so. Revoking a token does not clear its log: the token cannot read it, and it expires
  when idle. The log is node-local, as the conversations are.
- **The builder** — `TaskDraftBuilder` (`org.skyve.impl.web.service.agent.draft`) turns steps into a task draft: the
  session log's answered calls for `draftTask`, or the unanswered calls the SAIL converter derives from a script. It
  drops refused calls, reads, overwritten sets and sets of what a field already showed (a task run is its `runTask`, or
  its surfaced `<module>_<Task>` tool's call, as a `<call>`); maps each call to statements, and makes any other call it
  has no statement for `<unresolved>`; and never writes a value: each value typed is an input bound to the attribute it
  set, a record is found through `find` by the text that chose it, a record opened from a query's rows is a list `find`
  with `<where>` terms, a value the application showed and the agent copied is a `get`, and the saver's own identity is
  `{USERID}`, `{CONTACTID}`, `{DATAGROUPID}` or `{USERNAME}`. Consecutive rows of one grid that take the same steps fold
  into a `forEach` over a collection input bound to the grid's collection. The effect is the validator's scan; the task
  is confirmed `human` when a person confirmed a call or the agent confirmed a confirmation text (a saved task may not),
  when it can delete or reach outside, or meets a confirmation text; `preview` when its first commit is a save and only
  saves follow; else `none`, which is a decision. Whatever the builder cannot know is a decision (`{code, message,
  calls}`): the name, the inputs (never a `personal` one as a constant; an input is `personal` when metadata says so of
  the attribute it sets, the attribute a list column's binding reaches, the record's business key a lookup's text finds,
  or the attribute a called task's input is bound to; a list column that does not resolve, or a called task whose inputs
  cannot be read, is a decision), a lookup's text, the columns that find a row, the outputs (the values the application
  worked out, offered as `<get>` and `<output>` to add), the confirmation, the validator's problems as a saved task.
  What it cannot carry is an `<unresolved step reason>` at its place, which every store's validator refuses.
- **`draftTask`** — drafts the conversation `c` names (or the root of the latest one) and the conversations opened from
  it, with the conversation-less calls just before and among them (never a `draftTask` call itself) and the steps the
  log kept as unresolved in them (by the conversation kept beside each), and answers `{xml, decisions, unresolved}`. An
  empty or forgotten log is refused `notFound`, never answered an empty task, and so is a span whose calls the log
  dropped past its bounds (the message names the bounds, not idle expiry). A draft confirmed `preview`, with nothing
  unresolved, that validates as a saved task, takes no file and makes no view handler run a server action (as a `set`,
  `select` or `zoomOut` can: a replay would run it again, and it may save; an `action` or a `call` commits, so a draft
  holding one is not confirmed `preview`), is replayed in preview with the session's own input values as the agent's own
  run, which commits nothing; what it would save is compared with what the session last showed of records of the same
  document, and the `replay` decision names each binding that differs (never a value), or says why it was not replayed.
- **Saving a draft** — there is no save path of its own: the agent saves the refined XML as an `admin.Task` through the
  conversation tools (open `admin.Task` new, set `module`, `name` and `xml`, save), under the rules of stored tasks
  above. The row is its user's own and private: a plain save may not share it or make it a `system` row, `Share` is held
  for a person, and an agent may not change what a shared row defines. The person reviews the draft through the agent,
  which the instructions tell to show them the decisions before it saves.

##### SAIL conversion

A SAIL script converts to task drafts without running it (skyve-sail, `org.skyve.sail.engine.SailTaskConverter`; how
to use it, the table of steps and what cannot cross are in [sail.md](sail.md#converting-a-script-to-a-task)).

- **One mapper, the executor's contexts** — `SailStepMapper` is a SAIL executor (`ContextualExecutor`) beside the
  engine executor, `SailEngineExecutor`: it walks the same parts (before steps, each interaction with its before, own
  and after steps, after steps), names each step's place as the executor does, and keeps the same stack of contexts
  (list views, edit views, zoomed frames, the conversation of each). Where the executor reads an observation, the
  mapper reads the metadata: a field's widget (option, lookup, membership or plain value), a grid's inline flag and
  columns, a constant domain's options, a document's queries. Values are typed through `DisplayText`, as the executor
  types them, so a step's calls are the executor's calls. It is package-private; the entry point is
  `SailTaskConverter.convert(customer, automation)` on a thread whose user is of that customer. From a command line
  or Maven, `org.skyve.sail.engine.ConvertSail` (a `main`, and the `convertSail` goal) boots the repository with CDI
  and an in-memory H2, converts suites, scripts or folders to drafts and a report, and closes what it built.
- **Three outcomes per step** — each step converts to `DraftCall`s (not answered), carries nothing with a reason (a
  sign-in, a check, a view change; a list's filter and sort are folded into its next finder), or cannot cross and
  becomes one `DraftUnresolved` naming the step and why. A step the metadata says would fail as the script stands
  cannot cross with that reason. When a step cannot cross, the calls it had made are taken back, and every later
  reference to what they would have answered cannot cross too.
- **Answers, not constants** — a value only a run knows (the record a `find` or a list's `query` answers, the row an
  `add` made, a value a `get` read) is `DraftCall.answerOf(n)` of the part's call `n`, with the text that chose it in
  the call's `shown` (under the binding; a list's row under `bizId`). A literal bizId, `{run}` and a `{var:x}` the
  script is given are kept as written in the calls and reported as inputs; a `testValue` after a save is reported as
  an output candidate. In a record the task's own call made, the
  grid rows are the rows its `add`s made, so finding one needs no call.
- **The report** — `SailConversion` per part: its draft steps, numbered from 1, a `SailStepReport` line per step
  in script order (result, reason, sequences, notes), with `text()` for people, and its task draft.
- **The draft** — `SailTaskConverter` hands each part's steps to `TaskDraftBuilder.build` (no saver, the task named
  from the part); a part whose calls name no module has none. The builder makes a literal bizId an input
  (`openedRecord`), each typed value a candidate input, and each step that cannot cross an `<unresolved>` step; it
  finds a list row chosen by its text by the document's business key when that key is a text (a `keyFinder`
  decision), leaves it unresolved with the reason when it is not, leaves unresolved a zoomed row removed from inside
  its zoom, and
  opens a record by a captured bizId by the variable of the capture's `get`.
- **The oracle** — `SailConversionOracleH2Test` converts every member of the kitchen-sink and converters suites, runs
  each through the engine executor on H2 behind an endpoint that records its calls, and holds the converter's calls
  equal to the executor's for every step that passed, each `answerOf(n)` to a value the executor's call answered (of
  rows, the bizId of the first row with the text the converter shows, as the executor picks it), and
  each step that carries nothing to reads only; the differences it allows, the refusals of steps the executor passed
  and the builder's gaps are named in tables, each with its reason, each suite's counts are held to floors, and each
  builder gap (named by its reason and the shape of its call) to a ceiling of both suites' steps. Every
  draft is a task document the validator refuses while it holds an `<unresolved>` step, a fully converted part's
  draft validates, and no draft holds a bizId the run saw.
- **`<unresolved>` never runs** — `TaskWalker` refuses a draft's `<unresolved>` step in every store and on
  `generateDomain`'s validation, so a draft holding one is never saved as a task, and the interpreter's branch for it
  is unreachable (`AgentTasks.check` validates before every run, and a called task is checked as its caller is).

#### Expressions

Expressions that people and agents type (an agent task's, and the `{el:...}` and `{rtel:...}` parts of text users
save) pass the expression gate (`org.skyve.impl.bind.gate.ExpressionGate`, skyve-core) before EL runs them: a parser
and typer for a strict subset of EL, typed from the metadata, that refuses what would run code or give a wrong answer
(an operator on a Skyve decimal, a decimal literal, a division of whole numbers) with a message that gives the
replacement. Metadata keeps full EL and gets the gate's wrong-answer warnings in `generateDomain`. Agents learn the
subset from `describeSystem`'s `expressions` and the MCP resource `skyve://expressions` (`ExpressionGuide`, generated
from the gate), and `ExpressionScanJob` lists the stored rows the gate refuses. See
[The Expression Gate](expression-gate.md).

---

## 27. Scaffolding & Tooling

### Maven Plugin Goals

| Mojo | Purpose |
|------|---------|
| `DomainGenerator` | Validates all metadata, generates domain classes, enums, and HBM mappings |
| `ValidateStoredDefinitionsMojo` | `validateStoredDefinitions`: validates an export of stored agent tasks, or a backup's, against the project's metadata |
| `ConvertSailMojo` | `convertSail`: converts SAIL suites, scripts or folders to task drafts and a report, without running them |
| `CompileJasperReportMojo` | Compiles `.jrxml` templates to `.jasper` |
| `SystemDocumentationMojo` | Generates system documentation with PlantUML directives |
| Scaffold mojos | Project generation and module scaffolding |

### SAIL (Skyve Application Integration Language)

- An XML language for what a user does: scripts are written, recorded in the browser, or generated from menu and view metadata.
- Interpreted executors run scripts, scenarios and suites in a real browser against a server, in PrimeFaces and SmartClient; `SailLoad` runs them as many virtual users.
- The Control Panel generates a JUnit 5 WebDriver test (`Sail.java`) from a script.
- Validates that rendered UI matches metadata expectations. See [sail.md](sail.md).

### Unit Test Generation

- **CRUD domain testing** — generated tests for create, read, update, delete on every persistent document.
- **Action tests** — generated test stubs for each declared action.
- **Test data generation** — `DataBuilder` utility producing valid random bean instances respecting type constraints.
- **Data store seeding** — test infrastructure for populating the database with representative data.

### Project Generation

Skyve generates complete project scaffolding including:
- Maven POM structure
- Metadata directory layout (customer, module, document, view)
- Spring/CDI configuration
- Deployment descriptors
- Initial domain generation output

### Runtime Engineering

- **Proxy framework** — dynamic proxy generation for framework services.
- **Runtime compiling** — in-memory class loading for hot-deployed metadata changes.
- **`CachedRepository`** — extends repository contract with explicit metadata cache eviction for hot-reload and admin overrides.

---

## 28. Key Abstractions Reference

| Class/Interface | Module | Package | Description |
|----------------|--------|---------|-------------|
| `Bean` | core | `org.skyve.domain` | Base domain contract with ownership fields (`bizCustomer`, `bizUserId`, `bizDataGroupId`) |
| `PersistentBean` | core | `org.skyve.domain` | Extends Bean with persistence identity (`bizId`, `bizVersion`, `bizLock`) |
| `Customer` | core | `org.skyve.metadata.customer` | Tenant root: modules, roles, interceptors, converters, branding |
| `Module` | core | `org.skyve.metadata.module` | Groups documents, queries, roles, menu |
| `Document` | core | `org.skyve.metadata.model.document` | Business entity definition: attributes, relations, views, actions |
| `View` | core | `org.skyve.metadata.view` | UI screen declaration (edit/create/list) |
| `Persistence` | core | `org.skyve.persistence` | Transaction lifecycle, CRUD, query factory |
| `AbstractHibernatePersistence` | ext | `org.skyve.impl.persistence.hibernate` | Core Hibernate-backed persistence implementation |
| `ProvidedRepository` | core | `org.skyve.impl.metadata.repository` | Primary metadata resolution API with customer-override awareness |
| `DomainGenerator` | core | `org.skyve.impl.generate` | Validates metadata and generates domain source code |
| `Binder` / `BindUtil` | core | `org.skyve.util` / `org.skyve.impl.bind` | Dotted-path binding resolution for static and dynamic beans |
| `ExpressionEvaluator` | core | `org.skyve.impl.bind` | Pluggable expression evaluation (binding, EL, i18n, role, stash) |
| `ContentManager` | content | `org.skyve.content` | Content store SPI: put, get, remove, search |
| `JobScheduler` | core | `org.skyve.job` | Job scheduling facade (cron, one-shot, ad-hoc) |
| `Job` | core | `org.skyve.job` | Abstract background process extension point |
| `Bizlet<T>` | core | `org.skyve.metadata.model.document` | Document lifecycle extension (newInstance → postRender) |
| `Interceptor` | core | `org.skyve.metadata.controller` | Customer-registered before/after lifecycle hook |
| `Converter<T>` | core | `org.skyve.domain.types` | Bidirectional type↔display conversion |
| `Router` | core | `org.skyve.impl.metadata.repository.router` | UX/UI route selector from `router.xml` |
| `FacesView` | web | `org.skyve.impl.web.faces.views` | `@ViewScoped` JSF managed bean for Skyve interactions |
| `DocumentQuery` | core | `org.skyve.persistence` | Fluent metadata-driven JPQL query builder |
| `SQL` / `BizQL` | core | `org.skyve.persistence` | Native SQL and Skyve object query wrappers |
| `MapModel<T>` | core | `org.skyve.metadata.view.model.map` | Spatial map feature provider for viewport queries |
| `Caching` | core | `org.skyve.cache` | Cache management API (EHCache, JCache) |
| `WebContext` | core | `org.skyve.web` | Per-conversation server state for a browser tab |
| `UserAccess` | core | `org.skyve.metadata.user` | Immutable access-request key for router/view security |
| `AddInManager` | core | `org.skyve.addin` | PF4J plugin discovery and lookup API |
| `EXT` | ext | `org.skyve` | Extended runtime facade (request, JDBC, content, integration APIs) |
| `PushMessage` | web | `org.skyve.push` | Server-to-client command envelope (growl, rerender, execute) |
