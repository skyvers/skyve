# Plan refinement: the assistant's models, choice, budgets and spend

Status: written 10 December 2026. Mike accepted P1 to P9 as recommended and answered Q1 to Q3 on 16 December 2026; see
[Mike's answers](#mikes-answers-16-december-2026). They get decision numbers when the phase 6 plan (the cockpit's
assistant, C4) records them. Nothing here is built.

## Summary

The cockpit's assistant (cockpit plan, phase C4) sends a conversation and the tool definitions to a model, runs each
tool call in-process as the user, and streams the reply (agent plan, decision 45). Decision 45 fixes only the shape: a
provider interface, selected and configured in the JSON configuration. That reads as one model for each installation.
This refinement covers what one model leaves open:

1. Several models configured on one server, from different vendors or hosts.
2. Which of them a customer offers and a user picks.
3. Quotas and cutoffs, so that a user, a customer or a runaway loop cannot run up an unbounded bill.
4. Spend tracking, so that the bill can be explained by customer, user, model and month.

It applies to the assistant only. An outside agent over MCP brings its own model, and whoever runs it pays for it.
Skyve already rate-limits and audits that agent's calls (decisions 74 and 75), and nothing here changes that.

## What is fixed already

- Skyve hosts the loop. A model qualifies if its API has tool calls and streaming, wherever it is hosted: the vendor's
  own API, Azure, AWS Bedrock and the like. A hosted agent service that runs the tools itself does not fit (decision
  45).
- There is a rule for each customer about what leaves the server, with redaction by `sensitivity` (decision 45).
- `secret` attributes are never sent to an agent (decision 73).
- Each user may make 120 agent calls a minute, shared by all of their tokens (decision 75).
- The user's cockpit preferences are an embedded `cockpit` association on `admin.User`, updated through `/cockpit`
  without a full user save. Nothing written on a schedule goes on the user row (cockpit plan, Data model).
- The JSON configuration already names a pluggable class with its own properties: `backup.externalBackupClass` and
  `backup.externalBackupProperties`. Values can come from the environment as `${NAME:default}`.
- `admin.Configuration` holds each customer's runtime settings, which the customer's administrators edit.
- `admin.UserMonthlyHits` is an existing monthly counter for each user.

## Proposals

**P1. Where models are configured.**

- (a) **A list of named models in skyve.json**, under `assistant.models`. Each entry has:
  - a `name`: a stable key that usage rows and preferences refer to
  - a `label` shown to users
  - the provider class and its properties, as the backup section does
  - the vendor's model id
  - the endpoint
  - the credential, given as `${ENV_NAME}` and never stored in the database
  - its prices (P6)
  - the highest sensitivity it may receive (P4)
  - `maxOutputTokens` for each call

  With no `assistant` section there is no assistant, as with the other transports, which are off by default.
- (b) Models in a database document that a system administrator edits at runtime. Adding a model needs no restart,
  but the keys end up in the database and its backups, and someone has to decide which customer's administrator owns a
  server-wide list.
- (c) One model for each installation, as decision 45 now reads.
- *Recommended: (a).* Operations staff hold the keys and the contracts, and the JSON is where they already configure
  the server. Q2 can change this.

**P2. Which provider adapters ship.** Decision 45 keeps providers out of the engine and the agent service. Adapters
follow the shape of the API, not the vendor:

| API shape | Covers |
|---|---|
| OpenAI-compatible chat completions | OpenAI, Azure OpenAI, and many other hosts and local servers |
| Anthropic Messages | Anthropic's API, and Claude on the cloud hosts that serve this shape |
| Bedrock Converse | Every model on AWS Bedrock. Requests must be signed with AWS SigV4 |
| Gemini | Google AI and Vertex AI |

- (a) **Skyve ships the interface and one adapter first, in a module of its own that an application adds only when it
  wants the assistant.** The others follow when a site asks for them. Which one comes first is Q1.
- (b) Three shapes at once. More to test and maintain before anyone has used one.
- (c) The interface only, so that each application writes its own adapter.
- *Recommended: (a).* The interface has to report token usage for each call (P8). That keeps it honest from the first
  adapter on.

**P3. Which models a customer offers.**

- (a) **Each customer enables a subset of the server's models in `admin.Configuration` and names a default.** A
  customer with none enabled has no assistant.
- (b) A list in the customer's XML metadata, fixed when the application is deployed.
- (c) Every model the server configures is offered to every customer.
- *Recommended: (a).* A host can offer several models without every customer seeing all of them. The operator's
  ceiling on spend (P6) protects whoever pays.

**P4. What leaves the server, model by model.** Whether record data may go to a model depends on where that model runs.
A model in the customer's own Azure region, under a data agreement, is not the same as a public API.

- (a) **Each model entry declares the highest `sensitivity` it may receive.** The customer's rule (decision 45) can
  only tighten that, so the stricter of the two applies.
- (b) A separate rule for each pair of customer and model, all set in `admin.Configuration`.
- (c) One rule for each customer, whatever the model.
- *Recommended: (a).* The operator knows each model's contract, and a customer administrator cannot loosen it.

**P5. User selection.**

- (a) **The user picks a model in the panel from the ones their customer offers.** A model can optionally be limited
  to roles in `admin.Configuration`, for example to keep an expensive model for a few users. The choice is remembered
  in the embedded `cockpit` preference. **The model is fixed for each assistant thread.** A new thread uses the
  user's preference, and the customer's default if there is none. To change model, the user starts a new thread.
- (b) As (a), but the model can be switched partway through a thread when the new one may receive at least the same
  sensitivity.
- (c) No choice for the user: everyone gets the customer's default.
- *Recommended: (a).* Switching partway through a thread sends the whole transcript, record data included, to another
  vendor. That vendor may have a lower ceiling, and the prompt cache would be lost. A thread that names its model also
  makes its spend simple to explain.

**P6. Budgets: the unit, and who sets them.**

- (a) **Budgets are in money, for each calendar month, at two levels:**
  - **For each customer, set by the operator in skyve.json**, because the operator pays the provider's bill.
  - **For each user, set by the customer's administrators**: a default in `admin.Configuration` and an optional
    override for a user. A user's budget can never exceed the customer's.

  Cost is the tokens multiplied by the model's prices from P1, given per million input, output and cached tokens. A
  server uses one currency, and months follow the server's time zone. No budget means no limit at that level.
- (b) Budgets in tokens for each model. No prices are needed, but tokens can't be compared across models, and a user
  with a token budget could spend it on the most expensive model.
- (c) Only the operator's budget for each customer.
- *Recommended: (a).* A daily limit for each user can be added later as one more setting if a site asks.

**P7. Cutoffs.** A turn is one user message and its answer, and can take several model calls.

- (a) **Budgets are checked before each model call in the loop.** Over budget, the loop stops, and the reply says
  what was done, which budget was reached, and when it resets. A call already in progress finishes, so the overshoot
  is at most one call's `maxOutputTokens`. Each turn also has fixed limits that don't depend on money: at most 25 model
  calls and at most 5 minutes. Stopping partway loses nothing, because the assistant fills a view and only the user
  saves it (direction 27).
- (b) Budgets checked only when a turn starts. Simpler, but a turn can overshoot by a whole turn.
- (c) The stream is cut partway through a call. The tokens already generated are still billed.
- *Recommended: (a).* In addition:
  - At 80% of a budget, a cockpit notification goes to the user (for their own budget) or to the customer's
    administrators (for the customer's budget).
  - A model that has reached its budget is not swapped for a cheaper one without the user knowing, because that
    would change both the vendor and the sensitivity rule.
  - The assistant's tool calls count against the same per-user rate limit as MCP calls (decision 75), so the
    assistant can't be used to get around it.

**P8. Recording spend.**

- (a) **One row for each turn** in a new `admin.AssistantUsage`. A row holds:
  - the customer, user, model name and thread
  - the start time and the number of model calls
  - the input, output and cached tokens
  - the cost and currency at the prices then in force
  - the outcome: completed, cut off, failed or cancelled

  Rows are archived, as messages are, after a number of months the configuration sets. Budget checks read a running
  total for each user, model and month, kept in a small table that is updated in the same transaction, as
  `UserMonthlyHits` is. Totals are not kept on the user row. In a cluster the totals live in the database, so every
  node reads the same figure, with one indexed read before each call.
- (b) One row for each model call. More detail, and many more rows.
- (c) Monthly totals only. Cheap, but they can't explain a bill.
- *Recommended: (a).* The adapter reports usage for each call, which streaming APIs send at the end of the stream.
  A provider that can't report usage doesn't qualify. Skyve's cost is an estimate and is labelled as one. The vendor's
  invoice is the authority.

**P9. Who sees spend.**

- (a) **The user sees their own month in the panel. The customer's administrators get views of usage by user, model
  and month, under a new admin role.** Skyve has no view across customers, so the operator gets a monthly report for
  each customer (Q3).
- (b) Only the customer's administrators see spend.
- *Recommended: (a).* Showing users what they spend is the cheapest way to keep them inside their budget.

## Questions only Mike can answer

- **Q1. Which adapter comes first?** The OpenAI-compatible shape covers the most hosts, Azure among them. The
  Anthropic shape suits Claude. Bedrock Converse covers all of AWS but needs request signing, either through the AWS
  SDK as a dependency of that module or through hand-written signing.
- **Q2. Who holds the model keys and pays for them in your deployments?** If the operator always pays, P1 and P6 stand
  as written. If some customers bring their own key and contract, a customer also needs its own model entries in
  `admin.Configuration`, with the key in a `secret` attribute, and its spend is reported but not capped by the
  operator.
- **Q3. What form should the operator's report across customers take?** A monthly CSV for each customer in the content
  directory, a log line for each turn that an external tool collects, or both?

## Mike's answers (16 December 2026)

- **P1 to P9: accepted as recommended**, with P1 and P6 widened by Q2 below.
- **Q1: the OpenAI-compatible chat completions adapter comes first.**
- **Q2: some customers bring their own key and contract.** So a customer can also have model entries of its own in
  `admin.Configuration`, beside the server's models from skyve.json. Such an entry holds its key in a `secret`
  attribute, has the same fields as a server entry (P1), and is offered only to that customer. The operator's budget
  for the customer (P6) does not cap spend on the customer's own models; that spend is recorded (P8) and reported
  (Q3) like any other, and the customer's own user budgets (P6) still apply to it. The operator's sensitivity ceiling
  (P4) is for the server's models; on its own models the customer's rule is the only one. Keys in `skyve.json` still
  come only from the environment.
- **Q3: both.** A monthly CSV for each customer in the content directory, and a structured log line for each turn
  that an external tool can collect.

## Affected modules

| Module | Change |
|---|---|
| skyve-ext | The provider interface, with token usage returned for each call; the `assistant` configuration and its prices |
| new assistant module | The first adapter (Q1) |
| skyve-war admin | The customer's model list, default, role limits, sensitivity rule and user budgets in `Configuration`; the per-user override; `AssistantUsage` and its monthly totals; views and role for spend |
| skyve-web | The budget and turn-limit checks in the assistant's loop; the model in the panel and in `/cockpit` |
| cockpit | The model picker, the model on the thread, the month's spend, and the 80% notifications |

## Changes to the agent and cockpit plans once accepted

- Decision 45's "a provider interface ... configured in the JSON" becomes "a list of named models" (P1), with the
  sensitivity rule taken per model (P4).
- The C4 outline in the cockpit plan gains the model picker, the model on the thread, budgets and spend.
