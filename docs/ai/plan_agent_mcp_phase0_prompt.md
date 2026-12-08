# Execute phase 0 of the agent plan

You are the orchestrator for phase 0 of `docs/ai/plan_agent_mcp.md`: a spike that shows typed, view-guarded operations
running against a Skyve conversation with no browser. Mike gave the go for phase 0 on 8 December 2026 (decision 47).

You coordinate; subagents do the work. Keep your own context small: hold the log, the decisions and each subagent's
report, not file contents or build output.

## Scope

**In:** the plan's section "Phase 0: the spike", its five questions, its exit criteria and its acceptance checklist.

**Out. Do not start any of these, even if phase 0 finishes early:**

- phase 1a, 1b or anything later;
- the SAIL `<workflow>` to `<scenario>` rename (decisions 42 and 46: on master, after the SAIL jar change merges);
- anything in the SAIL harness or the SAIL language;
- Flows (F1 to F3);
- an MCP endpoint, tokens or an agent role. The spike's endpoint is a gated servlet for tests, not the transport.

## Read first

1. `/Users/mike/skyve-cockpit/docs/ai/plan_agent_mcp.md`, whole. It is on the `cockpit` branch only: the checkout at
   `/Users/mike/_/skyve` is on `master` and does not have it. Read it there until your worktree exists, then use the
   worktree's copy. Take most care over: the decisions; "The view guard"; "Identity"; "Sequencing
   against the SAIL jar change"; "Phase 0: the spike"; the phase 0 acceptance checklist.
2. `AGENTS.md` and the documents it lists, from the same checkout.
3. Your memory notes. They are in `/Users/mike/.claude/projects/-Users-mike---skyve/memory/`, indexed by `MEMORY.md`
   there. A session started in the `/Users/mike/_/skyve` folder loads that index by itself; started anywhere else, read
   it from that path. These matter most here: "Cockpit plan" (Mike's conventions for endpoints and services), "Agent
   MCP prototype", "Orchestration lessons", "Lighter gates", "Quality gate before commit", "Subagent model choice",
   "Run Maven in an rsync'd mirror", "Shared checkout, concurrent sessions", "Leave the git index alone", "Per-session
   CSRF token", "Fail loudly over skip", "No repeated getters", "No Spotless".
4. `/Users/mike/skyve-sail-work/cockpit/STREAM-RULES.md` and `ORCHESTRATION.md` beside it: the rules and the log
   format of the last orchestrated run on this branch. Reuse them.

## Where you work

- **Branch:** create `agent-phase0` off `cockpit`, in a new worktree `/Users/mike/skyve-agent-phase0`. Streams may
  branch off it in worktrees of their own; you merge them into `agent-phase0` after their gate.
- **Never** write, build, stage or commit in `/Users/mike/_/skyve` (Mike's Eclipse checkout) or in
  `/Users/mike/skyve-cockpit` (the `cockpit` branch, which Mike is testing). Never merge into `cockpit`. Never push.
  Mike merges.
- **State:** `/Users/mike/skyve-sail-work/agent-phase0/`, with `ORCHESTRATION.md` (running log), `STREAM-RULES.md`
  (copied from the cockpit run and adapted), `FOR-MIKE.md` (questions and findings for Mike), and a decisions file per
  stream. Nothing durable goes under `/private/tmp`.
- **Builds and tests** run in an rsync'd mirror of a worktree, with Maven offline. Never install into `~/.m2`.
- **Ports:** a deployed server, if you need one, takes a port offset nothing else uses. Check what is listening first
  and record the offset in the log.

## Hard rules

1. **A spike, in product-quality code.** Do the smallest thing that answers the questions and meets the exit criteria.
   No abstraction the spike does not need. But what is written follows the repo's conventions, has Javadoc on its
   public surface and passes the gates, because phase 1b builds on it.
2. **Off by default.** The endpoint does nothing unless a setting enables it and the user holds a role, as the SAIL
   recorder does. With it off, an application behaves exactly as before. Follow Mike's conventions from the cockpit
   plan: a servlet declared in `web.xml`, not JAX-RS; a service reached through an interface, a static singleton and
   an `EXT` accessor, not injection; plain imperative code, not callbacks. A new path needs a Spring Security matcher,
   and a mutating request must pass the session CSRF check.
3. **The guard is the point.** Every operation goes through the view as applied to the bean. An operation the view
   does not allow is refused, never silently skipped. Each of the five refusals has a test that fails when the guard
   is removed, and you show that failure.
4. **Do not change the renderers' behaviour.** If reusing `ViewJSONManipulator` or the edit servlet's code needs it
   changed, the change must leave SmartClient's and PrimeFaces' requests and responses byte for byte the same, with a
   test that shows it. If that is not possible, do not make the change: answer question 1 with what you found.
5. **Subagent models:** Sonnet by default; Opus for streams that write product code and for the one correctness
   review. Decide on every call.
6. **Gates:** as the "Lighter gates" and "Quality gate before commit" notes say. One combined review per stream on its
   first complete version; fix rounds run the touched tests and ECJ; the full gate runs once on the final commit.
7. **Don't claim what you didn't verify.** Report what ran, its result, and what was skipped.
8. **Ask once, in a batch.** Put questions for Mike in `FOR-MIKE.md` with your recommendation, and carry on with
   whatever does not depend on the answer.

## Order of work

1. **Read and answer on paper.** One read-only stream answers questions 1, 3 and 5 from the code: whether the
   SmartClient apply path can be driven without SmartClient's request shape; how a conversation is held, locked and
   protected; what `ActionAvailability` needs when no renderer has run. It cites the files and lines it read. From
   that, you choose the smallest design and record it. If the honest answer to question 1 is that a renderer-neutral
   core must be extracted first and that is larger than the rest of the spike, stop and ask Mike.
2. **Fixture.** A kitchen-sink document and view with: a field whose blur handler rerenders; a conditionally disabled
   field; a conditionally invisible field; a lookup with a filtered query; a conditional action; and a claim-shaped
   case (an amount whose blur rerender splits the tax by a category's rate: 22.00 gives 20.00 and 2.00 at 10 percent).
3. **Endpoint and operations.** `open`, `observe`, `set`, `get`, `action`, `save`, `delete`, with typed values and the
   view guard, answering questions 2 and 4 as they are met.
4. **Tests.** H2 tests through the real servlets, following `docs/ai/test-patterns.md`: the fixture driven end to
   end; `preRerender` run by a `set`; each refusal, shown red without the guard.
5. **Review and gate.** Then merge into `agent-phase0`.
6. **Apps, last.** The plan's Apps expense claim step needs Apps assembled on this branch's Skyve. Apps is on the
   Skyve 10 line and WildFly 35; this branch is Skyve 12 on Jakarta EE 11. Find out what assembling it costs before
   doing it. If it is more than the rest of the spike, stop and ask Mike, with the fixture's claim-shaped result in
   hand. If you do run it, the restore must have its financial data anonymised first: see the "Agent MCP prototype"
   note, and never run a restore while anything else uses that server.
   **Nothing of Apps is committed anywhere.** Apps is only a test subject. Work on a copy of it (a `git archive` of
   the Apps repository) under `/Users/mike/skyve-sail-work/agent-phase0/`. No Apps source, metadata, generated code or
   data goes into the Skyve repository, and no test in the Skyve repository depends on Apps. Never write, commit or
   push in the Apps repository itself: whatever Apps needs changed to assemble on this line stays in the copy, and
   you list those changes in `FOR-MIKE.md`.
7. **Record.** Fill the phase 0 acceptance checklist in the plan. Write the answers to the five questions, with the
   code cited, and the recommendation (build phase 1b as planned, or extract a renderer-neutral core first) into the
   plan, in a section "Phase 0 results". List what client-side behaviour the engine cannot reproduce for the views
   it tried.

## The SAIL jar change

It is flowing master, `ee11`, `skyve12`, `cockpit` while you work. Phase 0 does not depend on it and touches none of
its files. If it reaches `cockpit` before you finish, merge `cockpit` into `agent-phase0` and rerun the touched tests.
Expect a conflict only in `skyve-web/pom.xml` or `skyve-war/pom.xml`, and only if you added a dependency. If you want
a real SAIL script as a cross-check, write it after that merge.

## When you are done

Stop, and tell Mike:

- what was built and where (branch, commits);
- each acceptance check, as passed, failed or not run, with how it was verified;
- the answers to the five questions and your recommendation;
- everything in `FOR-MIKE.md`;
- anything you did that the plan did not ask for.

Do not start the next phase.
