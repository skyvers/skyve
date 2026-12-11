# Plan: the EL gate

12 December 2026. Branch `el-gate`, from `agent-3` at the close of 3a (ec9578014d), worktree `~/skyve-el-gate`.
It is merged back into `agent-3` when it closes, and 3b starts after it (decision 138's discussion, Mike, 12 December).
Mike's decisions 138 to 142 of [plan_agent_mcp.md](plan_agent_mcp.md) are settled. **Mike accepted every
recommendation for E1 to E8 on 12 December**; they are decisions 143 to 150. **He then reopened 141, with E1, which
follows from it.** The question is whether to give EL plain `BigDecimal` values, or to keep Skyve's `Decimal2/5/10`
objects and their methods (see [Decision 141, reopened](#decision-141-reopened)). Nothing is built until that is
settled and Mike says go.

The draft written during 3a's phase gate is `~/skyve-sail-work/el-gate/PLAN-DRAFT.md`; this plan replaces it.

## Summary

Expressions that people and agents type, rather than developers, should be checked before EL runs them. They come from
agent tasks, Communication templates, the Configuration emails, stored report templates, import columns and Tag
conditions. Today safe-el's data mode stops the dangerous ones: method calls, class access, lambdas. Nothing stops the
**wrong** ones. EL quietly truncates Skyve decimals, divides whole numbers into binary fractions, compares `1.0` and
`1.00` as different, and turns an enum string with the wrong case into a run-time exception.

The run builds a **gate**: Skyve's own tokenizer, parser and typer for a strict subset of EL. The typer knows every
binding's Skyve type from metadata.
- What the gate accepts is handed to EL unchanged, so it means exactly what it means in EL.
- What it refuses gets a message that says where, what was found, what was expected, and how to write it instead.
- New behaviour comes only from functions that exist in full EL too.

The same typer runs over metadata `{el:}` and `{rtel:}` in `generateDomain`, **as warnings**. Metadata keeps full EL.

Separately, **Skyve decimals reach EL as `BigDecimal` everywhere**, metadata included, which makes decimal arithmetic
and comparison right.

Size: Medium. About 700 to 1,000 lines of main code and as many of tests. It removes most of 3a's stopgap checks.

## Decisions already made

- **138** A gate in front of EL, not a new language. Rejected: changing EL's meaning, JavaScript, and a main-code
  dependency on one EL implementation's parser. Tests may use Expressly's parser, as a reference.
- **139** Refuse, don't redefine. New behaviour only as functions that also exist in full EL (static methods on
  `ELFunctions`, in its default namespace).
- **140** Scope: agent task expressions and every user-entered `{el:}`/`{rtel:}` (rows 1-5, 9-10, 12, 16-17, 19 and
  29 of safe-el's inventory, `~/skyve-sail-work/safe-el/inventory.md`). `{rtel:}` is typed as `{el:}` there. Metadata
  keeps full EL, with the typer's warnings in `generateDomain` in this run.
- **141** Skyve `Decimal` values reach EL as `BigDecimal` everywhere, metadata included.
- **142** The temporal and spatial methods are exposed through the gate's allow-list.
- From 3a: FOR-MIKE-3a 7 (c), "the parse-tree check is decided before 3b lets agents write tasks". This run is that
  check.

## What EL does today

A probe of Expressly 6.0.0, the version Skyve ships, run on 12 December. `h` is a stand-in `Number` subclass shaped
like Skyve's `Decimal`, holding 0.50. Step 0 repeats the probe with `Decimal2` itself, through `BindingELResolver`.

| Expression | EL gives | Right answer | Why |
|---|---|---|---|
| `h + h`, `h * 3`, `-h` | `0` (`Long`) | 1.00, 1.50, -0.50 | A `Number` that is not a `BigDecimal` is coerced to `Long` |
| `h > 0` | `false` | true | Comparisons coerce it to `Long` too: **decimal conditions are wrong in metadata today** |
| `h / 2` | `0.25` (`Double`) | 0.25 exactly | `/` on non-`BigDecimal` operands is `Double` division |
| `7 / 2`, `7 div 2` | `3.5` (`Double`) | 3 or 3.50, as chosen | Whole numbers divide as `Double` |
| `7 mod 2` | `1` (`Long`) | 1 | Exact |
| `bd mod 2` (`bd` = 7.5) | `1.5` (`Double`) | 1.5 exactly | `mod` with a `BigDecimal` side is `Double` |
| `bd / 2` | `3.8` | 3.75 | `BigDecimal` division rounds half up to the **dividend's** scale |
| `bd * 0.1` | `0.7500000000000000416…` | 0.75 | A decimal literal is a `Double`, then made exact |
| `0.1 + 0.2` | `0.30000000000000004` | 0.3 | Decimal literals are `Double` |
| `1.0 == 1.00` (`BigDecimal`) | `false` | true | `==` with a `BigDecimal` side is `equals`, which compares scale |
| `h == 1` with `h` 1.00 | `true` | true | Coerced to `Long`, so 1.50 == 1 is also `true` |
| `status == 'Open'` (constant `open`) | `IllegalArgumentException` at run time | refuse when typed | String coerced by `Enum.valueOf` |

Two consequences for decision 141:

- **`==` changes.** With decimals as `BigDecimal`, `bean.amount == 1` for 1.00 turns from `true` to `false` (scale),
  and 1.50 == 1 turns from `true` to `false` (right). The gate refuses `==` with a decimal side and steers to
  `same(a, b)`. Metadata gets a warning (E1).
- **Decimal-only methods stop resolving** on a `BigDecimal`: `lessThan`, `greaterThan`, `lessThanOrEqual`,
  `greaterThanOrEqual`, `approximately`, `bigDecimalValue`. A grep of skyve-war's shipped `{el:}` finds none. The three
  arithmetic expressions it does have are `(bean.xCount + 1).intValue()` on integers, which 141 does not touch.
  Step 0 counts the same over Apps.

## Scope

### In scope

1. **The gate.** Tokenizer, parser and tree; typer; method allow-list; error messages with "did you mean".
2. **New functions** on `ELFunctions`, usable in full EL too (see the per-type table).
3. **Decision 141.** `BindingELResolver`, `DataELResolver` and the validation resolvers hand EL a `BigDecimal` for
   every Skyve `Decimal`, at its scale. Results convert back to the declared type wherever Skyve knows it.
4. **Wiring.** The gate in front of every data-mode `evaluate`, `format` and `validate`, and of the task mode. It
   replaces 3a's `TaskExpressionText` lexical check, the typed-placeholder validation in `TaskExpressionEvaluator` and
   the run-time scale check (D-G). Typed completion from the gate replaces evaluating the penultimate expression.
5. **Metadata warnings** in `generateDomain` and in the startup metadata validation, with a count per rule.
6. **A scan job** that lists every stored row whose expression the gate refuses.
7. **The expression guide** served to agents, and a one-page developer document.
8. **The release note** in `docs/skyve-12-changes.md`: decimals in EL, the gate, the warnings, the scan job.
9. **The PrimeFaces filter race in SAIL**, found at 3a's phase gate (see [The PrimeFaces filter race](#the-primefaces-filter-race)).

### Out of scope

- FreeMarker's own member access in stored report templates. This is safe-el's follow-up and is still unscheduled.
- Behaviour statements stored as data (Flows, F2). They will use the data mode once it exists.
- Changing what metadata EL accepts. Its warnings stay warnings.
- Agents writing tasks. That is 3b (saved tasks) and 3c (`draftTask`).

## Decision 141, reopened

Mike, 12 December: is handing EL a `BigDecimal` right, or should EL keep Skyve's `Decimal2/5/10` objects, with
people and agents using their methods (`add`, `multiply`, `greaterThan`), as in Java? A probe of real `Decimal2`
values in Expressly 6.0.0 (12 December):

| Expression (`h` is `Decimal2` 0.50, `rate` is `Decimal5` 0.12345) | EL gives |
|---|---|
| `h.add(h)`, `h.multiply(rate)`, `ten.divide(three)` | 1.00, 0.06, 3.33, each a `Decimal2` (the receiver's type and scale, half up) |
| `h.add(rate)` / `rate.add(h)` | 0.62 (`Decimal2`) / 0.62345 (`Decimal5`): the receiver decides |
| `h.greaterThan(Decimal2.ZERO)` | `true` |
| `h.greaterThan(0)` | `IllegalArgumentException`: `Decimal.compareTo` takes only a `Decimal` or `BigDecimal` |
| `h.add(1)` | `MethodNotFoundException` |
| `Decimal2(1)` | `MethodNotFoundException`: the constructors are ambiguous for a whole number; `Decimal2('1')` works |
| `h.add(null)` / `null.add(h)` | `NullPointerException` / `null`; operators treat `null` as 0 |

The options and the recommendation are in Mike's discussion of 12 December, recorded here once he decides.

## Questions for Mike

Each has options and a recommendation. "Accept all recommendations" settles them all.

**E1. What decision 141 does to metadata that compares or calls methods on decimals.** **Accepted by Mike on 12 December: (a), reopened with 141.**

- (a) **Plain `BigDecimal` at the attribute's scale.**
  - `==` against a decimal changes, as above.
  - The six Decimal-only methods stop resolving in EL.
  - `generateDomain` warns on both, step 0 counts them over skyve-war and Apps, and the release note lists them with
    their replacements: `same(a, b)`, `a lt b`, and plain arithmetic.
- (b) A `BigDecimal` subclass that keeps the Decimal-only methods.
  - Fewer expressions break.
  - But there would be a second decimal type in EL, and `equals` would be asymmetric between it and a plain
    `BigDecimal`. That is the kind of quiet wrong answer this run removes.
- *Recommended: (a).* Shipped Skyve has no such call. Apps' count decides whether the release note needs a migration
  table.

**E2. Which rules metadata warnings apply.** **Accepted by Mike on 12 December: (a).**

- (a) **The wrong-answer rules only:**
  - decimal truncation;
  - binary fractions (decimal literals, whole-number `/`, `mod` with a decimal);
  - `==` with a decimal side;
  - an enum string that is not a constant;
  - `==` across temporal types;
  - an unknown binding.

  Not the not-allowed rules (method calls, class references, imports), which metadata uses on purpose: `intValue()`,
  `newGeometry`.
- (b) Every rule: metadata would print hundreds of warnings about things that are fine there.
- (c) (a), plus a single count of not-allowed forms per module, as a measure for later.
- *Recommended: (a).*

**E3. Stored rows the gate refuses, on upgrade.** **Accepted by Mike on 12 December: (a).**

- (a) **The gate is on from the release.**
  - Saving a refused expression fails with the gate's message.
  - A refused stored expression fails where it is evaluated, loudly, as data mode does today for a refused form.
  - The scan job runs once at startup after the upgrade, beside `ValidateMetaDataJob`, and on demand. It logs every
    refused row with its message and replacement.
- (b) As (a), plus a `skyve.json` switch to `warn`: evaluate refused stored rows as data mode does today, and log.
  The switch is the escape hatch for a customer whose emails would stop.
- (c) Warn-only for one release, then enforce.
- *Recommended: (a)*, as with your "fail loudly over skip". (b) is the fallback if Apps or a customer database shows
  many refused rows in step 0.

**E4. Time between two dates.** **Accepted by Mike on 12 December: (a).**

- (a) **Functions `daysBetween`, `weeksBetween`, `monthsBetween`, `yearsBetween`, `hoursBetween`, `minutesBetween`**
  on `ELFunctions`, typed by the gate. They read plainly and need no class import.
- (b) Allow `until(other, ChronoUnit.DAYS)` on the `java.time` values, which needs `ChronoUnit` imported as a class.
- *Recommended: (a).*

**E5. Geometry measures (`getArea`, `getLength`, `distance`), which return a binary `double`.** **Accepted by Mike on 12 December: (a).**

- (a) **Allowed in comparisons** (`distance(a, b) lt 1000`) and inside `round(x, places)`, which gives a `BigDecimal`.
  Refused in arithmetic, and when set into a decimal attribute.
- (b) Refused entirely.
- (c) Allowed freely, accepting binary results.
- *Recommended: (a).*

**E6. Constructive spatial operations (`buffer`, `union`, `intersection`, `difference`, `convexHull`).** **Accepted by Mike on 12 December: (a).**

- (a) **Refused in this run.** They cost CPU and memory on large geometries, and nothing asks for them yet.
- (b) Allowed, with a limit on input points.
- *Recommended: (a).*

**E7. Functions over collections.** **Accepted by Mike on 12 December: (a).**

- (a) **`size(list)`, `sum(list, 'attr')`, `min(list, 'attr')` and `max(list, 'attr')` now.** The attribute name is a
  string literal the typer checks against the element document. `count(list, condition)` waits for a need.
- (b) (a) plus `count(list, 'condition')`, the condition a literal expression typed against the element document.
- *Recommended: (a).*

**E8. Where agents read the expression guide.** **Accepted by Mike on 12 December: (a).**

- (a) **A one-screen core in `describeSystem` under `expressions`**, plus the full lists as an MCP resource
  `skyve://expressions`. The benchmark measures whether clients read the resource. If they don't, the lists move into
  `describeSystem` behind a flag.
- (b) Everything in `describeSystem`.
- (c) The resource only.
- *Recommended: (a).*

## The language the gate accepts

A strict subset of EL 6. Every form in it parses the same in Expressly; the corpus test checks this.

- **Literals:** strings in `'…'` or `"…"`; whole numbers; `true`, `false`, `null`.
  - Refused: decimal and exponent literals. The message gives the replacement, `Decimal2('0.1')` for `0.1`.
- **Names:**
  - The context's variables:
    - `bean` in metadata and data mode;
    - a task's inputs and variables, and the agent view's map;
    - `user` and `stash` in data mode, untyped (see below).
  - Enum constants by their type's simple name, as `ELExpressionEvaluator.ENUM_BEANS` already binds them.
  - The constructors `Decimal2(…)`, `Decimal5(…)` and `Decimal10(…)`.
- **Access:** `.name`, `['literal']`, and `[n]` on a collection with a whole-number index.
  - Task mode keeps 3a's rewrite of `bean.a.b` to `bean['a.b']`.
- **Operators:**
  - arithmetic: `+ - * / div % mod`, and unary `-`;
  - comparison: `== != < > <= >= eq ne lt gt le ge`;
  - logic: `&& || ! and or not`;
  - `empty`;
  - `? :`;
  - text joining: `+=`;
  - parentheses.
- **Calls:** functions on the gate's list, in the default namespace; methods on the allow-list of their receiver's
  type.
- **Refused:**
  - `;`, `=` and `->`;
  - set, list and map literals;
  - static fields and methods other than enum constants and the Decimal constructors;
  - class names;
  - `${`/`#{` inside an expression;
  - any method not on the list.
- **Size:** 3a's limits move into the gate: `MAX_DEPTH` nesting and the unbounded-text refusal. The run budgets,
  such as `maxStatements`, stay where they are.

## The typer

- Every binding gets its Skyve attribute type from metadata, through `BindUtil.getMetaDataForBinding`.
  - Collection elements are typed by the element document.
  - Task inputs and variables are typed by their declarations, and the agent view's map by its widgets.
  - Java generics are never consulted.
- Values are typed by the **declared** document. An attribute only a subtype has is refused, and the message names the
  subtype.
- **Untyped values** (`stash`, `user` attributes, application prefixes; data mode only) may only be:
  - compared with `null`;
  - tested with `empty`;
  - joined as text.

  Arithmetic, `==` against a decimal and method calls on them are refused: "convert first: `Decimal2(stash.rate)`".
- **The result** is checked against the target where the context has one:
  - a condition must be `bool`;
  - a task `set` must be the attribute's type, with the conversions 3a's `TaskLiterals` allows;
  - a template part may be any type, and is displayed.

### Per type

| Skyve type | Value in EL | Refused | Steered to, or added |
|---|---|---|---|
| text, memo, markup, colour, id | `String` | arithmetic | `+=` joins text; the text methods |
| integer, longInteger | `Integer`/`Long` | `/` and `div` of two whole numbers | `Decimal2(count) / 3`; `mod` of whole numbers is exact. Overflow is documented: it cannot be caught |
| decimal2, decimal5, decimal10 | `BigDecimal` at the type's scale (141) | decimal literals; `==`/`!=` with a decimal side; `mod` with a decimal side; a `Double` anywhere | `Decimal2('0.1')`; functions `same(a, b)` and `round(x, places)`. The message states that `/` rounds half up to the dividend's scale |
| bool | `Boolean` | arithmetic | `and`, `or`, `not` |
| enum | the generated enum | a string that is not a constant name | "did you mean" with the constant names. Enum methods stay refused (safe-el, FOR-MIKE answer (a)) |
| date, time, dateTime, timestamp | `DateOnly`, `TimeOnly`, `DateTime`, `Timestamp` | arithmetic; `==` across two temporal types; every mutator | comparisons; the temporal methods; functions `today()`, `now()`, `format(value, pattern)` and E4's |
| association, inverseOne | bean | `==` between beans; method calls | typed access; `empty`; `bean.contact.bizId == x` |
| collection, inverseMany | list of beans | arithmetic; a non-whole index | `[n]`; `empty`; E7's functions |
| content, image | content id `String` | methods; joining text | `empty` |
| geometry | JTS `Geometry` | arithmetic; `==`; mutators; E6 | the spatial methods; E5 |

### Method allow-list

Each entry gives a receiver type, a name, the argument types and a declared result type. Only pure methods are on
it. Mutators never are: `Date.setTime`, the deprecated `Date` setters, and JTS `apply`, `setSRID`, `setUserData` and
`normalize`.

- **Text:** `toUpperCase`, `toLowerCase`, `trim`, `strip`, `substring`, `length`, `isEmpty`, `isBlank`, `contains`,
  `startsWith`, `endsWith`, `indexOf`, `replace` (literal text). `repeat` is refused (memory).
- **Skyve temporal types:**
  - `toLocalDate`, `toLocalDateTime` and `toLocalTime`, by type (`TimeOnly` has only `toLocalTime`);
  - `before`, `after`, `compareTo`, `getTime`.
- **`LocalDate`, `LocalDateTime`, `LocalTime`:**
  - `isBefore`, `isAfter`, `isEqual`;
  - `plusDays/Weeks/Months/Years`, `minus…`, `plusHours/Minutes`, `minusHours/Minutes`;
  - `getYear`, `getMonthValue`, `getDayOfMonth`, `getDayOfWeek`, `getDayOfYear`, `getHour`, `getMinute`;
  - `lengthOfMonth`, `isLeapYear`;
  - `withDayOfMonth`, `withMonth`, `withYear`;
  - `atStartOfDay`, `toLocalDate`, `toLocalTime`.

  They are immutable, so none of them change the bean. Setting a `java.time` result into a Skyve temporal attribute
  converts it, as `newDateOnlyFromLocalDate` does.
- **Geometry:**
  - relations: `intersects`, `touches`, `contains`, `within`, `covers`, `coveredBy`, `crosses`, `overlaps`,
    `disjoint`, `equalsTopo`, `isWithinDistance(g, d)`;
  - checks: `isEmpty`, `isValid`, `isSimple`;
  - parts: `getCentroid`, `getEnvelope`, `getGeometryType`, `getNumPoints`, `getDimension`;
  - measures: `getArea`, `getLength`, `distance`, as E5 says.
- **Decimal (`BigDecimal`):** `abs`, `negate`, `signum`, `scale`, `compareTo`, `max`, `min`.
  - `setScale` is refused in favour of `round(x, places)`, which has no `RoundingMode` to import.
  - `pow` is refused (exponent bomb).
- **Collections:** no methods; E7's functions instead.

### Messages

Every refusal gives:
- the position (line and column of the token);
- the type found and the type expected;
- a full replacement expression where one exists.

"Did you mean" covers attributes, enum constants, methods and functions, within edit distance 2. Example:

> `bean.total * 0.1` at column 14: `0.1` is a binary fraction. Write `bean.total * Decimal2('0.1')`.

## Implementation

### Where the gate sits

- A new package, `org.skyve.impl.bind.gate`, in skyve-core:
  - `ExpressionTokenizer`;
  - `ExpressionParser`, and the tree records;
  - `ExpressionTyper`;
  - `MethodAllowList`;
  - `GateFunctions` (the signatures of the new `ELFunctions`);
  - `ExpressionGate`, the entry point.
- `ExpressionGate.check(text, GateContext)` returns a `GateResult`: the result type, and the problems, each with
  position, rule, found, expected and replacement.
- A `GateContext` gives:
  - the customer and the document;
  - the task's declared names, or none;
  - the mode: task, data, or metadata warnings;
  - the target type, or none.
- **Data mode:** `ELExpressionEvaluator.evaluateData`, `formatData`, `validateData`, `BindUtil.evaluateConditionData`
  and `validateConditionData` call the gate first, then today's `DataELResolver` path. The resolver stays as the
  second layer.
  - At evaluation the bean's own document types the expression, so `validateData` without a document checks syntax
    and allowed forms only, as today.
  - Results are cached by text and document in a bounded cache. A Communication sent to thousands of contacts types
    its body once.
- **Task mode:** `TaskExpressionEvaluator.typeOf` and `evaluate` call the gate with the task's names. The following
  are deleted, with their tests replaced by gate tests:
  - `TaskExpressionText`'s lexical check;
  - the typed-placeholder evaluation;
  - the run-time scale check (D-G, gap D33).
- **Metadata:** `LocalDesignRepository` and `ViewValidator`, where they call `ExpressionEvaluator.validate`, also run
  the gate in warnings mode, under 140's scope and E2's rules.
  - Warnings go to the generator's output and the startup validation log.
  - The last line is a count per rule.
  - An unknown binding is already an error there, and stays one.
- **Decision 141:**
  - `BindingELResolver.getValue`, `DataELResolver` and the validation resolvers return `Decimal.bigDecimalValue()`
    for a Skyve `Decimal`.
  - Where Skyve sets an EL result into an attribute, or checks it against a return type, a `BigDecimal` converts to
    the declared `Decimal2/5/10`. These are the behaviour `set`, default values, and `validateTypesafe`'s return-type
    check. Step 0 lists every such site.
  - Display formats a `BigDecimal` by the binding's converter where there is one. Otherwise it shows its scale.
- **Completion:** `completeWithoutPrefixOrSuffix` in data mode parses the fragment, types the receiver and offers its
  attributes, allowed methods and functions. Nothing is evaluated.

### The scan job

- `ExpressionScanJob` in skyve-ext, scheduled like `ValidateMetaDataJob`.
- It runs over safe-el's rows: Communication fields, Configuration emails, ReportTemplate `<@format>`, ImportExportColumn
  and Tag conditions.
- It writes each refused row (document, bizId, field, message, replacement) to the job log.
- It runs once at startup after an upgrade (E3), and from the Control Panel.

### The PrimeFaces filter race

Found at 3a's phase gate: `pf-converters-numbers` step 179 checked a data table's rows while they were still
unfiltered.

- **The cause.** `PrimeFacesSelenide.typeFacesFilter` selects the old text with Ctrl+A (Cmd+A), then types the value
  in a second `sendKeys`.
  - PrimeFaces 13 counts the chord's key-up as a filter key: `PrimeFaces.utils.ignoreFilterKey` lets clipboard keys
    through, and Ctrl+A is one. So the chord starts the table's filter delay.
  - When the machine is slow enough that the next `sendKeys` comes after the delay, a request goes out with the
    **old** text.
  - `requestSent()` counts any request since the mark, so the step waits for that stale request's response, and the
    next step reads the old rows.
  - A value of several characters can do the same between keys.
- **The fix.** The page hook records each data table request's filter text (from `pfAjaxSend`'s request data). The
  step waits until a request carrying the wanted text has been answered, not just any request. The same applies when
  a filter is deleted (the wanted text is empty).
  - Waiting for that request is a condition wait, so it keeps the no-sleeps rule.
  - The stream checks the other typed-filter paths (the Vue grid's text filter, SmartClient's filter editor) for the
    same stale request, and fixes any it finds the same way.
- **The red.** It must make the stale request come first every time, for example with the table's
  `cfg.filterDelay` set to 0 by a script step, plus the held-requests calls (`AwaitHeldRequests`,
  `ReleaseRequests`). The old code must fail it, and the new code pass it.

### Streams

As 3a: each stream in its own worktree and rsync'd Maven mirror, on Opus. There is one combined review per stream, and
one Opus correctness review before the phase gate. Streams touch only the files they own.

**The seam** is committed first by the orchestrator: the `gate` package's tree records, `GateContext`, `GateResult`, the
`ExpressionGate` interface with a stub that accepts everything, and the new `ELFunctions` signatures.

| Stream | Builds | Owns |
|---|---|---|
| G1 `el-syntax` | Tokenizer, parser, tree; the corpus test against Expressly's parser (test scope); refusals of forms | `gate` tokenizer and parser classes, their tests |
| G2 `el-types` | Typer, method allow-list, functions, messages and "did you mean"; the per-type refusals | `gate` typer, allow-list and message classes; `ELFunctions` |
| G3 `el-decimals` | Decision 141 in the resolvers and the conversion sites; metadata warnings in `generateDomain` and startup validation; the warning counts over skyve-war and Apps | `BindingELResolver`, `ValidationELResolver`, `ValidationEnumELResolver`, `LocalDesignRepository`, `ViewValidator`, `DomainGenerator`, the conversion sites step 0 lists |
| G5 `sail-pf-filter` | The PrimeFaces filter race fix and its red; the converters suite run twice under load | skyve-sail `PrimeFacesSelenide` (the filter methods and the page hook), and the Vue or SmartClient filter code if the check finds the same race; the red's SAIL fixture |
| G4 `el-wiring` | The gate in data and task mode; deleting 3a's stopgaps; completion; the scan job; the guide in `describeSystem` and the resource; the developer document and release note | `ELExpressionEvaluator`, `DataELResolver`, `TaskExpressionEvaluator`, `TaskExpressionText`, `BindUtil`'s data-condition methods, skyve-web `TaskExpressions` and `AgentDiscovery`, the scan job, the admin Control Panel action, `docs/` |

G5 touches nothing of the others, and starts at once. G1, G2 and G3 start together on the seam. G4 starts on the seam's stub, and takes G1 and G2 as they merge.
`DataELResolver` is G4's: G3 hands G4 the one-line decimal change in it.

### Order

0. **Step 0, the orchestrator, before the seam.** See "Facts to settle by running" 1 to 4. Their answers may change
   E1 to E3.
1. The seam.
2. G1, G2, G3, G4 and G5.
3. The phase gate. The report to Mike. Stop.

### Gates

As 3a, with the lighter-gates rules:
- **Stream:** its tests; every refusal red (check patched out, test failing); changed lines covered; ECJ 0 new; Sonar 0
  on changed lines; one combined review.
- **Phase:**
  - the full suite;
  - the checklist;
  - reds again on the final tree;
  - the Opus correctness review fixed;
  - the review-miner rubric, PR and code-slop reviews;
  - browser SAIL: the kitchen-sink suites and the converters suite, because decimals display through EL;
  - the Apps SAIL suite, because 141 changes metadata EL in a real application;
  - the real-client run, with the AI benchmark below.
- **Ports:** 730 (8810) for the server and 740 (8820) for browser legs, unless Mike says otherwise at go.

## Acceptance checklist

1. Every form and type rule in "The language the gate accepts" and the per-type table has a test that refuses it,
   with its message, and a red.
2. The corpus test: every expression the gate accepts, from the tests and from every shipped skyve-war and Apps
   `{el:}`, parses in Expressly to the same tree shape. Every refused form either fails to parse there or is in the
   refused list.
3. Decimal arithmetic and comparison are exact in metadata, data mode and tasks. Each wrong answer in "What EL does
   today" has a test that pins the corrected one, through a real `Decimal2` attribute.
4. `generateDomain` prints the warnings for skyve-war's modules, with a count per rule. The run records:
   - the counts for skyve-war and Apps;
   - the number of shipped expressions whose result changes under 141.
5. Data mode and the task mode refuse through the gate at save, at validation and at evaluation. Each of safe-el's
   inventory rows has a test.
6. 3a's `TaskExpressionText` check, typed placeholders and run-time scale check are gone. All of 3a's expression tests
   still pass, or are replaced by gate tests that refuse the same text.
7. Completion offers typed attributes, methods and functions, and evaluates nothing.
8. The scan job lists the refused rows of a seeded database, and nothing for clean ones.
9. The guide appears in `describeSystem`, and the resource reads back.
10. Gate cost: under 50 µs per check of a typical template expression. A cached check is a map lookup.
11. The developer document and the release note are written.
12. The PrimeFaces filter red fails on the old code and passes on the new. The converters suite is green twice in a
    row on a loaded machine, with no rerun.

## Facts to settle by running

1. **Step 0: decimals in metadata.** The probe above, with `Decimal2` through `BindingELResolver`, in a skyve-core test.
   Then list every site where an EL result is set or type-checked, for 141's conversion.
2. **Step 0: counts.** Over skyve-war and Apps (read only, nothing committed), count the metadata expressions that:
   - do arithmetic or comparison on decimals;
   - use `==` with a decimal side;
   - call a Decimal-only method;
   - compare an enum with a string.

   These counts settle E1. If Apps has many, they also settle E3.
3. **Step 0: stored rows.** Run the gate as a throwaway check over the stored expressions of a copy of an Apps
   database, if one is at hand. Otherwise over the kitchen-sink seed data. This also feeds E3.
4. **Step 0: Expressly's grammar.** List the EL 6 productions, and mark each as in or out of the subset. The list
   becomes the corpus test's checklist.
5. **The gate's cost** at the phase gate (checklist 10).
6. **Display of decimals** after 141: the converters suite, and a list view with decimal columns in SmartClient and
   PrimeFaces.

## AI validation plan

- **The benchmark:** plain-English requests through the real-client harness, about 20 of them. Examples: "send a
  reminder 3 days before the due date", "tax at 10% of the total", "only open claims".
- **Clients:** Claude Code headless with `--model` set to a frontier model, Haiku, and older models where available.
- **Measures:**
  - the first-draft acceptance rate;
  - the fix rounds needed;
  - whether the agent read the guide.
- **The comparison:** the gate's subset against today's data-mode EL. The question is whether the gate's messages make
  agents right sooner. Results go in a "Results" section added at the close.

## Size

- **Main code**, about 700 to 1,000 lines:
  - tokenizer about 150;
  - parser and tree about 300;
  - typer about 300 to 400;
  - allow-lists, functions and messages;
  - G3's resolver and conversion changes, and the scan job, about 150 more.
- **Tests:** about the same.
- **Removed:** the typed-placeholder validation in `TaskExpressionEvaluator`, most of `TaskExpressionText` (370 lines),
  and the run-time scale check.
