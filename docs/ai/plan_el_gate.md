# Plan: the EL gate

12 December 2026. Branch `el-gate`, from `agent-3` at the close of 3a (ec9578014d), worktree `~/skyve-el-gate`.
It is merged back into `agent-3` when it closes, and 3b starts after it (decision 138's discussion, Mike, 12 December).

Status:
- Mike's decisions 138 to 142 of [plan_agent_mcp.md](plan_agent_mcp.md) are settled.
- **Mike accepted every recommendation for E1 to E8 on 12 December.** They are decisions 143 to 150.
- **The same day he revised 141.** Skyve decimals stay `Decimal2/5/10` in EL, and the gate steers to their methods,
  as in Java. `Decimal.compareTo` gains whole numbers. E1 follows from this.
- **He also ruled that nothing in this plan is deferred.** Everything below is built in this run (decision 151).
- `compareTo` also takes doubles and floats (decision 152).
- **Built and gated on 12 and 13 December 2026**, in streams G1 to G6 (G4b for the guide), on `el-gate` from
  a6ae2b6e6c to 1f8bc2692e. Every checklist item is met (below), and "EL gate AI validation results" at the end gives
  the evidence. Decisions taken during the run are in "Decisions made during the run"; the plan's text is unchanged
  where the build followed it.

The draft written during 3a's phase gate is `~/skyve-sail-work/el-gate/PLAN-DRAFT.md`. This plan replaces it.

## Summary

Some expressions are typed by people and agents rather than developers. They come from:
- agent tasks;
- Communication templates;
- the Configuration emails;
- stored report templates;
- import columns;
- Tag conditions.

They should be checked before EL runs them. Today safe-el's data mode stops the dangerous ones: method calls, class
access and lambdas. Nothing stops the **wrong** ones. EL quietly:
- truncates Skyve decimals in arithmetic and comparisons;
- divides whole numbers into binary fractions;
- compares `1.0` and `1.00` as different;
- turns an enum string with the wrong case into a run-time exception.

The run builds a **gate**: Skyve's own tokenizer, parser and typer for a strict subset of EL. The typer knows every
binding's Skyve type from metadata.
- What the gate accepts is handed to EL unchanged, so it means exactly what it means in EL.
- What it refuses gets a message that says where the problem is, what was found, what was expected, and how to write
  it instead.
- New behaviour comes only from functions that exist in full EL too.

**Decimals keep their Skyve types** (141 as revised). EL's operators are wrong on them, so the gate refuses operators
with a decimal side, and steers to the `Decimal` methods Java code already uses (`add`, `multiply`, `greaterThan`).
They keep the receiver's type and scale, rounding half up. Nothing changes for metadata at run time. Only one thing
changes in Java: `Decimal.compareTo` and its `lessThan` family accept whole numbers and doubles, where today they
throw (decision 152).

The same typer runs over metadata `{el:}` and `{rtel:}` in `generateDomain`, **as warnings**. Metadata keeps full EL,
and every operator on a decimal there is reported with its method replacement.

The run also does two other things:
- It restricts FreeMarker's member access in stored report templates, safe-el's open follow-up.
- It fixes the PrimeFaces filter race that 3a's phase gate found in SAIL.

Size: Medium to Large. About 1,100 to 1,400 lines of main code, and as many of tests. It removes most of 3a's stopgap
checks.

## Decisions already made

- **138:** A gate in front of EL, not a new language.
  - Rejected: changing EL's meaning, JavaScript, and a main-code dependency on one EL implementation's parser.
  - Tests may use Expressly's parser as a reference.
- **139:** Refuse, don't redefine. New behaviour comes only as functions that also exist in full EL: static methods on
  `ELFunctions`, in its default namespace.
- **140:** The scope.
  - Agent task expressions.
  - Every user-entered `{el:}`/`{rtel:}`: rows 1-5, 9-10, 12, 16-17, 19 and 29 of safe-el's inventory
    (`~/skyve-sail-work/safe-el/inventory.md`). There, `{rtel:}` is typed as `{el:}`.
  - Metadata keeps full EL, with the typer's warnings in `generateDomain` in this run.
- **141, as revised by Mike on 12 December:** Skyve `Decimal` values stay `Decimal2/5/10` in EL, metadata included.
  - The gate refuses EL's operators with a decimal side, and steers to the `Decimal` methods.
  - `Decimal.compareTo` (and `lessThan`, `greaterThan`, `lessThanOrEqual`, `greaterThanOrEqual`) accepts `Integer`,
    `Long`, `Short`, `Byte` and `BigInteger` exactly, and `Double` and `Float` as decision 152 says.
  - The first wording, "`BigDecimal` everywhere", was dropped. It changed the type every metadata expression sees,
    flipped `1.00 == 1` to false, broke the Decimal-only methods, and rounded differently from Java code.
- **142:** The temporal and spatial methods are exposed through the gate's allow-list.
- **143 (E1):** follows from 141. Metadata keeps its decimal behaviour, and every operator on a decimal there is a
  warning with its method replacement. Step 0 counts them over skyve-war and Apps.
- **144 (E2):** Metadata warnings apply the wrong-answer rules only.
- **145 (E3):** The gate is on from the release. A scan job lists refused stored rows once after the upgrade, and on
  demand.
- **146 (E4):** Time between dates comes from functions such as `daysBetween`.
- **147 (E5):** Geometry measures are allowed in comparisons, and through `newDecimal2/5/10(x)`. They are refused in
  arithmetic.
- **148 (E6), as decision 151 extends it:** Constructive spatial operations are allowed, with a limit on their input
  points.
- **149 (E7), as decision 151 extends it:** `size`, `sum`, `min`, `max`, and `count(list, 'condition')`.
- **150 (E8), as decision 151 extends it:** The guide's core goes in `describeSystem`, and its full lists in the
  resource `skyve://expressions`. `describeSystem` can also return the full lists, behind a flag.
- **151:** Nothing in this plan is deferred (Mike, 12 December). This brings in:
  - E6's limited constructive operations;
  - E7's `count`;
  - E8's flag;
  - FreeMarker member access in stored report templates (safe-el's follow-up), confirmed by Mike.
- **152 (Mike, 12 December):** `Decimal.compareTo` and its `lessThan` family also accept doubles and floats.
  - A `Double` converts through `BigDecimal.valueOf`, the shortest decimal that is that double, so 0.10 equals 0.1.
  - A `Float` converts through `Float.toString`, so `0.1f` is 0.1.
  - NaN and the infinities still throw `IllegalArgumentException`.
  - A double from a calculation compares as itself: `0.1 + 0.2` is 0.30000000000000004.
  - In gated EL, decimal literals are still refused, so a double comes only from a geometry measure:
    `bean.maxArea.greaterThan(geom.area)` compares without rounding the area first.
- From 3a: FOR-MIKE-3a 7 (c), "the parse-tree check is decided before 3b lets agents write tasks". This run is that
  check. It also closes 3a's gap D33: a variable set from an expression is typed by its declaration, not at scale 0.

## What EL does today

Probes of Expressly 6.0.0, the version Skyve ships, run on 12 December.

**Operators.** `h` is a `Decimal2` holding 0.50; `bd` is a `BigDecimal`.

| Expression | EL gives | Right answer | Why |
|---|---|---|---|
| `h + h`, `h * 3`, `-h` | `0` (`Long`) | 1.00, 1.50, -0.50 | A `Number` that is not a `BigDecimal` is coerced to `Long` |
| `h > 0` | `false` | true | Comparisons coerce it to `Long` too: **decimal conditions are wrong in metadata today** |
| `h / 2` | `0.25` (`Double`) | 0.25 exactly | `/` on non-`BigDecimal` operands is `Double` division |
| `h == 1` | `true` for 1.00 and for 1.50 | true, then false | Coerced to `Long` |
| `7 / 2`, `7 div 2` | `3.5` (`Double`) | as chosen | Whole numbers divide as `Double` |
| `7 mod 2` | `1` (`Long`) | 1 | Exact |
| `bd mod 2` (`bd` = 7.5) | `1.5` (`Double`) | 1.5 exactly | `mod` with a `BigDecimal` side is `Double` |
| `0.1 + 0.2` | `0.30000000000000004` | 0.3 | Decimal literals are `Double` |
| `status == 'Open'` (constant `open`) | `IllegalArgumentException` at run time | refused when typed | The string is coerced by `Enum.valueOf` |

**Decimal methods.** `rate` is a `Decimal5` holding 0.12345.

| Expression | EL gives |
|---|---|
| `h.add(h)`, `h.multiply(rate)`, `ten.divide(three)` | 1.00, 0.06, 3.33, each a `Decimal2` |
| `h.add(rate)` / `rate.add(h)` | 0.62 (`Decimal2`) / 0.62345 (`Decimal5`): the receiver decides the type and scale |
| `h.greaterThan(Decimal2.ZERO)` | `true` |
| `h.greaterThan(0)` | `IllegalArgumentException`: `Decimal.compareTo` takes only a `Decimal` or `BigDecimal` (141's fix) |
| `h.add(1)` | `MethodNotFoundException` |
| `Decimal2(1)` | `MethodNotFoundException`: the constructors are ambiguous for a whole number; `Decimal2('1')` and `newDecimal2(1)` work |
| `h.add(null)` / `null.add(h)` | `NullPointerException` / `null` |
| `h == h2`, both `Decimal2` | correct: two non-standard `Number`s compare by `equals`, and both have scale 2 |

## Scope

1. **The gate:**
   - tokenizer, parser and tree;
   - typer;
   - method allow-list;
   - error messages with "did you mean".
2. **New functions** on `ELFunctions`, usable in full EL too: E4's time functions, E7's collection functions, and
   `today()`, `now()` and `format(value, pattern)`.
3. **141's Java fix and 152:** `Decimal.compareTo` and its `lessThan` family accept whole numbers exactly, and doubles
   and floats through their shortest decimal.
4. **Task decimals back to Skyve types.** 3a hands EL a `BigDecimal` for a task's decimals (`TaskTypes`,
   `DataELResolver.bigDecimal`, the Decimal constructors in task mode). They become `Decimal2/5/10` again, typed by
   their declarations.
5. **Wiring.** The gate goes in front of:
   - every data-mode `evaluate`, `format` and `validate`;
   - the task mode.

   It replaces three of 3a's checks:
   - the `TaskExpressionText` lexical check;
   - the typed-placeholder validation in `TaskExpressionEvaluator`;
   - the run-time scale check (D-G).

   Typed completion from the gate replaces evaluating the penultimate expression.
6. **Constructive spatial operations** (E6), with the input limit enforced at run time.
7. **Metadata warnings** in `generateDomain` and in the startup metadata validation, with a count per rule.
8. **A scan job** that lists every stored row whose expression the gate refuses.
9. **The expression guide:**
   - its core in `describeSystem`;
   - its full lists as the resource `skyve://expressions`, and from `describeSystem` behind a flag;
   - a one-page developer document.
10. **FreeMarker member access** in templates stored in `ReportTemplate` rows.
11. **The release note** in `docs/skyve-12-changes.md`. It covers:
    - the gate;
    - decimals in user and agent expressions;
    - the `compareTo` change;
    - the metadata warnings;
    - the scan job;
    - FreeMarker.
12. **The PrimeFaces filter race in SAIL**, found at 3a's phase gate.

Not in this run, because other phases or repositories own them:
- behaviour statements stored as data: Flows, phase F2, another repository;
- agents writing tasks: 3b (saved tasks) and 3c (`draftTask`).

Metadata keeps full EL (decision 140): its warnings stay warnings.

## The language the gate accepts

A strict subset of EL 6. Every form in it parses the same in Expressly, and the corpus test checks this.

- **Literals:**
  - Allowed: strings in `'…'` or `"…"`; whole numbers; `true`, `false` and `null`.
  - Refused: decimal and exponent literals. The message gives the replacement: `Decimal2('0.1')` for `0.1`, at the
    scale of the decimal it meets.
- **Names:**
  - the context's variables:
    - `bean` in data mode;
    - a task's inputs and variables, and the agent view's map;
    - `user` and `stash` in data mode, untyped (see below);
  - enum constants by their type's simple name, as `ELExpressionEvaluator.ENUM_BEANS` already binds them;
  - `Decimal2('…')`, `Decimal5('…')` and `Decimal10('…')` with a string literal, and the `Decimal2.ZERO` family of
    constants.
- **Access:** `.name`, `['literal']`, and `[n]` on a collection with a whole-number index. Task mode keeps 3a's
  rewrite of `bean.a.b` to `bean['a.b']`.
- **Operators:**
  - arithmetic: `+ - * / div % mod`, and unary `-`;
  - comparison: `== != < > <= >= eq ne lt gt le ge`;
  - logic: `&& || ! and or not`;
  - `empty`;
  - `? :`;
  - text joining: `+=`;
  - parentheses.

  Each operator is allowed only on the types the per-type table allows it on.
- **Calls:** functions on the gate's list, in the default namespace; methods on the allow-list of their receiver's
  type.
- **Refused:**
  - `;`, `=` and `->`;
  - set, list and map literals;
  - static fields and methods other than those above;
  - class names;
  - `${` or `#{` inside an expression;
  - any method not on the list.
- **Size:** 3a's limits move into the gate: `MAX_DEPTH` nesting and the unbounded-text refusal. The run budgets, such
  as `maxStatements`, stay where they are.

## The typer

- **Bindings.** Every binding gets its Skyve attribute type from metadata, through `BindUtil.getMetaDataForBinding`.
  - Collection elements are typed by the element document.
  - Task inputs and variables are typed by their declarations.
  - The agent view's map is typed by its widgets.
  - Java generics are never consulted.
- **The declared document.** Values are typed by the document an attribute declares. An attribute that only a subtype
  has is refused, and the message names the subtype.
- **Untyped values** (`stash`, `user` attributes and application prefixes, in data mode only) may only be:
  - compared with `null`;
  - tested with `empty`;
  - joined as text.

  Arithmetic, comparison with a typed value, and method calls on them are refused, with "convert first:
  `newDecimal2FromString(stash.rate)`".
- **The result** is checked against the target where the context has one:
  - a condition must be `bool`;
  - a task `set` must be the attribute's type, with the conversions 3a's `TaskLiterals` allows;
  - a template part may be any type, and is displayed.

### Per type

| Skyve type | Value in EL | Refused | Steered to |
|---|---|---|---|
| text, memo, markup, colour, id | `String` | arithmetic | `+=` joins text; the text methods |
| integer, longInteger | `Integer`/`Long` | `/` and `div` of two whole numbers | `newDecimal2(count).divide(newDecimal2(3))`; `mod` of whole numbers is exact. Overflow wraps silently in EL. It cannot be detected without changing EL, so the guide documents it |
| decimal2, decimal5, decimal10 | `Decimal2/5/10` (141) | every operator with a decimal side, comparisons and `==`/`!=` included; decimal literals; a method whose argument has a larger scale than its receiver (`h.add(rate)` rounds `rate` silently; confirmed by Mike) | `a.add(b)`, `subtract`, `multiply`, `divide`, `negate`, `abs`, `min`, `max`; `a.greaterThan(0)`, `lessThan`, `greaterThanOrEqual`, `lessThanOrEqual`; `a.compareTo(b) == 0` for equality; a whole number as `newDecimal2(count)`; a wider value made narrower explicitly with `newDecimal2FromDecimal(rate)` |
| bool | `Boolean` | arithmetic | `and`, `or`, `not` |
| enum | the generated enum | a string that is not a constant name | "did you mean", with the constant names. Enum methods stay refused (safe-el, FOR-MIKE answer (a)) |
| date, time, dateTime, timestamp | `DateOnly`, `TimeOnly`, `DateTime`, `Timestamp` | arithmetic; `==` across two temporal types; every mutator | comparisons; the temporal methods; `today()`, `now()`, `format(value, pattern)` and E4's functions |
| association, inverseOne | bean | `==` between beans; method calls | typed access; `empty`; `bean.contact.bizId == x` |
| collection, inverseMany | list of beans | arithmetic; an index that is not a whole number | `[n]`; `empty`; E7's functions |
| content, image | content id `String` | methods; joining text | `empty` |
| geometry | JTS `Geometry` | arithmetic; `==`; mutators | the spatial methods (E5, E6) |

**Nulls.** EL gives `null` for a method called on a null receiver, and a condition reads `null` as false. A null
argument throws. The typer cannot know whether a value is null, so the messages and the guide show the guard:
`empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`.

### Functions

All of these are static methods on `ELFunctions`, in the default namespace, so they work in full EL too.

- **Time:**
  - `today()`, `now()`, `format(value, pattern)`;
  - `daysBetween`, `weeksBetween`, `monthsBetween`, `yearsBetween`, `hoursBetween` and `minutesBetween`. Each takes
    two values of the same temporal type, and returns a `Long`.
- **Collections:**
  - `size(list)`;
  - `sum(list, 'attr')`, `min(list, 'attr')` and `max(list, 'attr')`. They give the attribute's own type: a
    `Decimal2` sums with `Decimal.add`, a whole number as a `Long`. Nulls are skipped.
  - `count(list, 'condition')`.

  Each `'attr'` and `'condition'` must be a string literal. The typer checks it against the element document: a
  condition is typed as a `bool` expression with `bean` as the element. `count` always evaluates its condition in data
  mode, so a condition can never be full EL, even in metadata.
- **Existing functions the gate allows:** `newDecimal2/5/10(number)`, `newDecimal2/5/10FromString`,
  `newDecimal2/5/10FromDecimal`, and the `newDateOnly`-style constructors from `java.time` values.

### Method allow-list

Each entry gives a receiver type, a name, the argument types and a declared result type. Only pure methods are on
it. Mutators never are: `Date.setTime`, the deprecated `Date` setters, and JTS `apply`, `setSRID`, `setUserData` and
`normalize`.

- **Text:** `toUpperCase`, `toLowerCase`, `trim`, `strip`, `substring`, `length`, `isEmpty`, `isBlank`, `contains`,
  `startsWith`, `endsWith`, `indexOf`, `replace` (literal text). `repeat` is refused, because it can exhaust memory.
- **Skyve decimals:** `add`, `subtract`, `multiply`, `divide`, `negate`, `abs`, `min`, `max`, `compareTo`,
  `lessThan`, `greaterThan`, `lessThanOrEqual`, `greaterThanOrEqual`, `signum`, `scale`.
  - `pow` is refused (exponent bomb).
  - `approximately` takes a binary `double` tolerance, so it is refused in favour of `compareTo`.
  - `bigDecimalValue()` is refused in gated text. It works in full EL, so metadata can use it: `h.bigDecimalValue()`
    gives the `BigDecimal` at its scale. (It is a method, not a property: `h.bigDecimalValue` is not found.)
    - Once a value is a `BigDecimal`, EL's operators apply with their own traps:
      - `==` compares scale (`one.bigDecimalValue() == 1` is false);
      - `/` rounds to the dividend's scale (`0.50 / 3` is 0.17);
      - `mod` gives a `Double`;
      - a decimal literal is a binary fraction made exact.
    - Refusing it keeps one way to do decimal arithmetic: the methods. *Confirmed by Mike, 12 December.*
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

  They are immutable, so none of them changes the bean. Setting a `java.time` result into a Skyve temporal attribute
  converts it, as `newDateOnlyFromLocalDate` does.
- **Geometry:**
  - relations: `intersects`, `touches`, `contains`, `within`, `covers`, `coveredBy`, `crosses`, `overlaps`,
    `disjoint`, `equalsTopo`, `isWithinDistance(g, d)`;
  - checks: `isEmpty`, `isValid`, `isSimple`;
  - parts: `getCentroid`, `getEnvelope`, `getGeometryType`, `getNumPoints`, `getDimension`;
  - measures (E5): `getArea`, `getLength`, `distance`. They give a binary `double`, so they are allowed only:
    - in comparisons (`a.distance(b) lt 1000`);
    - as the argument of `newDecimal2/5/10(x)`.
  - constructive operations (E6): `buffer(d)`, `union(g)`, `intersection(g)`, `difference(g)`, `symDifference(g)`,
    `convexHull()`.
    - **The limit:** the input points (`getNumPoints()` of the receiver and the argument together) must be at most
      10,000.
    - `DataELResolver` checks it before it invokes the method. Over the limit, the expression is refused with a message
      that names the limit.
    - `buffer` keeps JTS's default segments.
- **Collections:** no methods; E7's functions instead.

### Messages

Every refusal gives:
- the position (line and column of the token);
- the type found and the type expected;
- a full replacement expression where one exists.

"Did you mean" covers attributes, enum constants, methods and functions, within an edit distance of 2. Examples:

> `bean.total * 0.1` at column 12: `*` with a `decimal2` side gives a wrong answer in EL. Write
> `bean.total.multiply(Decimal2('0.1'))`.

> `bean.amount > 0` at column 13: `>` with a `decimal2` side truncates in EL. Write `bean.amount.greaterThan(0)`.

## Implementation

### Where the gate sits

- **The package.** A new package, `org.skyve.impl.bind.gate`, in skyve-core:
  - `ExpressionTokenizer`;
  - `ExpressionParser`, and the tree records;
  - `ExpressionTyper`;
  - `MethodAllowList`;
  - `GateFunctions`, the signatures of the new `ELFunctions`;
  - `ExpressionGate`, the entry point.
- **The API.** `ExpressionGate.check(text, GateContext)` returns a `GateResult`: the result type, and the problems.
  Each problem gives the position, rule, found, expected and replacement.
- **The context.** A `GateContext` gives:
  - the customer and the document;
  - the task's declared names, or none;
  - the mode: task, data, or metadata warnings;
  - the target type, or none.
- **Data mode.**
  - These call the gate first, then today's `DataELResolver` path:
    - `ELExpressionEvaluator.evaluateData`, `formatData` and `validateData`;
    - `BindUtil.evaluateConditionData` and `validateConditionData`.
  - The resolver stays as the second layer, and enforces E6's limit.
  - At evaluation, the bean's own document types the expression. `validateData` without a document checks syntax and
    allowed forms only, as today.
  - Results are cached by text and document, in a bounded cache, so a Communication sent to thousands of contacts
    types its body once.
- **Task mode.**
  - `TaskExpressionEvaluator.typeOf` and `evaluate` call the gate with the task's names.
  - A task's decimals reach EL as `Decimal2/5/10` (scope item 4).
  - These are deleted, and their tests are replaced by gate tests:
    - `TaskExpressionText`'s lexical check;
    - the typed-placeholder evaluation;
    - the run-time scale check (D-G);
    - the `BigDecimal` typing placeholders.
- **Metadata.**
  - `LocalDesignRepository` and `ViewValidator`, where they call `ExpressionEvaluator.validate`, also run the gate in
    warnings mode, under 140's scope and E2's rules.
  - Warnings go to the generator's output and the startup validation log, and the last line is a count per rule.
  - An unknown binding is already an error there, and stays one.
- **141's fix.**
  - `Decimal.compareTo(Number)` compares:
    - a whole-number `Number` exactly, as `BigDecimal.valueOf(long)` or the `BigInteger`;
    - a `Double` as `BigDecimal.valueOf(double)`;
    - a `Float` as `new BigDecimal(Float.toString(f))`.
  - NaN and the infinities throw `IllegalArgumentException`, naming the value.
  - The four comparison methods use `compareTo`, so they follow. `equals` and `hashCode` do not change.
  - Java callers that passed a whole number or a double got an `IllegalArgumentException` before. Now they get an
    answer.
  - The comparison methods' argument is a geometry measure, a whole number or a decimal, so the gate's
    narrowing-scale rule does not apply to them.
- **Completion.**
  - In data mode, `completeWithoutPrefixOrSuffix` parses the fragment, types the receiver, and offers its attributes,
    allowed methods and functions.
  - Nothing is evaluated.

### The scan job

- `ExpressionScanJob` in skyve-ext, scheduled like `ValidateMetaDataJob`.
- It covers safe-el's rows:
  - Communication fields;
  - the Configuration emails;
  - ReportTemplate `<@format>` expressions, plus the FreeMarker check below;
  - ImportExportColumn;
  - Tag conditions.
- It writes each refused row (document, bizId, field, message, replacement) to the job log.
- It runs once at startup after an upgrade (E3), and from the Control Panel.

### FreeMarker member access in stored report templates

safe-el restricted `<@format>`'s EL in templates stored in `ReportTemplate` rows, but left FreeMarker's own
`${bean.method()}` to FreeMarker's default policy.

- **The change.** Templates from the datastore loader get their own FreeMarker `Configuration`, whose object wrapper
  has a whitelisting `MemberAccessPolicy`.
  - Allowed: property reads (getters) on Skyve beans, plus the values the gate allows: text, numbers, Skyve decimals
    and temporal types, enums, and lists.
  - Refused: every other method.
- **What stays.** `?new` stays blocked, and `?api` stays off. Project templates, which safe-el marks, keep today's
  configuration.
- **Errors.** A refused member access fails the report with FreeMarker's message, which names the member.
- **Step 0** lists the methods that shipped and Apps report templates call, so the whitelist does not break them. The
  scan job reports stored templates that use a refused member.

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
- **The fix.** The page hook records the filter text each data table request carries, from `pfAjaxSend`'s request
  data.
  - The step waits until a request carrying the wanted text has been answered, not just any request.
  - The same applies when a filter is deleted: the wanted text is then empty.
  - This is a condition wait, so it keeps the no-sleeps rule.
  - The stream checks the other typed-filter paths for the same stale request, and fixes any it finds the same way.
    These are the Vue grid's text filter and SmartClient's filter editor.
- **The red.** It must make the stale request come first every time. One way is to set the table's `cfg.filterDelay`
  to 0 with a script step, and use the held-requests calls (`AwaitHeldRequests`, `ReleaseRequests`). The old code
  must fail it, and the new code pass it.

### Streams

As in 3a:
- each stream runs in its own worktree and rsync'd Maven mirror, on Opus;
- there is one combined review per stream, and one Opus correctness review before the phase gate;
- streams touch only the files they own.

**The seam** is committed first by the orchestrator:
- the `gate` package's tree records, `GateContext` and `GateResult`;
- the `ExpressionGate` interface, with a stub that accepts everything;
- the new `ELFunctions` signatures.

| Stream | Builds | Owns |
|---|---|---|
| G1 `el-syntax` | Tokenizer, parser and tree; the corpus test against Expressly's parser (test scope); refusals of forms | `gate` tokenizer and parser classes, their tests |
| G2 `el-types` | Typer, method allow-list, the functions (`count` included), messages and "did you mean"; the per-type refusals | `gate` typer, allow-list and message classes; `ELFunctions` |
| G3 `el-decimals` | 141's `compareTo` fix and its tests; metadata warnings in `generateDomain` and startup validation; the warning counts over skyve-war and Apps | `Decimal` and its tests, `LocalDesignRepository`, `ViewValidator`, `DomainGenerator` |
| G4 `el-wiring` | The gate in data and task mode; task decimals back to Skyve types; deleting 3a's stopgaps; E6's limit in the resolver; completion; the scan job; the guide in `describeSystem` (with the flag) and the resource; the developer document and release note | `ELExpressionEvaluator`, `DataELResolver`, `TaskExpressionEvaluator`, `TaskExpressionText`, `TaskTypes`, `BindUtil`'s data-condition methods, skyve-web `TaskExpressions`, `AgentDiscovery` and the MCP resource, the scan job, the admin Control Panel action, `docs/` |
| G5 `sail-pf-filter` | The PrimeFaces filter race fix and its red; one converters suite run | skyve-sail `PrimeFacesSelenide` (the filter methods and the page hook), the Vue or SmartClient filter code if the check finds the same race, the red's SAIL fixture |
| G6 `ftl-access` | FreeMarker member access for stored templates, its reds, the scan job's FreeMarker check (handed to G4 as a method) | skyve-ext `report/freemarker` |

G5 and G6 touch nothing of the others, and start at once. G1, G2 and G3 start together on the seam. G4 starts on the
seam's stub, and takes G1 and G2 as they merge.

### Order

0. **Step 0**, by the orchestrator, before the seam. See "Facts to settle by running", 1 to 4.
1. The seam.
2. G1 to G6.
3. The phase gate, then the report to Mike. Stop.

### Gates

As in 3a, with the lighter-gates rules.

- **Stream:**
  - its tests;
  - every refusal red (the check patched out, the test failing);
  - changed lines covered;
  - ECJ 0 new;
  - Sonar 0 on changed lines;
  - one combined review.
- **Phase:**
  - the full suite;
  - the checklist;
  - reds again on the final tree;
  - the Opus correctness review, fixed;
  - the review-miner rubric, PR and code-slop reviews;
  - browser SAIL, aimed at what the run changes (Mike, 12 December):
    - **the admin suite in PrimeFaces and SmartClient.** Its members `02-contacts-communications`, `05-reports-misc`,
      `06-import-export`, `07-reports` and `08-tags-communications` drive the screens where the gate now sits in front
      of typed expressions, and where FreeMarker renders stored templates;
    - **the converters suite once**, to show G5's fix in the real suite;
    - not the kitchen-sink suites: nothing in this run changes how their views load or render;
    - not the Apps SAIL suite: it drives Apps' menus, not its stored templates. Step 0's stored-row check and the scan
      job cover Apps' risk;
  - the real-client run, with the AI benchmark below.
- **Ports:** 730 (8810) for the server and 740 (8820) for the browser legs, unless Mike says otherwise at go.

## Acceptance checklist

*All met on the final tree (1f8bc2692e). The item-by-item evidence (test, red or run for every sub-point) is
`checklist-evidence.md` in the phase gate's folder, `~/skyve-sail-work/el-gate/gates/final/`; notes on four items
follow the list.*

1. [x] Every form and type rule in "The language the gate accepts" and the per-type table has a test that refuses it,
   with its message, and a red.
2. [x] **The corpus test.**
   - Every expression the gate accepts parses in Expressly to the same tree shape. The expressions come from the tests
     and from every shipped skyve-war and Apps `{el:}`.
   - Every refused form either fails to parse in Expressly or is on the refused list.
3. [x] **Decimals.**
   - Every operator with a decimal side is refused in data and task mode, with the method replacement.
   - Each wrong answer in "What EL does today" has a test that pins the method's right answer, through a real
     `Decimal2` attribute.
   - Metadata results are unchanged: a test pins today's results.
4. [x] **`compareTo`.**
   - It and the four comparison methods answer for `Integer`, `Long`, `Short`, `Byte` and `BigInteger` exactly.
   - They answer for `Double` and `Float` through the shortest decimal: 0.10 equals `0.1` and `0.1f`.
   - NaN, positive infinity and negative infinity throw, each with a red.
5. [x] **Task decimals.**
   - Task inputs and variables reach EL as `Decimal2/5/10`.
   - 3a's claim task still makes a 22.00 claim with tax 2.00.
   - A variable set from an expression has its declared scale (gap D33).
6. [x] **Metadata warnings.** `generateDomain` prints the warnings for skyve-war's modules, with a count per rule. The run
   records the counts for skyve-war and Apps.
7. [x] **Data mode and task mode** refuse through the gate at save, at validation and at evaluation. Each of safe-el's
   inventory rows has a test.
8. [x] **3a's stopgaps are gone:** `TaskExpressionText`'s check, the typed placeholders and the run-time scale check. Every
   3a expression test still passes, or is replaced by a gate test that refuses the same text.
9. [x] **Functions.** E4's and E7's functions, `count` included, work in data mode, task mode and full EL.
   - A literal that names no attribute is refused.
   - A literal that is not a valid condition is refused.
10. [x] **Constructive spatial operations** work under the limit and are refused over it, each with a red.
11. [x] **Completion** offers typed attributes, methods and functions, and evaluates nothing.
12. [x] **The scan job** lists the refused rows of a seeded database (FreeMarker ones included), and nothing for clean
    ones.
13. [x] **The guide** appears in `describeSystem`, in full with the flag, and the resource reads back.
14. [x] **FreeMarker.**
    - A stored template that calls a refused method fails with the member's name, with a red.
    - Shipped and project templates render as before.
15. [x] **The gate's cost:** under 50 µs per check of a typical template expression. A cached check is a map lookup.
16. [x] **The developer document and the release note** are written.
17. [x] **The admin SAIL suite** is green in PrimeFaces and SmartClient, with the gate and the FreeMarker policy on.
18. [x] **The PrimeFaces filter.**
    - The red fails on the old code and passes on the new.
    - The converters suite is green in one run, with no rerun.

Notes:
- **3.** A remainder (`%`, `mod`) with a decimal side is refused with no replacement, because a decimal has no
  remainder method; today's wrong answer is pinned in metadata.
- **4.** `compareTo(null)` throws `NullPointerException`, as `Comparable` requires.
- **7.** A stored template's `<@format expression>` has no save or validation path; it is refused when the report runs
  and listed by the scan job (safe-el row 14). A Communication is checked at save with no document (syntax and forms
  only), and typed against its document at evaluation and by the scan.
- **15.** 2.4 µs per uncached check on average (5.8 µs the slowest), 0.03 µs per cached one, measured on the final
  tree under load.

## Facts to settle by running

1. **Step 0: today's decimal behaviour in metadata.** The operator probe above, with `Decimal2` through
   `BindingELResolver`, in a skyve-core test. This test becomes checklist 3's pin.
2. **Step 0: counts.** Over skyve-war and Apps, read only and nothing committed, count the metadata expressions that:
   - use an operator with a decimal side;
   - use a decimal literal;
   - divide whole numbers;
   - compare an enum with a string.

   They go in the release note.
3. **Step 0: stored rows.** Run the gate as a throwaway check over the stored expressions and report templates of a
   copy of an Apps database, if one is at hand. Otherwise, use the kitchen-sink seed data.
4. **Step 0: Expressly's grammar and FreeMarker's use.**
   - List the EL 6 productions, and mark each as in or out of the subset. The list becomes the corpus test's
     checklist.
   - List the methods that shipped and Apps report templates call (for G6).
5. **The gate's cost,** at the phase gate (checklist 15).

## AI validation plan

- **The benchmark:** about 20 plain-English requests through the real-client harness. Examples:
  - "send a reminder 3 days before the due date";
  - "tax at 10% of the total";
  - "only open claims";
  - "count the overdue lines".
- **Clients:** Claude Code headless, with `--model` set to a frontier model, to Haiku, and to older models where
  available.
- **Measures:**
  - the rate at which a first draft is accepted;
  - the fix rounds needed;
  - whether the agent read the guide (the resource, or `describeSystem` with the flag).
- **The comparison:** the gate's subset against today's data-mode EL. The question is whether the gate's messages,
  and the decimal methods, make agents right sooner.
- **Results** go in a "Results" section added at the close.

## Size

- **Main code:** about 1,100 to 1,400 lines.
  - Tokenizer: about 150.
  - Parser and tree: about 300.
  - Typer: about 350 to 450.
  - Allow-lists, functions (`count` included) and messages.
  - `compareTo` and task decimals: about 60.
  - The scan job and E6's limit: about 150.
  - FreeMarker: about 100 to 150.
- **Tests:** about the same.
- **Removed:**
  - the typed-placeholder validation and `BigDecimal` placeholders in `TaskExpressionEvaluator` and `DataELResolver`;
  - most of `TaskExpressionText` (370 lines);
  - the run-time scale check.

## Decisions made during the run

Mike's answers to the run's questions (`~/skyve-sail-work/el-gate/FOR-MIKE.md`), recorded as decisions 153 to 159 in
[plan_agent_mcp.md](plan_agent_mcp.md):

- **One registry of methods an application allows.** `org.skyve.metadata.controller.AllowedMethods.allow(Class,
  String)`, filled from a new default method `Customisations.registerAllowedMethods()`, serves both the gate (data mode)
  and FreeMarker member access in stored report templates. A registered method is typed from its generic return type;
  a task never sees one. Apps registers `timesheetLineInRange` and `toDoInRange` when it upgrades (FOR-MIKE 1 to 3).
- **Project templates reach only project templates** (FOR-MIKE 4); a stored row still replaces a project template
  looked up by name as a report, and then renders restricted.
- **The startup self-test** (FOR-MIKE 5): `ExpressionSelfTest` runs 63 behavioural probes through the server's own
  `ExpressionFactory` at startup, or once before the first gated expression if startup did not run it. On any
  disagreement it logs one error and refuses data- and task-mode text; metadata EL is unaffected. 18 to 35 ms cold on
  WildFly.
- **The scan job** is run by DevOps from the Control Panel; totals and the first refusals go to the application log,
  the details to the job log (FOR-MIKE 6). A stored Communication is typed against the document it names
  (FOR-MIKE 7).

Answered by Mike on 13 December, after the report (decisions 160 to 162 in plan_agent_mcp.md):

- **FOR-MIKE 8 (b), as built:** a task's `<where op="in">` takes several `<value expression>` or `<value>text</value>`
  children, each typed against the column; the gate still refuses list literals, and there is no list-typed input.
- **FOR-MIKE 9 (a) + (c):** a Decimal2 result keeps two places, rounded half up, so the gate's fix for
  `bean.amount * 0.1` gives cents; the expression guide says so and shows decimal5 for more places.
- **FOR-MIKE 10 (a), strict:** a called task's decimal2 input refuses a `Decimal5` even when only zeros would go, while
  `<set binding>` takes it.

Rework Mike asked for on 13 December, merged and gated. The rework's code ends at df33b6acaf: it passed the whole suite
(27,750 tests; the same concurrency test fails under heavy load only), 0 new ECJ problems, no Sonar issue on changed
lines beyond the five INFO notes, 5,123 of 5,124 changed lines covered (the WildFly runs cover the last), a red for
every new branch, and four Opus re-checks, the last two clean:

- **A refusal names each problem's rule** (decision 163): data, task and agent surfaces show `[rule] message` through
  `RefusedExpressionException.shown`, as metadata warnings do; `GateProblem.message()` is unchanged. A task problem
  has no separate rule field (one refusal can break several rules), and the resolver's second-layer refusals have no
  rule code.
- **Division by zero says what EL does:** a decimal literal EL reads as 0 (`1e-400`) is refused as "by 0" with the
  reason; a literal whose exponent or scale no decimal takes is named as that; `%` and `mod` by zero follow what EL
  computes for the whole dividend: NaN where EL takes a side as a double, a throw for whole numbers, and both where
  that cannot be told (a stash value, conditional branches that differ).
- **The stored-template scan's edge forms:** it lists `(x.get)('a.b')`, a `get` assigned to a variable first,
  `(x.m)()`, and the problems and `<@format>` expressions in a literal `?interpret` text, parsed with the output
  format bound there (read by reflection from FreeMarker's `OutputFormatBoundBuiltIn`; the check fails loudly if a
  FreeMarker upgrade removes the fields) and knowing the template's imports and get variables, tracked in text order.
  It no longer lists a `get` on an imported library, which is fine, or an interpolated key, which the run-time wrapper
  refuses. Assignments in a macro called later, in `<#if>` branches, in an included template or inside the interpreted
  text are not followed; the wrapper refuses what they hide when the report runs.

Taken by the streams within the plan (their decision logs are under `~/skyve-sail-work/el-gate/`):

- **Fixes write decimals from text:** `newDecimal2FromString('0.1')`, never `Decimal2(...)`, because Expressly throws
  when a constructor sits beside a function in one expression. In metadata that form cannot be a warning (Expressly
  fails first), so the validation error carries the gate's message and fix.
- **Limits** are public in `GateLimits`: 4,096 characters, depth 64, height 128, and a format pattern's length. The
  cache (`CachedExpressionGate`, 4,096 entries, keyed by text, mode, customer, document, names, target and the
  registry's version, off in dev mode) keeps no text over the gate's limit.
- **The resolver stays the second layer.** It refuses a run-time number beyond an int where a method narrows, a
  `replace` that would pass 1,000,000 characters, and `indent`, `formatted`, `matches`, `replaceAll`, `replaceFirst`
  and `split`.
- **Refusals added at the phase gate:** a literal zero divisor (`/`, `div`, `%`, `mod`, an exponent included), a
  negative index or substring position, and decimal text past the type's precision (20, 23 or 28 significant digits).
- **The scan reads `<@format>` from FreeMarker's own parse tree**, so comments and `noparse` are skipped and the square
  bracket syntax is plain text in a stored template.
- **A stored template's row reads its key one name at a time:** a key holding `.`, `[` or `(` is refused whether it is
  written `row['a.b']` or `row.get('a.b')`.

## EL gate AI validation results

The run was built on `el-gate` on 12 and 13 December 2026, from a6ae2b6e6c, in seven streams: G1 the tokenizer, parser
and corpus test; G2 the typer, allow-lists and functions; G3 `Decimal.compareTo` and the metadata warnings; G4 the
wiring of the data and task modes, task decimals, completion and the resolver's limits; G4b the guide, the scan job and
the documents; G5 the PrimeFaces filter race; G6 FreeMarker member access. The final code is 1f8bc2692e; the closing
commit adds only these documents. The evidence is in `~/skyve-sail-work/el-gate/gates/` (outside the repository).

### Facts settled by running

1. **Today's decimal behaviour in metadata** is pinned by `MetadataDecimalBehaviourTest` with real `Decimal2` values:
   `bean.amount * 0.1` on 49.95 gives 4.995000000000001, `* 1.15` on 109.99 gives 126.49999999999999, `bd mod 2` gives a
   `Double`. The same binary fractions appeared in the benchmark's base runs.
2. **Counts** over skyve-war (492 expression parts) and Apps (5): one operator with a decimal side (the kitchen-sink
   task `NewAgentFixture`, now `tax.lessThan(0)`), and no decimal literal, whole-number division or enum compared with
   a string. `generateDomain` gives no warning over the four customers' 697 places, nor over Apps' 4.
3. **Stored rows.** The Apps database copy holds no stored `{el:}` or `{rtel:}`. Run through the real gate and the
   FreeMarker check at the phase gate, it refuses only the three report templates calling `timesheetLineInRange` and
   `toDoInRange`, which Apps registers when it upgrades.
4. **Expressly's grammar** is listed production by production, in or out of the subset; the corpus test checks every
   accepted expression parses in Expressly to the same tree, over the tests' expressions, skyve-war's 492 parts and
   (as a throwaway, never committed) Apps' 5, with 0 differences, and 30,000 fuzzed expressions in the suite.
5. **The gate's cost**: 2.4 µs per uncached check on average, 5.8 µs the slowest typical expression, 0.03 µs per cached
   check (one synchronized map lookup), about 15 ms for the first check in a fresh JVM. Measured on the final tree at a
   load average near 40, so an upper bound.

### The phase gate

- **Reviews.** The Opus correctness review (with probes) and the review-miner rubric, pr-review and code-slop reviews.
  Four fix rounds followed, each closed by an Opus re-check (three re-checks; the last round's is the third). Among the
  fixes: an unbounded `String.replace`, over-long text in the cache, FreeMarker bracket and `get` keys, parenthesised
  task chains, decimal precision, a self-test race, and a missed refusal of `7 / 0e99999999999` found while covering the
  last lines. Six nits are left, each in the report (message wording, and three edge forms the scan does not list but
  the report refuses when it runs).
- **Full suite** on the final code: 27,739 tests, no failure but `DocumentNumberConcurrencyH2Test`, whose connection
  pool runs out under heavy load (6 of 6 green alone; no code of this run touches it). Two test-isolation leaks found
  on the way (`WebUtilH2Test` committing a configuration row; a scan test counting it) were fixed.
- **ECJ** 0 new problems against the base. **Sonar**: no issue on changed lines but five INFO notes asking for
  `java.time` in code that takes Skyve's own date types.
- **Coverage**: 5,000 of 5,001 changed executable lines; the one left is the startup self-test call in
  `SkyveContextListener`, which the WildFly runs show in the server log.
- **Reds on the final tree** (each refusal's check patched out, its test seen to fail): G1 32/32, G2 87/87 plus the
  guard a GREEN-WRONG showed untested (now covered), G3 36/36, G4 95/95, G4b 66/66, G5 2/2 (one in a browser), G6
  26/26; reds re-aimed where code had moved are listed in each stream's summary.
- **Browser SAIL** on a deployed server: the admin suite in PrimeFaces and SmartClient, the converters suite once with
  no rerun, and the filter race red (failing on the old code at steps 8 and 16, green on the new). No EL gate warning
  or refusal appeared in the server log.
- **Real clients with writes** (WildFly, H2, access control on): `describeSystem` carries the guide and its lists with
  the flag; `skyve://expressions` reads back in TS SDK v2 (after a fix: `resources/read` lacked `ttlMs` and
  `cacheScope`), sdk 1.x and the Inspector `--strict` (0 errors, the same 21 warnings as 3a). A refused write came back
  with its line, column and fix, and the fix saved. MakeClaim claimed 22.00 with tax 2.00; NewAgentFixture ran. Claude
  Code, given plain words, read the guide and wrote `bean.amount.multiply(newDecimal2FromString('0.1'))` first time.
  Every token was revoked and the 401 proven.

### The benchmark

Twenty plain-English requests for an export column's expression (admin `ImportExportColumn.bindingExpression`, read
back from the exported sheet and compared exactly), each run headless through Claude Code against the base
(a6ae2b6e6c, today's data-mode EL) and the final tree, with four models. A run is right when every exported row is.

| Model | Right, base | Right, gate | First draft accepted, base / gate | Saved but failed at export, base / gate | Read the guide (gate) |
|---|---|---|---|---|---|
| Opus 5.5 | 9 | 16 (19) | 15 / 18 | 6 / 0 | 14 |
| Sonnet 5.5 | 7 | 16 (18) | 15 / 16 | 6 / 0 | 19 |
| Haiku 5.5 | 0 | 12 (15) | 4 / 12 | 0 / 1 | 11 |
| Haiku 4.5 | 0 | 0 (0) | 10 / 17 | 0 / 1 | 1 |
| All, of 80 | 16 | 44 (52) | 44 / 63 | 12 / 2 | 45 |

- The figure in brackets scores the three tax requests at the amount's own scale (FOR-MIKE 9): the gate's fix gives
  cents, where the strict scoring expected 4.995.
- Fix rounds per run fell from 0.49 to 0.21; runs that gave up from 18 to 5. 35 of the 45 runs that read the guide
  were right, against 9 of the 35 that did not.
- On the base, 12 runs passed save and then raised at export (`bigDecimalValue`, `setScale`, `String.format`,
  statics). On the gate, 2.
- Haiku 4.5 wrote text without `{el:}` in most runs, which an export column takes as a constant.
- Thirteen gate runs met the server's rate limit of 120 requests a minute (four lanes under one user) and were run
  again one at a time; the originals are kept and not scored. The two legs cost about 10 and 12 US dollars.

### Not verified

- The self-test's lazy path on a real server (startup always ran it); it is unit-tested.
- A stored-template row-key refusal on a deployed server (unit and H2 tests only).
- The size estimate: main code came to about 8,700 lines without comments or blanks (the plan said 1,100 to 1,400),
  because decision 151 built everything and the typer alone is 2,900 lines with its messages and fixes.
