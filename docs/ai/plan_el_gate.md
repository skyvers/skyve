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
- Nothing is built until Mike says go.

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

1. Every form and type rule in "The language the gate accepts" and the per-type table has a test that refuses it,
   with its message, and a red.
2. **The corpus test.**
   - Every expression the gate accepts parses in Expressly to the same tree shape. The expressions come from the tests
     and from every shipped skyve-war and Apps `{el:}`.
   - Every refused form either fails to parse in Expressly or is on the refused list.
3. **Decimals.**
   - Every operator with a decimal side is refused in data and task mode, with the method replacement.
   - Each wrong answer in "What EL does today" has a test that pins the method's right answer, through a real
     `Decimal2` attribute.
   - Metadata results are unchanged: a test pins today's results.
4. **`compareTo`.**
   - It and the four comparison methods answer for `Integer`, `Long`, `Short`, `Byte` and `BigInteger` exactly.
   - They answer for `Double` and `Float` through the shortest decimal: 0.10 equals `0.1` and `0.1f`.
   - NaN, positive infinity and negative infinity throw, each with a red.
5. **Task decimals.**
   - Task inputs and variables reach EL as `Decimal2/5/10`.
   - 3a's claim task still makes a 22.00 claim with tax 2.00.
   - A variable set from an expression has its declared scale (gap D33).
6. **Metadata warnings.** `generateDomain` prints the warnings for skyve-war's modules, with a count per rule. The run
   records the counts for skyve-war and Apps.
7. **Data mode and task mode** refuse through the gate at save, at validation and at evaluation. Each of safe-el's
   inventory rows has a test.
8. **3a's stopgaps are gone:** `TaskExpressionText`'s check, the typed placeholders and the run-time scale check. Every
   3a expression test still passes, or is replaced by a gate test that refuses the same text.
9. **Functions.** E4's and E7's functions, `count` included, work in data mode, task mode and full EL.
   - A literal that names no attribute is refused.
   - A literal that is not a valid condition is refused.
10. **Constructive spatial operations** work under the limit and are refused over it, each with a red.
11. **Completion** offers typed attributes, methods and functions, and evaluates nothing.
12. **The scan job** lists the refused rows of a seeded database (FreeMarker ones included), and nothing for clean
    ones.
13. **The guide** appears in `describeSystem`, in full with the flag, and the resource reads back.
14. **FreeMarker.**
    - A stored template that calls a refused method fails with the member's name, with a red.
    - Shipped and project templates render as before.
15. **The gate's cost:** under 50 µs per check of a typical template expression. A cached check is a map lookup.
16. **The developer document and the release note** are written.
17. **The admin SAIL suite** is green in PrimeFaces and SmartClient, with the gate and the FreeMarker policy on.
18. **The PrimeFaces filter.**
    - The red fails on the old code and passes on the new.
    - The converters suite is green in one run, with no rerun.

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
