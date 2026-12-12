# The Expression Gate

Some expressions are typed by people and agents rather than developers: an agent task's expressions, and the
`{el:...}` and `{rtel:...}` parts of text that users save (communications, the password reset email, stored report
templates, export columns and tag conditions). Skyve checks these with the expression gate before EL runs them. The
gate accepts a strict subset of EL, typed from the metadata, and hands what it accepts to EL unchanged, so an accepted
expression means exactly what it means in EL. A refused one gets a message that says where the problem is, what was
found, what was expected, and how to write it instead.

Metadata (documents, views, module and customer XML, Java, and the report template files in your project) keeps full
EL. The gate reads it too, in `generateDomain` and the startup metadata validation, and reports only the forms that
give a wrong answer, as warnings.

## Where it sits

The gate is `org.skyve.impl.bind.gate.ExpressionGate` in skyve-core. `ExpressionGate.get().check(text, context)`
returns a `GateResult`: the expression's type, and its `GateProblem`s. The `GateContext` says how to check:

| Mode | Made by | Used for | Refusals are |
|---|---|---|---|
| task | `GateContext.task(customer, names, target)` | an agent task's expressions; `bean` is the view's fields | errors |
| data | `GateContext.data(customer, document, target)` | `ExpressionEvaluator.evaluateData`, `formatData` and `validateData`, `BindUtil.evaluateConditionData` | errors |
| metadata | `GateContext.metadata(customer, document, target)` | `generateDomain` and the startup validation | warnings, wrong-answer rules only |

The target is the type the result must have: `GateType.BOOLEAN` for a condition, the attribute's type for a task's
`set`, or none for a template part, which is displayed. The data-mode resolver (`DataELResolver`) stays behind the gate
as a second layer: it refuses `repeat`, `indent`, `formatted`, `matches`, `replaceAll`, `replaceFirst` and `split` on
text, and a `replace` whose result would be more than 1,000,000 characters. The EL self-test (`ExpressionSelfTest`)
runs at startup, or else once before the first gated expression; when it fails, every expression from data or a task
is refused when it runs.

## What it accepts

- **Literals:** `'text'` or `"text"`, whole numbers, `true`, `false`, `null`. Decimal literals are refused: write
  `newDecimal2FromString('0.1')` (or `newDecimal5FromString`, `newDecimal10FromString`). `Decimal2('0.1')` works only
  in an expression that calls no function: Expressly loses the constructor when an expression also calls a function,
  and throws, so the gate refuses it there (`constructorWithFunction`) in data and task mode. In metadata the
  validation runs the expression and fails with EL's error, to which it adds the gate's message and fix.
- **Names:** `bean`, a task's inputs and variables, enumeration constants as `Type.constant`, and the `Decimal2.ZERO`
  family. In data mode `user` and `stash` are untyped: compare them with `null`, test them with `empty`, or join them
  as text.
- **Access:** `a.b`, `a['b']`, and `list[0]` with a whole number.
- **Operators:** `+ - * / div % mod`, `== != < > <= >=` (and `eq ne lt gt le ge`), `&& || !` (and `and or not`),
  `empty`, `? :`, `+=` to join text, and parentheses, each only on the types it gives the right answer for.
- **Calls:** the functions in `ELFunctions` that the gate lists, and the methods on the allow-list of their receiver's
  type, plus the methods the application allows (below).
- **Refused:** `;`, `=`, `->`, set, list and map literals, class names, static members other than the `Decimal` ones,
  any other method, and `${` or `#{` inside an expression; a literal `0` on the right of `/`, `div`, `%` or `mod`, a
  negative literal index or `substring` position, and decimal text with more significant digits than its type keeps
  (20, 23 and 28 for `Decimal2`, `Decimal5` and `Decimal10`).
- **Limits:** at most 4096 characters, 64 levels of nesting, and a tree 128 nodes high, which a chain of about as many
  operators reaches (`a + a + ... + a`). `GateLimits` gives them to code that describes them.

**Decimals** stay `Decimal2`, `Decimal5` and `Decimal10`. EL's operators truncate them, so every operator with a
decimal side is refused, comparisons included, with the method to use in its place, as Java code writes it:
`a.add(b)`, `subtract`, `multiply`, `divide`, `negate`, `abs`, `min`, `max`; `a.greaterThan(0)`, `lessThan`,
`greaterThanOrEqual`, `lessThanOrEqual`; `a.compareTo(b) == 0` for equality. The receiver decides the result's type
and scale, rounding half up, and an argument with more places than its receiver is refused: narrow it first with
`newDecimal2FromDecimal(rate)`. `/` and `div` of two whole numbers are refused too:
`newDecimal2(quantity).divide(newDecimal2(3))`. A decimal passed where a whole number is taken loses its places, so
that is refused too (`lossyArgument`). A `Decimal2` result keeps two places, rounded half up:
`bean.amount.multiply(newDecimal2FromString('0.1'))` is 5.00 when the amount is 49.95. To keep more, work in
`Decimal5`: `newDecimal5FromDecimal(bean.amount).multiply(newDecimal5FromString('0.1'))` is 4.99500.

**Formats.** `format(value, pattern)` takes a pattern of at most 100 characters that suits the value's type: a number
pattern for a number, which may carry text (`'#,##0.00 kg'`), and a date pattern for a date, which must also suit the
years 1 and 10000 (so `'ppppyyyy'` is refused).

**Enumerations.** In a task an enumeration is its code, so `bean.contactType == 'Person'` compares it with the code.
In stored text and metadata it is the enumeration, which EL compares with a constant's name, `bean.contactType ==
'person'`; a string that is not a constant's name is refused, with the names it has.

**Nulls.** A decimal's methods give null when the decimal they are called on is null, and throw when an argument is
null; EL's own arithmetic takes null as 0 and its comparisons give false, and a condition reads null as false. So
guard an argument:
`empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`.

## Allowing an application's methods

Text that users or agents write may read the properties of Skyve beans and call nothing else that is not on the
gate's list. An application that needs one of its own methods allows it in its `Customisations`, which Skyve calls
once at startup, after `registerCustomExpressions()`:

```java
@Override
public void registerAllowedMethods() {
	AllowedMethods.allow(CustomerAgreementExtension.class, "timesheetLineInRange");
}
```

`org.skyve.metadata.controller.AllowedMethods` is one list for both stored report templates (FreeMarker) and the
expressions the gate checks. A method allowed on a class is allowed on its subclasses too, with any arguments the text
can make, so **allow only methods that read**. Nothing stored adds to the list: it is code, read at startup. `allow`
fails for a name the class has no public, non-static method of.

## Stored report templates

A FreeMarker template stored in `admin.ReportTemplate` reads the properties of Skyve beans, SQL and class dataset
rows, and the values FreeMarker's built-ins read, and calls no other Java method unless the application allows it as
above. `?new` stays blocked and `?api` is off. The `expression` of a `<@format>` directive in it is a message of
`{...}` parts like any other stored text. Project templates are not affected.

## The scan job

`ExpressionScanJob` (`jExpressionScan` in the admin module) lists the stored rows the gate refuses, in its job log:
for each refused part the document, bizId, field and the part, then for each problem the line and column in the
expression, the rule, the gate's message and its replacement. A row with nothing refused writes nothing; the log ends
with the rows scanned of each document and the number refused. Nothing is changed.

- The job log shows stored text, so it is bounded: a part is echoed once, cut to 200 characters around its first
  problem, with control and line characters written as `<U+XXXX>`, and after 1,000 refusals the rest are only counted.
  The rows are iterated, not loaded, so memory holds one row at a time.
- The job log is read in Admin, Jobs, which only the JobMaintainer role has. So the totals and the log's first 20 lines
  also go to the server log, at WARN when a row is refused and at INFO when none is.
- When the EL implementation failed Skyve's expression self-test at startup, both logs end by saying that every
  expression from data is refused when it runs, whatever the scan found, and the server log's line is a WARN.
- A row whose module or document name is empty names no document, as the evaluator reads such a bean, so its
  expressions are checked untyped.
- It reads every row of the customer, whoever runs it.
- It runs from the Control Panel's Design tab ("Scan Expressions", DevOps), from a job schedule, and once at startup
  after an upgrade: each run's display name ends with `(Skyve <version>)`, and at startup each customer with no
  complete run of the running version in `admin.Job` is scanned, as a super user named `expressionScan`. A new
  installation scans once too. Deleting the job history makes the next startup scan again. Only an instance that runs
  jobs (`skyve.json` `environment.jobScheduler`) scans at startup; another logs at INFO that it did not.
- Communications are typed against the document each names, the password reset email against `admin.User`, export
  columns against their import's document, and tag conditions as conditions against the tag action's document.
  `<@format>` expressions are checked untyped, as a template's beans are known only when it runs, and each stored
  template's Java member accesses are checked without rendering it (`FreemarkerReportUtil.refusedMembers`). Both are
  read from the tree FreeMarker's parser builds (`FreemarkerReportUtil.formatExpressions`), so a directive in a comment
  or in `#noparse`, or in square brackets, which the stored configuration reads as text, is not checked. The text a
  `?interpret` runs is checked the same way when it is a string literal without interpolations; other `?interpret`
  text, `?eval` and a key made by an expression (`row.get("${a.b}")`) are checked when the report runs.

## The guide for agents

An agent learns the language from `describeSystem`, whose answer has `expressions`, the guide's core (the subset,
decimals by their methods with two of the gate's own messages, enumerations, the functions, nulls, the limits). With
`expressionLists: true` it also answers `expressionLists`: each function with its signatures, the methods allowed on
each type, the methods the application allows, and the refused forms, each saying whether it is checked in a task or
in stored text, with the gate's messages and replacements. The MCP resource
`skyve://expressions` (`resources/list`, `resources/read`, Markdown) gives the core and the lists together, to any
request with a good token.

Every list is generated from the gate (`ExpressionGate.functions()`, `members(...)`, and `check` of an example of each
refused form), the signatures from `ELFunctions`, and the allowed methods from `AllowedMethods.allowedMethodNames()`;
the core's limits come from `GateLimits`. An example of a refused form that the gate accepts, in the lists or in the
core, fails the guide loudly, and tests check that every decimal method and function the core's prose names is on the
gate's lists, and that the forms the core teaches give the right answers. The refused forms show an example of each
metadata warning's rule, a list literal, a method off the list and arithmetic on an untyped `stash` value.
`ExpressionGuide` in skyve-web builds it.

## Reading a refusal

A `GateProblem` gives the offset and length of the span, its line and column (from 1), the `rule` (the codes are in
`GateRules`), what was `found` and `expected`, a `replacement` for the span where one fix applies, and the whole
`message` for a person. A refusal by the gate (`RefusedExpressionException`) gives each problem as `[rule] message`, the
rule in brackets before it, as the metadata warnings do: `Expression bean.amount * 0.1 is refused in text from data:
[decimalOperator] At line 1, column 13: ...`. A refusal by the resolver when the expression runs has no rule: it says
what the expression uses (`... is refused in text from data: it uses ...`). Metadata reports the wrong-answer rules
(`GateRules.WRONG_ANSWER`: an operator on a decimal, a decimal literal, a division of whole numbers, an enumeration
compared with a string that is not one of its constants, a decimal argument with more places than its receiver, and an
argument converted with a loss). `GateRules.METADATA_WARNINGS` also holds the rule for a form that always fails
(`ALWAYS_FAILS`: a `Decimal` constructor beside a function call), which a warning reaches only if the metadata
validation stops running the expressions it validates: today the validation fails on it first, with the gate's message
and fix added.
`generateDomain` prints the warnings on standard output; at startup and on a dev-mode reload they go to the server
log, at WARN, with the count line at INFO.
