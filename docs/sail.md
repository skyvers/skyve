# SAIL Browser Testing

SAIL (Skyve Application Integration Language) is an XML language for scripting
what a user does in a Skyve application: sign in, open menus and views, enter
data, press actions, and assert what the application shows. A SAIL script is
renderer-neutral. Its steps name bindings, actions and menu items from the
application's metadata, not HTML ids or CSS selectors.

The interpreted executors run a script in a real browser through Selenide,
against a running Skyve server. One executor drives PrimeFaces (PF) and one
drives SmartClient (SC). This guide covers writing scripts, scenarios and
suites, the complete op-code set and how each renderer supports it, adding
SAIL to an application, running the tests and configuring a run, load
testing, recording, Java tests from the Control Panel, and adding an op-code.

Where to start:

| You are | Read |
|---|---|
| A business analyst or tester who records and runs scripts, without writing Java | [For BAs and testers](#for-bas-and-testers) |
| A build or pipeline engineer who runs SAIL in CI | [For CI](#for-ci) |
| A developer writing SAIL ITs or changing the harness | [How the Interpreted Executors Work](#how-the-interpreted-executors-work), [Writing Scripts](#writing-scripts), [Settings](#settings) |
| A developer writing a load or performance test | [Load Testing](#load-testing) |
| A DevOps user generating a Java test in the Control Panel | [Java Tests from the Control Panel](#java-tests-from-the-control-panel) |
| Anyone looking for a working example of a feature | [Examples](#examples) |

```xml
<automation uxui="tablet" userAgentType="tablet" testStrategy="Assert"
			xmlns="http://www.skyve.org/xml/sail">
	<before>
		<login user="admin" password="{var:password}" />
		<testSuccess />
	</before>
	<interaction name="Contacts: create and find">
		<method>
			<navigateMenu module="admin" item="Contacts" />
			<listGridNew module="admin" document="Contact" />
			<dataEnter binding="name" value="SAIL contact {run}" />
			<save />
			<ok />
			<testGridRows module="admin" document="Contact" rowContaining="SAIL contact {run}" minRows="1" maxRows="1" />
		</method>
	</interaction>
	<after>
		<logout />
	</after>
</automation>
```

The run supplies `{var:password}` (`-Dsail.var.password` or
`SAIL_VAR_PASSWORD`; see [The run token and variables](#the-run-token-and-variables)),
so no password is written in the script. Skyve's own shipped scripts sign in
with the bootstrap user's test login, `admin`/`admin`, as a disposable test
server has it ([A disposable server](#a-disposable-server)).

The schema is `skyve-war/src/main/java/schemas/sail.xsd`, with an identical copy
in `skyve-core/src/test/resources/schemas/sail.xsd`. Both executors implement
the whole language. A step that a renderer has no UI for fails with a reason;
the PF and SC columns of the [op-code reference](#op-code-reference) say which.
Code that implements `Executor` must be updated for Skyve 10; see
[Upgrading](#upgrading).

## For BAs and testers

This section is for someone who records what a user does in the application,
turns it into a test, and runs it against a test server, without writing Java.
A developer sets the tools up once; after that, a run is one command.

### What you need

From a developer:

- **A disposable test server**: a Skyve server whose data can be thrown away,
  because SAIL tests save and delete records (see
  [A disposable server](#a-disposable-server)). You need its address, for
  example `http://test-server:8180/skyve/`, and a user and password to sign in
  with. Never use a live or shared server.
- **For recording:** the server needs `"recording": true` in the `sail`
  section of its `skyve.json`, and your user needs the `admin.SAILRecorder`
  role (see [The gate](#the-gate)).
- **A checkout of the application the test server runs, at the same
  version**, with the generic runner (`sail.SailRunIT`) and the `sail` Maven
  profile in it. Skyve's own repository has both; an application built on
  Skyve has them only if a developer has added them
  ([Adding SAIL to an Application](#adding-sail-to-an-application)). The
  version matters because the test run builds each view from the checkout's
  own copy of the application's metadata, to find the fields and buttons in
  the page ([Metadata in the test JVM](#metadata-in-the-test-jvm)): a
  checkout of another version builds other views, and steps fail on fields
  the server does not show.
- **Upload files:** a recorded upload names a file such as
  `sail/files/invoice.pdf`. A developer puts that file in
  `skyve-war/src/test/resources/sail/files/`.

On your own machine, installed by you or by whoever looks after your machine
(the developer can say which versions):

- a JDK, version 17 or later;
- Maven (the `mvn` command);
- Google Chrome. SAIL runs it headless, so no window opens; add
  `-Dsail.headless=false` to a command to watch it.
- Network access to the Maven repositories the build uses: the first run
  downloads the dependencies and builds the application, which takes several
  minutes. Later runs are quicker.

### 1. Record a script

In the test server, open **DevOps / Control Panel**, select the **SAIL** tab,
press **Start**, use the application, then press **Stop** and **Download**.
You get a file named like `sail-recording-20261117-1015.xml`. Add checks while
you record with the panel's **Check** button. [Recording](#recording) describes
the panel and what it writes.

Record one journey per script: a script that makes a record and then finds
it is one recording.

### 2. Save it

Keep your scripts and your settings in a folder of your own, for example:

```text
~/sail-tests/
  sail.properties              your settings (step 5); never commit or share it
  contacts.suite.xml           which scripts to run, in order (step 3)
  recordings/
    contacts.xml               a downloaded recording, renamed
    data-groups.xml
```

Rename each recording to say what it does. Before you rely on it, open it in a
text editor and follow [From a recording to a test](#from-a-recording-to-a-test):
put `{run}` into values that must be unique, so it can run again; deal with
each `unmapped` and `unconfirmed` comment, by writing the step by hand in SAIL
XML (the [Op-code Reference](#op-code-reference) lists every step) or by
removing it; and remove real people's data.

Leave `password="{var:password}"` as it is. A password is never written in a
script; the run supplies it (step 5).

### 3. Put it in a suite

A suite file lists the scripts to run:

```xml
<suite xmlns="http://www.skyve.org/xml/sail">
	<member file="recordings/contacts.xml"/>
	<member file="recordings/data-groups.xml"/>
</suite>
```

- `file` is relative to the suite file's folder, with `/` between folders.
- Members run in order, and each runs on its own: it signs in for itself, and
  has its own `{run}` value, so a member cannot find what another member made.
  A member that fails does not stop the others.
- A journey whose parts must share data, such as a record made in one
  renderer and found in the other, is one recording, or one `<scenario>` file
  that holds its scripts' `<automation>` elements in order. The automations of
  a scenario share one `{run}` value and the values they capture
  ([Scenarios](#scenarios)):

  ```xml
  <scenario xmlns="http://www.skyve.org/xml/sail">
  	<automation uxui="tablet" userAgentType="tablet">
  		<!-- the first recording's <before>, interactions and <after> -->
  	</automation>
  	<automation uxui="desktop" userAgentType="desktop">
  		<!-- the second recording's -->
  	</automation>
  </scenario>
  ```

  Paste each recording's `<automation>` element, with its contents, in place
  of one of these, and make the scenario file a member of the suite.
- Only where one member really needs another to have passed, say so with
  `requires`, naming an earlier member's `file`. For example, a member that
  signs in as a user whom an earlier member creates with a fixed name (no
  `{run}`):
  `<member file="recordings/clerk-work.xml" requires="recordings/make-clerk.xml"/>`.
  If the required member fails, this one is skipped, and the summary says why.
  Most members need no `requires`.
- A recording's header comment lists the recording user's roles as
  `viewRoles("clerk", "admin.BasicUser", ...)`. If that user is not an
  administrator, copy the roles into the suite, before the members:

  ```xml
  <viewRoles user="clerk">
  	<role>admin.BasicUser</role>
  </viewRoles>
  ```

  This is not needed when the test server has recording on: the harness then
  asks the server for the user's roles ([The test user](#the-test-user)).

You can also run a single script without a suite. [Suites](#suites) describes
everything a suite file can say.

### 4. Run it

From the folder of the checkout:

```bash
mvn -pl skyve-war -am verify -Psail \
	-Dit.test=SailRunIT -Dfailsafe.failIfNoSpecifiedTests=false \
	-Dsail.baseUrl=http://test-server:8180/skyve/ \
	-Dsail.run=$HOME/sail-tests/contacts.suite.xml
```

- `-Psail` turns on the SAIL profile; `-Dit.test=SailRunIT` and
  `-Dfailsafe.failIfNoSpecifiedTests=false` run only the generic runner.
  Without them, the profile runs every SAIL test in the checkout but the load
  tests, the admin suite included, which backs up, truncates and restores the
  server's data.
- `sail.run` names what to run, comma separated. Each entry is a suite, a
  `<scenario>` or a single script. Give a full path: a relative path is taken
  from the `skyve-war` folder. An entry can also be a script that Skyve ships,
  such as `sail/kitchenSink/kitchensink.suite.xml`.
- Maven builds the modules first, then runs the scripts.

The output is long. Search it for `SAIL suite` to find each suite's summary,
such as
`SAIL suite /Users/you/sail-tests/contacts.suite.xml: 2 passed, 0 failed, 0 skipped`.
When something fails, the summary lists each failed member with the
interaction, the step and the reason, and the build ends with
`BUILD FAILURE`. With no `sail.run`, the runner is skipped
(`Tests run: 1, ... Skipped: 1`) and the build still ends with
`BUILD SUCCESS`: check that the summary is there.

### 5. Passwords and settings

The run supplies `{var:password}` from the setting `sail.var.password`. Any
`{var:name}` that no step captures is supplied the same way, by
`sail.var.<name>`. Never write a password into a script or a suite file.

Put the options you always use in your own properties file, and name it in
the environment before you run:

```properties
sail.baseUrl=http://test-server:8180/skyve/
sail.run=/Users/you/sail-tests/contacts.suite.xml
sail.evidence=all
```

Once, make the file readable only by you:

```bash
chmod 600 ~/sail-tests/sail.properties
```

In each new terminal, first name the file and give the password. `read` asks
for the password without showing it, so it is not left in your shell's
history. In zsh (the macOS default):

```bash
export SAIL_PROPERTIES=$HOME/sail-tests/sail.properties
read -rs '?Password: ' SAIL_VAR_PASSWORD; export SAIL_VAR_PASSWORD
```

or in bash:

```bash
export SAIL_PROPERTIES=$HOME/sail-tests/sail.properties
read -rsp 'Password: ' SAIL_VAR_PASSWORD; export SAIL_VAR_PASSWORD
```

The command is then always the same:

```bash
mvn -pl skyve-war -am verify -Psail -Dit.test=SailRunIT -Dfailsafe.failIfNoSpecifiedTests=false
```

- A file is read only when it is named, by `SAIL_PROPERTIES` or
  `-Dsail.properties=$HOME/sail-tests/sail.properties`, or when it is
  `~/.skyve/sail.properties`, which is read when no file is named. Do not put
  a base URL in `~/.skyve/sail.properties`: it applies to every SAIL run on
  your machine, the destructive admin suite included.
- If you keep the password in the file (`sail.var.password=...`) instead, the
  `chmod 600` matters, and never commit the file or put it in a shared
  folder.
- An option on the command line (`-Dsail....`) or an environment variable beats
  the file, for that run.
- A key the file does not know fails the run, as it is most likely a typing
  error. Write paths with `/`: in a properties file, `\` starts an escape.
- Each script prints a `SAIL settings:` line as it starts, with every setting
  that is not a default and where it came from, and passwords as `********`.
  Check it when an option seems to have no effect.

[Settings](#settings) lists every setting.

### 6. See every failure

By default a script stops at its first failed check (the strategy `Assert`).
To see every failure in one run, add `-Dsail.testStrategy=Verify`: each failed
check is recorded and the run carries on, and the script fails at the end
listing them all. A step that cannot be done at all (a missing field, say)
ends its interaction, and the run goes on with the next one.

A suite's set-up and restore members, and members marked
`lockTestStrategy="true"`, ignore the option and keep their own strategy. The
summary says so, for example
`override Verify from -Dsail.testStrategy not applied to 00-backup.xml: locked (set-up)`.
A set-up that carried on after a failure would let the suite change data it
could not put back, and a restore that failed must stop.

### 7. Run only some members

`-Dsail.suite.only=recordings/data` runs only the members whose file starts
with that text. A member's file name works too: `-Dsail.suite.only=data-g`.
Give several, comma separated. The members they require run as well, and the
output lists them. A suite's set-up and restore members always run. A choice
that matches no member fails, listing the members. The option applies to every
suite the run names.

### 8. Read the evidence

`-Dsail.evidence=all` (or `sail.evidence=all` in the properties file) keeps
screenshots of every step, a video of each script and the failures, under the
`skyve-war` folder of the checkout:

```text
skyve-war/target/sail/
  index.html                        every run, newest first: open this in a browser
  failures/                         a screenshot (.png) and page (.html) for each failure
    recordings-contacts.xml-mwk2437ma-01-Contacts_create-step04.png
  media/
    runs-order.js                   the runs in the list's order, for each run's previous and next run buttons
    20261117-101500-123-SailRunIT.run-recordings-contacts.xml/
      index.html                    the film strip: each step, how it went, its screenshot
      player.html                   the video, captioned with the step that was running
      run.json                      the run's title, outcome and timing, for the list of runs
```

- The list of runs shows each session (one `mvn` run) newest first, and its
  runs in the order they ran: a suite's runs under a heading for the suite,
  and under it each member file's name, with a scenario's legs grouped
  together. Each run is named by its first
  interaction, with its outcome, steps and time. "Failed only" and a filter
  box narrow it.
- The film strip highlights failed steps, and a link jumps to the first one.
- The film strip and the video player have ‹ Run and Run › buttons that open
  the previous and next run in the list's order, on from one session to the
  next as the list reads (its video from the video player, its film strip from
  the film strip, or its other page when it has only one), and show the run's
  place in its session as the list's # column numbers it, such as "Run 3 of
  12". They come from `runs-order.js`, which is rewritten with the list; a run
  page from before it shows no buttons.
- A script's [descriptions](#descriptions) tell the story of the run: the
  list of runs shows the suite's under the suite, the scenario's under the
  scenario and the automation's under each run; the film strip shows the
  suite's, the scenario's and the automation's above the steps, and each
  interaction's under its name.
- The video player has play, pause, previous and next step, a speed control
  and a list of the steps, in words, to jump to.
- The other values are `failures` (failures only), `snapshots` (failures and
  step screenshots), `video` (failures and video) and `none`. A suite file can
  ask for evidence itself, with `evidence="failures"`; the option replaces
  that request.
- `-Dsail.keepMedia=failed` deletes the screenshots and video of each member
  that passed, so only the failures' remain.
- Failure files from earlier runs stay until you delete them: delete
  `skyve-war/target/sail` before a run to see only that run's.
- A failure file's name starts with the suite member and the run's token, then
  the failure's number in that script, the interaction and the step, so no run
  overwrites another's.
- The pages show a sign in's password as `********`. Everything else the
  browser showed is in the screenshots and video, so keep them out of shared
  places when the test server holds real data.

### 9. Run it as a load test

The same command runs a script or a suite as many users at once when you add
`-Dsail.load.users`: each virtual user has its own browser and runs the
entries again and again. With `SAIL_PROPERTIES` naming your file from step 5
(for the base URL and `sail.run`):

```bash
mvn -pl skyve-war -am verify -Psail -Dit.test=SailRunIT -Dfailsafe.failIfNoSpecifiedTests=false \
	-Dsail.load.users=5 -Dsail.load.rampUp=20s -Dsail.load.duration=5m
```

or name them on the command line with `-Dsail.baseUrl=...` and
`-Dsail.run=...`, as in step 4.

Only do this against a disposable server that nobody else is using, and only
with scripts that are safe to run at the same time
([Load Testing](#load-testing) says which are not). A suite with set-up or
restore members is refused. The summary is printed at the end and written to
`skyve-war/target/sail/load/`.

## For CI

This section is for a build or pipeline engineer who runs SAIL in CI. The SAIL
tests are JUnit 5 ITs in `skyve-war`; Maven runs them through failsafe.

### The command

```bash
mvn -B -pl skyve-war -am verify -Psail
```

with `SAIL_BASE_URL` (or `-Dsail.baseUrl`) naming a disposable server. The
`sail` profile, in the root `pom.xml`:

- runs the failsafe ITs tagged `sail`, except those tagged `performance`
  (load tests): its default selection is the JUnit tag expression
  `sail & !performance`;
- skips the unit tests of every module (`skipUnitTests`), so the upstream
  modules that `-am` builds are compiled and packaged but not tested;
- turns reruns off and runs one fork (`forkCount` 1).

The default build is unchanged: without `-Psail`, no SAIL test runs.

The agent needs a JDK 17 or later, Maven, network access to the Maven
repositories, and Chrome, or the browser `SAIL_BROWSER` names. The harness
starts the browser through Selenium, whose Selenium Manager finds a matching
driver, downloading it over the network if the agent has none.

### Tags and tiers

| Tag | Tests |
|---|---|
| `sail` | Every SAIL IT |
| `smoke` | Non-destructive: the kitchen sink suite and ITs, the test strategy IT, the scenario IT |
| `admin` | The admin module: the admin suite, and the SmartClient admin ITs |
| `destructive` | Backs up, changes and restores the data: the admin suite (`AdminSuiteSailIT`, which also truncates) and the cockpit's Messages suite (`MessagesSuiteSailIT`) |
| `recording` | Needs `"recording": true` in the server's `sail` section: the recorder round trips and `SmartClientServerRolesSailIT` |
| `performance` | Load tests ([Load Testing](#load-testing)): `KitchenSinkLoadSailIT`. Never in the default selection. |

| Tier | Server | Command | Roughly |
|---|---|---|---|
| Pull request | disposable | `mvn -B -pl skyve-war -am verify -Psail -Dgroups=smoke` | 15 min (the kitchen sink suite alone about 11) |
| Nightly | fresh: a new database and content directory | `mvn -B -pl skyve-war -am verify -Psail -DexcludedGroups=recording` | 30 min (the admin suite about 8) |
| Recording | disposable, with `"recording": true` | `mvn -B -pl skyve-war -am verify -Psail -Dgroups=recording` | 12 min |
| Performance | disposable, its own, used by nothing else while it runs | `mvn -B -pl skyve-war -am verify -Psail -Dgroups=performance` | 10 to 20 min (its time limit is 20) |

The times are of the tests, measured headless on a developer's laptop with
the modules already built; a first build and the dependency download add
several minutes, and a slower agent takes longer.

`-Dgroups` replaces the profile's `sail & !performance`, and `-DexcludedGroups`
removes tags from it. Run the performance tier as a separate job: a load test
runs for minutes, its timings mean nothing on a server that other jobs are
using, and its users would break another job's tests. Never point it at a shared
server. A server with recording on can run every tier, as the other ITs do not
mind it. [The SAIL ITs](#the-sail-its) lists each IT with its tags. One IT by
name:

```bash
mvn -B -pl skyve-war -am verify -Psail \
	-Dit.test=KitchenSinkSuiteSailIT -Dfailsafe.failIfNoSpecifiedTests=false
```

`-Dfailsafe.failIfNoSpecifiedTests=false` is needed because the upstream
modules have no such test.

### Settings from the environment

Every setting has an environment variable, named `SAIL_` and the setting's
name in upper snake case ([Settings](#settings)):

| Variable | For |
|---|---|
| `SAIL_BASE_URL` | The disposable server, for example `http://localhost:8180/skyve/`. Required. |
| `SAIL_VAR_PASSWORD` | `{var:password}` in an application's own scripts; `SAIL_VAR_<NAME>` for any other variable. In Skyve's own tests, `{var:password}` is used only by `kitchensink-scenario.xml` and `kitchensink-grid-rows.xml` (supplied by `KitchenSinkSuiteSailIT` and `KitchenSinkLoadSailIT`) and by the recorder round trips' recordings (supplied by `PrimeFacesRecorderRoundTripSailIT` and `SmartClientRecorderRoundTripSailIT`), all in code as `admin`. The other shipped scripts hard-code `admin`/`admin`, so Skyve's own tiers need a server whose admin password is `admin`. |
| `SAIL_EVIDENCE`, `SAIL_KEEP_MEDIA` | What evidence to keep |
| `SAIL_TIMEOUT_SECONDS` | The limit for each wait |
| `SAIL_LOAD_USERS`, `SAIL_LOAD_DURATION`, ... | A load run's shape and thresholds ([Load Testing](#load-testing)) |
| `SAIL_PROPERTIES` | A properties file for the job |

- A `-D` option beats the environment variable.
- **A blank value counts as not set**, and the next level applies. A missing
  secret usually expands to an empty value: a missing base URL then fails
  before any browser starts, and a missing password falls back to a lower
  level (`KitchenSinkSuiteSailIT` supplies `admin` in its code), or fails the
  step that uses it, listing the variables that are defined.
- A `SAIL_*` variable that is not a setting is ignored and listed at the end of
  each `SAIL settings:` line, so a misspelt name shows there.
- An agent user's `~/.skyve/sail.properties` applies to the job too. Agents
  should have none, or the job should name its own with `SAIL_PROPERTIES`.
- Do not set `SAIL_TEST_STRATEGY` for a whole run: `PrimeFacesSailTestStrategyIT`
  runs each strategy on purpose and fails fast when any override is set.
- Nor `SAIL_SUITE_ONLY`: it applies to every suite IT of the job, and a prefix
  that matches no member of one suite fails that IT ("chooses no member").

### Evidence and reports

Archive these after every run, passed or failed:

- `skyve-war/target/sail/`: failure screenshots and pages, and any step
  snapshots and video ([Snapshots and video](#snapshots-and-video));
- `skyve-war/target/failsafe-reports/`: the JUnit XML reports;
- the build log, which has each step's trace, each `SAIL settings:` line and
  each suite's summary.

The kitchen sink suite asks for failure evidence itself (`evidence="failures"`).
`SAIL_EVIDENCE=all` adds step snapshots and video for every test, and replaces
each suite's own request; `SAIL_EVIDENCE=none` turns requests off. With
`SAIL_KEEP_MEDIA=failed`, the snapshots and video of a unit that passed are
deleted when it ends: a whole scenario, a whole suite member, or one script of
a plain IT. Failure screenshots are always kept. `SAIL_EVIDENCE=all` with
`SAIL_KEEP_MEDIA=failed` keeps storage small and still shows each failure's
whole run.

### Timeouts

`SAIL_TIMEOUT_SECONDS` (default 30) is the limit for every wait on the
browser, and for page loads. It is a limit, not a delay: a wait ends as soon as
its event happens. Raise it for slow agents; it does not slow a fast one.

### No reruns

The profile sets reruns to 0 for surefire and failsafe. With reruns on, a SAIL
IT that fails and then passes on a rerun is reported as a flake and the build
passes, which hides a real fault; and a rerun repeats destructive steps against
data the first attempt changed. Do not add a retry step in the pipeline either.
A flake is a bug to find (see [Synchronisation Rules](#synchronisation-rules)).

### One test per server, and sharding

SAIL ITs against one server share its data and its `admin` user. The server
lock ([One test per server](#one-test-per-server)) serialises the ITs of one
machine only: it is a file in the agent's temporary directory. Two jobs on
different agents against one server are not serialised, and break each other
(one's restore undoes the other's work). So:

- give each job its own disposable server;
- to shard, start several servers, and give each shard its own
  `SAIL_BASE_URL` and part of the tests, by tag or by name, for example
  `-Dit.test=AdminSuiteSailIT -Dfailsafe.failIfNoSpecifiedTests=false` on one
  and `-DexcludedGroups=destructive,recording` on another;
- never point any tier, least of all `destructive`, at a shared server, or at
  one with data you need. The nightly tier wants a fresh server: the admin
  suite refuses to start when an interrupted run left its restore marker
  ([Admin: application suite](#admin-application-suite)).

### An example pipeline

These are examples to adapt, not tested pipelines: starting a disposable server
depends on your environment ([A disposable server](#a-disposable-server)), so
it is a script of yours here, `ci/start-disposable-skyve.sh`.

A nightly run as a shell script:

```bash
#!/usr/bin/env bash
# Example: nightly SAIL run against a fresh disposable server.
set -euo pipefail
./ci/start-disposable-skyve.sh       # yours: a new database and content directory, then wait until it answers
export SAIL_BASE_URL=http://localhost:8180/skyve/
export SAIL_EVIDENCE=all SAIL_KEEP_MEDIA=failed SAIL_TIMEOUT_SECONDS=60
status=0
mvn -B -pl skyve-war -am verify -Psail -DexcludedGroups=recording || status=$?
./ci/stop-disposable-skyve.sh        # yours
exit "$status"
```

A pull request job in GitHub Actions. `TEST_SERVER_PASSWORD` is a placeholder
for a secret you define, for an application's own scripts that sign in with
`{var:password}`; Skyve's own tiers need a server whose admin password is
`admin`, as the shipped scripts hard-code it:

```yaml
# Example: SAIL smoke tier on each pull request.
name: sail-smoke
on: pull_request
jobs:
  sail-smoke:
    runs-on: ubuntu-latest
    timeout-minutes: 60
    steps:
      - uses: actions/checkout@v4
      - uses: actions/setup-java@v4
        with:
          distribution: temurin
          java-version: '17'
          cache: maven
      - name: Start a disposable Skyve server
        run: ./ci/start-disposable-skyve.sh
      - name: SAIL smoke tests
        env:
          SAIL_BASE_URL: http://localhost:8180/skyve/
          SAIL_VAR_PASSWORD: ${{ secrets.TEST_SERVER_PASSWORD }}
          SAIL_EVIDENCE: all
          SAIL_KEEP_MEDIA: failed
          SAIL_TIMEOUT_SECONDS: '60'
        run: mvn -B -pl skyve-war -am verify -Psail -Dgroups=smoke
      - name: Keep the evidence
        if: always()
        uses: actions/upload-artifact@v4
        with:
          name: sail-evidence
          path: |
            skyve-war/target/sail/
            skyve-war/target/failsafe-reports/
```

## How the Interpreted Executors Work

A SAIL IT is a JUnit 5 test in `skyve-war/src/test/java/sail/**`. It reads a
script from the test classpath and runs it with an interpreted executor:

| Class | Role |
|---|---|
| `util.AbstractPrimeFacesInterpretedSail`, `util.AbstractSmartClientInterpretedSail` | Test bases. Take the server lock, start and stop the browser, unmarshal the script (`sailResource`, `sailFile`, `sailString`) and run it. |
| `util.AbstractInterpretedSailScenario` | Test base for [scenarios](#scenarios) and [suites](#suites): `sailScenario(...)` runs several scripts, or a `<scenario>` file, as one run across renderers; `sailSuite(...)` runs a `<suite>` file. |
| `org.skyve.sail.SailScenario` | Runs a scenario: picks the executor for each automation, starts a browser only when the device changes, and shares the run token and variables. |
| `org.skyve.sail.SailSuite` | Runs a `<suite>`: its independent members in order, each a run of its own on the `SailScenario` engine, with requirements, selection, strategy locks and a summary; see [Suites](#suites). |
| `org.skyve.sail.SailSettings` | Resolves every SAIL setting from `-D`, the environment, the test's code, the properties file, the browser configuration and the scripts; see [Settings](#settings). |
| `org.skyve.sail.SailServerLock` | A cross-JVM file lock per base URL, so that only one SAIL IT at a time uses a server; see [One test per server](#one-test-per-server). |
| `org.skyve.sail.SailMedia` | Step snapshots, the film strip, and the video and its player; see [Snapshots and video](#snapshots-and-video). |
| `org.skyve.sail.SailRunPages`, `org.skyve.sail.SailRunsList`, `org.skyve.sail.SailStepWords`, `org.skyve.sail.SailMediaHtml` | The media pages: a run's film strip and player, each directory's list of runs, each step in words, and the pages' shared parts. Their CSS and JavaScript are files in `skyve-sail/src/main/resources/org/skyve/sail/media/`, inlined into each page; the data a page needs is a script beside it that it loads (`video.js` for the player, the directory's `runs-order.js` for the previous and next run buttons). |
| `org.skyve.sail.SailLoad` | Runs SAIL as many virtual users at once, with a summary, a report and thresholds; see [Load Testing](#load-testing). |
| `sail.SailRunIT` | The generic runner: runs the suites and scripts that `sail.run` names, with no Java; see [For BAs and testers](#for-bas-and-testers). |
| `org.skyve.sail.InterpretedWebDriverExecutor` | Shared executor base. Runs the automation, applies the test strategy, records failures, and implements login, logout, URL navigation, the context steps, `testSuccess`, `testFailure`, `comment`, the [script and call steps](#scripts-and-calls) and `pause`. It also keeps the [variables](#the-run-token-and-variables), checks the list grid steps' columns, and switches the [view roles](#the-test-user) at each login. |
| `org.skyve.sail.PrimeFacesInterpretedWebDriverExecutor`, `org.skyve.sail.SmartClientInterpretedWebDriverExecutor` | Renderer executors. They locate widgets and implement the remaining steps, and the base's renderer hooks; see [Renderer hooks](#renderer-hooks). |
| `org.skyve.sail.SailUsers`, `org.skyve.sail.SailViewRoles` | The users the views are built as; see [The test user](#the-test-user). |
| `org.skyve.sail.PrimeFacesSelenide`, `org.skyve.sail.SmartClientSelenide`, `org.skyve.sail.Selenide` | Browser gestures and waits. |
| `org.skyve.sail.BrowserConfiguration`, `org.skyve.sail.CrossBrowserSelenium`, `org.skyve.sail.Devices` | Browser, user agent, window size and Chrome options. |

### Metadata in the test JVM

The executors locate widgets from the application's metadata, so the test JVM
needs a running Skyve. The test bases extend `util.AbstractH2Test`, which boots
Skyve in the test JVM on an in-memory H2 database, as customer `bizhub`. This
local Skyve only provides metadata and builds views. The browser meanwhile
signs in to the remote server, usually as `admin` of customer `demo`.

The two can differ: customer overrides, data-driven combo values and bizIds
exist only on one side. Scripts should therefore find rows by their content
(`rowContaining`), not by bizId, and should not depend on values from the
server's data.

- **PrimeFaces.** For each edit or list context, the PF executor rebuilds the
  view's JSF component tree in the test JVM with a collecting component builder
  (`ComponentCollectingComponentBuilder`). This yields the client ids the server
  will generate, and the executor then finds elements by those ids. Before it
  clicks a button, it checks that the page shows the same label as the component
  it built. A drifted id therefore fails the step instead of clicking another
  button.

  By default, PF list views and list grids are rendered by `VueListGrid`,
  which mounts skyve-vue's ListGrid (a PrimeVue data table) in the grid's
  container. The executor finds such a Vue list grid by its container's client
  id. The grid's toolbar, rows and buttons are made in the browser, not in the
  component tree, so the executor finds them in the page by their
  `skyve-vue-list-grid` classes. A list grid rendered as a PrimeFaces data table
  is still driven through its built components. A list grid's
  `componentBuilderClass` property (`vue`, `faces` or a builder class) chooses
  how it is rendered. The executor checks each grid in the page, so it follows
  the property grid by grid; a custom builder must render one of these two.
- **SmartClient.** The SC executor generates `sail:` locators: a JSON spec such
  as `{"view":"kitchensink.KitchenSink","kind":"item","name":"text"}`. A browser
  helper, `org/skyve/sail/smartclient-sail.js`, resolves each spec against the
  live view through Skyve's client object model and `isc.AutoTest`. No component
  counters or window indexes are derived in Java.
  The helper is a resource of the `skyve-sail` jar, so an app gets it with the
  dependency ([The harness](#the-harness)).

### The test user

Generated ids depend on what the user may see. A Save button that the user
cannot use is not rendered, and every later id shifts. The executor therefore
builds views as a user with every role of every module, as Skyve's bootstrap
user has (`org.skyve.sail.SailUsers.bootstrapLikeUser`).

A script that signs in as a user with fewer roles needs the views built with
that user's roles. The test JVM cannot read the server's users, so the IT
registers each such user's roles before it runs the script:

```java
@Test
void clientScenario() {
	viewRoles("client", "todo.ToDoClient");
	viewRoles("tim", "timesheet.TimesheetUser", "admin.BasicUser");
	sailResource("sail/apps/todo-client.xml");
}
```

- `viewRoles(user, roles...)` is on the test bases, the scenario base
  included. It fills a `org.skyve.sail.SailViewRoles`. A [suite](#suites) file
  registers the same with `<viewRoles user="..."><role>...</role></viewRoles>`,
  one element per user.
- A role is `module.Role`, or the name of a customer role. A customer role
  gives each of its module roles, as Skyve does when it reads a user.
- At each `<login/>`, the executor builds the views for the rest of the run as
  a user with exactly the registered roles of the user signing in. A user that
  is not registered gets every role. One script can sign in as several users.
- The user name is matched as written in the script, then with `{run}` and
  `{var:name}` substituted. So `viewRoles("jane{run}", "admin.BasicUser")`
  matches a user that the script created.
- The view user has the test's customer (`bizhub`), name and id. Only the roles
  differ. A role the customer does not have fails the login step.
- The test's user is restored when the automation ends.

**The server's roles.** When the server has `sail.recording` on, the harness
does not need the registration: after each successful `<login/>` of a user that
is not registered, it asks the server (`sailrecording?roles`, in the browser's
own session) for the signed-in user's effective roles, with the roles their
groups give, and builds the views for the rest of the run with exactly those.
The trace says which roles it used, and leaves out a role the test's customer
does not have. A registration always wins. If the server does not answer (the
flag is off, or an older server), the views keep every role, as before.

Without a registration, and without `sail.recording` on the server, a script
that signs in as a less privileged user must keep to navigation and assertions
that the full-permission view does not affect, as `03-security-admin.xml` does:
menus, sign-in outcomes and screens where both users see the same thing.

### Renderer hooks

`InterpretedWebDriverExecutor` implements the parts of the newer steps that do
not depend on the renderer: token substitution, variables, column checks and
the empty-value rule. It leaves the gestures to the renderer executors as
protected hooks. Each hook throws `UnsupportedOperationException` ("is not
implemented yet for …") until the renderer overrides it, so a script never
passes a step that did nothing.

| Hook | For |
|---|---|
| `filterListGrid(ListGridFilter, String column, String value, FilterOperator)` | `listGridFilter`; a null value clears the column |
| `clearListGridFilters(ListGridClearFilter)` | `listGridClearFilter` |
| `sortListGrid(ListGridSort, String column, boolean descending)` | `listGridSort` |
| `readWidgetValue(CaptureValue)` | `captureValue`; returns the displayed text |
| `readGridCell(CaptureCell)` | `captureCell`; returns the cell's displayed text |
| `readViewTitle(CaptureTitle)` | `captureTitle`; returns the view's title as shown |
| `clickDataGridLink(DataGridLink, String text, boolean action)` | `dataGridLink`; clicks the link in the row, and for an action answers its confirmation; returns true if declined |
| `clickLinkContaining(NavigateLink, String text)` | `navigateLink text`, with or without `exact` |
| `clickLinkIntoNewWindow(NavigateLink, String text)` | `navigateLink text window="new"`; returns the handle of the window the link was clicked in |
| `pressListGridTool(ListGridTool, Tool)` | `listGridTool`; PF fails it, as its list grids have no such tools |
| `enterOption(DataEnter, String value, Match)` | `dataEnter match="code\|label"`, called from the renderer's `executeDataEnter` |
| `pickLookupDescriptionRowContaining(LookupDescriptionPick, String text)` | `lookupDescriptionPick rowContaining`, called from the renderer's `executeLookupDescriptionPick` |
| `autoCompleteLookupDescriptionAndPick(LookupDescriptionAutoComplete, String search, String pick)` | `lookupDescriptionAutoComplete pick`, called from the renderer's `executeLookupDescriptionAutoComplete` |

Hooks get their text with the tokens substituted. A hook that changes a list
waits for the list's fetch to end before it returns.

### UX/UI and user agent

The router chooses the renderer from the browser's user agent. Desktop browsers
get PrimeFaces by default (`router.DefaultUxUiSelector`).

- The PF ITs set an iPad user agent (`Devices.ipad`), so the server uses the
  `tablet` UX/UI, and the scripts declare `uxui="tablet" userAgentType="tablet"`.
- The phone smoke test uses `Devices.iphone` with `uxui="phone"`.
- SC scripts declare `uxui="desktop" userAgentType="desktop"`. They follow
  `<login/>` with `<switchMode/>` to leave PrimeFaces.

The `uxui` attribute must name the UX/UI the server actually renders.
Otherwise the views built in the test JVM do not match the page.

## Writing Scripts

Scripts live beside the ITs that run them, under `skyve-war/src/test/java/sail/`.
The `skyve-war` pom copies `sail/**/*.xml` from there to the test classpath. A
`schemaLocation` pointing at `sail.xsd` gives editor completion and validation.
`sail.SailScriptsUnmarshalTest` unmarshals every shipped script and suite, so a
schema error fails the unit build. `sail.SailLanguageCoverageTest` checks that
the shipped scripts and suites use every element of `sail.xsd`, and every
attribute of each, or that its allow-list gives the reason one cannot be used;
see [Examples](#examples).

### Automation

`<automation>` is the root element.

| Attribute | Required | Meaning |
|---|---|---|
| `uxui` | yes | The UX/UI the script targets: `desktop` (SmartClient), or a PrimeFaces UX/UI such as `external`, `tablet` or `phone`. It must match what the server renders for the IT's user agent. `<switchMode/>` uses it to choose the renderer. |
| `userAgentType` | yes | `desktop`, `tablet`, `phone` or `other`. It selects the device variant of the views built in the test JVM. |
| `testStrategy` | no | `Assert`, `Verify` or `None`; see [Test Strategies](#test-strategies-and-failure-reports). If it is absent, the automation takes its [scenario's](#scenarios) default, else its [suite's](#suites), else Assert. A run's `sail.testStrategy` overrides all of these, except in a locked suite member. |

The children are an optional `<description>`
([Descriptions](#descriptions)), an optional `<before>`, one or more
`<interaction>` elements and an optional `<after>`.

### Scenarios

A scenario is several automations run in order as one run. Each automation
keeps its own `uxui`, `userAgentType` and `testStrategy`, so a scenario can move
between renderers: a client raises a request in a PrimeFaces UX/UI, then staff
handle it in SmartClient. The automations share the
[run token and the variables](#the-run-token-and-variables), so a later
automation finds what an earlier one made, by `{run}` or by a captured value.

A scenario is either several script files or one file whose root is
`<scenario>`, holding the `<automation>` elements:

```xml
<scenario xmlns="http://www.skyve.org/xml/sail" testStrategy="Assert">
	<automation uxui="tablet" userAgentType="tablet">
		<interaction name="Client: raise a request">...</interaction>
	</automation>
	<automation uxui="desktop" userAgentType="desktop">
		<interaction name="Staff: find it by {var:number}">...</interaction>
	</automation>
</scenario>
```

The `<scenario>`'s optional `testStrategy` is the default for its automations
that state none; an automation's own `testStrategy` wins. Its optional
`<description>`, before the automations, says what the scenario tests
([Descriptions](#descriptions)).

An IT runs a scenario with `util.AbstractInterpretedSailScenario`:

```java
class RequestScenarioSailIT extends AbstractInterpretedSailScenario {
	@Test
	void request() {
		viewRoles("client{run}", "todo.ToDoClient");
		sailScenario("sail/apps/request-1-client.xml", "sail/apps/request-2-staff.xml");
		// or sailScenario("sail/apps/request-scenario.xml") for a <scenario> file
	}
}
```

- Each automation runs in SmartClient when its `uxui` is `desktop`, and in
  PrimeFaces otherwise.
- The browser is chosen by the automation's `userAgentType`: an iPad's user
  agent for `tablet`, an iPhone's user agent and window size for `phone`, and a
  desktop Chrome otherwise. `browser(UserAgentType, Supplier)` replaces one.
- A new browser starts only when an automation needs another device than the
  previous one. Otherwise the next automation drives the same browser, even in
  the other renderer, and so the same session. Each automation signs in for
  itself.
- The server lock is taken once, by the first automation, and held until the
  test class has finished.
- [View roles](#the-test-user) work as in a single script, including users
  named with `{run}`, which is the scenario's token.
- The scenario stops at the first automation that fails, and the failure names
  the file and the automation.
- `org.skyve.sail.SailScenario` does the work, so a test that extends another base
  (as the Biz Hub Apps ITs extend `AbstractH2Test`) can use it directly.
- The settings are resolved, and checked, for each automation as it starts,
  with the test's `settings()` ([Settings](#settings)). With
  `sail.keepMedia=failed`, a scenario's snapshots and video are deleted only if
  the whole scenario passed.

`XMLMetaData.unmarshalSAILScenarioFile` and `unmarshalSAILScenarioString` read a
`<scenario>`, or a single `<automation>` as a scenario of one. The existing
`unmarshalSAIL*` methods read an `<automation>` only.

### Suites

A suite is an execution plan of independent members. Each member is a
scenario file, or an automation file (a scenario of one). Set-up members run
first, then the ordinary members, then an optional restore. The admin suite,
`sail/admin/admin.suite.xml`, is the complete example of a suite with a
backup and restore bracket; the kitchen sink suite,
`sail/kitchenSink/kitchensink.suite.xml`, of one without (see
[The Suites](#the-suites)):

```xml
<suite xmlns="http://www.skyve.org/xml/sail" testStrategy="Assert" evidence="video">
	<viewRoles user="sail{run}">
		<role>admin.BasicUser</role>
	</viewRoles>
	<setUp file="00-precondition.xml"/>
	<setUp file="00-backup.xml"/>
	<member file="pf/01-session.xml"/>
	<member file="pf/03-security-admin.xml"/>
	<member file="sc/04-devops.xml" requires="pf/03-security-admin.xml" lockTestStrategy="true"/>
	<restore file="99-restore.xml" requires="00-precondition.xml 00-backup.xml"/>
</suite>
```

This example is written as if `sc/04-devops.xml` needed what
`pf/03-security-admin.xml` makes; the shipped admin suite's members need no
such requirement.

| Element or attribute | Meaning |
|---|---|
| `suite@testStrategy` | The default strategy for the automations of unlocked members, when neither the automation nor its scenario states one |
| `suite@evidence` | `none`, `failures`, `snapshots`, `video` or `all`: the evidence the suite asks its run to keep. A run's `sail.evidence` replaces it; see [Settings](#settings). |
| `description` | What the suite tests, in words, before the `<viewRoles>`. At most one. See [Descriptions](#descriptions). |
| `viewRoles@user`, `role` | The roles the views are built with for a user that the members sign in as, as `viewRoles(...)` registers them ([The test user](#the-test-user)). One `<viewRoles>` per user, with at least one `<role>`. The user can hold `{run}` and `{var:name}`. |
| `setUp@file`, `@requires` | A set-up member. Zero or more. |
| `member@file`, `@requires`, `@lockTestStrategy` | An ordinary member. At least one. |
| `restore@file`, `@requires` | The restore member. At most one. |

**Files.** `file` is relative to the suite file's folder: a classpath folder
for a resource, a directory for a file. It must be a normalised relative path:
`/` between folders, no leading `/` or drive letter, no `\`, no white space,
and no empty, `.` or `..` segment. It also names the member: `requires` refers
to it exactly as written. A file may be listed once.

**Independence.** Each member is a run of its own: it has its own `{run}` token
and starts with no captured variables, and it signs in for itself. Data that
one member makes cannot be found by `{run}` in the next. A journey whose steps
share data is one member: a [scenario](#scenarios). A member that passes hands
its browser to the next member when the next needs the same configuration, as
a scenario's automations do; a member that fails has its browser stopped, so
the next starts clean. The suite stops its last browser when it ends, even
after a failure.

**A browser for each member.** A suite hands its browser on, so a member can
start with what the member before it left in the browser: cookies, local
storage, service workers, caches, and a prompt that the browser still shows.
Opt in to a new browser for each member when members must be independent of
that, or when one member's leftovers make the next one's sign in fail (its
fields "did not take the typed values"). The browser of each member is stopped
when the member ends, passed or failed, and the next member starts another, so
a suite pays a browser start per member. Ask for it in the suite file, with no
code:

```xml
<suite xmlns="http://www.skyve.org/xml/sail" browserPerMember="true">
```

or from code, call `browserPerMember()` on the suite before `run()`:

```java
SailSuite.resource("sail/admin/admin.suite.xml", scenario).browserPerMember().run();
```

An example of carried-over state is Chrome's "Change your password" prompt,
which blocks all input to the tab after a sign in with a leaked password (a
user whose password is the user's name, for one). SAIL's Chrome now has the
password manager's prompts off (see [Headless and headed](#running-the-tests)),
so that case no longer needs the opt-in; other state in the browser still does.
Either turns it on: a suite that asks in its file and in code has it, and the
code cannot turn off what the file asks for. Absent, or `false`, is the default,
which is unchanged: the browser is handed on.

**Requirements.** `requires` is a space-separated list of the files of earlier
members. Without naming them, each set-up member requires every earlier set-up
member, and every ordinary member requires every set-up member.

- A member runs only if every member it requires passed. Otherwise it is
  skipped, and the trace and the summary name the cause:
  `skipped: requires pf/03-security-admin.xml, which failed`.
- A failed ordinary member does not stop the others.
- The restore runs last, even after failures, if its own requirements passed.
  It can require only set-up members.
- Declare a requirement only where one member really needs another to have
  passed. An order that matters, but where no member fails because another
  did, is kept by the order of the members.

**Selection.** `sail.suite.only` ([Settings](#settings)) chooses ordinary
members by comma-separated prefixes of their file as written (`pf/`, `sc/03`)
or of its file name (`03`, which chooses `pf/03-…` and `sc/03-…`). The members
they require are added, transitively, and printed. The set-up members and the
restore always run. A choice that chooses no member fails before anything
runs, listing the members.

**Test strategies and locks.** An automation's strategy is its own, else its
scenario's, else, for an unlocked member, the suite's. A run's override
(`sail.testStrategy` from `-D`, the environment, code or the properties file)
applies to unlocked members. Set-up members and the restore are always
locked, and `lockTestStrategy="true"` locks an ordinary member. A locked member
runs with its automation's or scenario's strategy, else Assert: it ignores both
the run's override and the suite's default. Each chosen locked member that an
override does not reach is noted in the trace and the summary:
`override Verify from -Dsail.testStrategy not applied to 00-backup.xml: locked (set-up)`.
`SailSuite.refuseTestStrategyOverride` remains for a test that any override
would invalidate, such as `PrimeFacesSailTestStrategyIT`: it fails fast,
naming the override's source.

**The summary.** When the suite ends, it prints a summary, and the test fails
with every failed member, each as its own failure under the summary (long
lines are wrapped here; the summary has one per entry):

```text
SAIL suite sail/admin/admin.suite.xml: 8 passed, 0 failed, 0 skipped, 10 not selected
  passed: [00-precondition.xml, 00-backup.xml, 00-marker.xml, sc/05-reports-misc.xml,
           pf/98-destructive.xml, sc/98-destructive.xml, sc/99-truncate.xml, 99-restore.xml]
  not selected: [pf/01-session.xml, pf/02-contacts-communications.xml, ...]
  only [sc/05, 98, sc/99] chooses [sc/05-reports-misc.xml, pf/98-destructive.xml,
           sc/98-destructive.xml, sc/99-truncate.xml]
  override Verify from -Dsail.testStrategy not applied to 00-precondition.xml: locked (set-up)
  ...
```

**Evidence.** With `sail.keepMedia=failed`, a member's snapshots and video are
deleted only if the whole member passed. Each member's media folders are
named by its file.

**Validation.** A suite is checked against `sail.xsd` when it loads, and then
for what the schema cannot say: at least one `<member>`; the file rules above;
each requirement names another member, once, that runs before it; the restore
requires only set-up members; and each `<viewRoles>` has a user, given once,
and no blank role. A problem fails with a `MetaDataException` naming the suite
and the member, for example
`SAIL suite sail/x.suite.xml: <member> b.xml requires c.xml, which is not a member of the suite`.
When a suite is loaded to run, before anything runs, every member's file must
exist, or the load fails naming each missing one:
`SAIL suite sail/x.suite.xml names member files that do not exist: [b.xml]`.
`sail.SailScriptsUnmarshalTest` also checks that each shipped suite's member
files exist.

**Running a suite.**

| From | Call |
|---|---|
| An IT that extends `util.AbstractInterpretedSailScenario` | `sailSuite("sail/admin/admin.suite.xml")` for a classpath resource, `sailSuiteFile(path)` for a file |
| Any test, with a `SailScenario` engine | `SailSuite.resource(name, engine).run()` or `SailSuite.file(path, engine).run()`; the suite uses the engine's settings, view roles and browsers. `settings(code)` on the suite gives it and its engine a test's settings. |
| Any test, for an entry of any kind | `SailSuite.runEntry(entry, engine)`: a `<suite>` as a suite, a `<scenario>` or `<automation>` as a scenario; a file path if such a file exists, else a classpath resource (as `SailRunIT` and `sailRun(entry)` on the scenario base do) |
| No Java | `sail.SailRunIT` with `-Dsail.run=...`; see [For BAs and testers](#for-bas-and-testers) |

`XMLMetaData.unmarshalSAILSuiteFile(file)` and
`unmarshalSAILSuiteString(xml, name)` read and validate a `<suite>`.
`XMLMetaData.sailRootOfFile` and `sailRootOfString` say whether a SAIL
document is a `SUITE`, a `SCENARIO` or an `AUTOMATION`.

**The older builder is deprecated.** The builder
`new SailSuite(folder).setUp(...).files(...).restore(file, requires...).run(Consumer)`
still works as it did: it runs on the same engine;
its files form a chain (a file runs only after the earlier ones passed); a
restore whose `requires` names a file that is not in the suite is held back; a
`sail.suite.only` that matches no file runs only the set-ups and the restore;
and it refuses a test strategy override, since it cannot lock. Write a `<suite>`
file instead.

### Interactions and procedures

An `<interaction name="...">` is the unit of a script and appears in failure
messages. Its steps go in `<method>`. It can also have its own `<before>` and
`<after>`, and, first, a `<description>` ([Descriptions](#descriptions)).
Each of `<before>`, `<method>` and `<after>` takes any sequence of the steps
in the [op-code reference](#op-code-reference).

- The automation's `<before>` runs once, then each interaction, then the
  automation's `<after>`. A step that throws in the automation's `<before>` or
  `<after>` always stops the run, whatever the strategy.
- An interaction's own `<before>` steps are run as part of the interaction. Its
  `<after>` steps run after the method, even when the method failed under Verify.
- After an interaction that did not complete, the context stack is cleared, so
  the next interaction starts clean. Begin each interaction with a navigation
  step.

### Descriptions

A `<description>` says, in words, what a suite, a scenario, an automation or
an interaction is for, so that someone reading the results, who may never
see the XML, can follow the story of the testing: who does what, in which UI,
and what is checked. It is optional, at most one, and the first child of its
element:

```xml
<scenario xmlns="http://www.skyve.org/xml/sail">
	<description>
		Ben claims a taxi fare with a receipt, and Rob approves it.

		The claim then shows on the next pay run.
	</description>
	<automation uxui="external" userAgentType="desktop">
		<description>Ben lodges the claim in the external UX/UI.</description>
		<interaction name="Ben lodges the claim">
			<description>Signs in as staff, adds the line, uploads the receipt and submits.</description>
			<method>...</method>
		</interaction>
	</automation>
</scenario>
```

- It is plain text. A blank line starts a new paragraph. Other line breaks and
  indents are spaces, so write it indented like the rest of the file.
- It is shown as written: `{run}` and `{var:name}` are not substituted, so it
  reads the same in every run. Use a [`comment`](#other-steps) step for a line
  that shows the run's values.
- A scenario of several files has no `<scenario>` element to describe it:
  each file's `<automation>` describes its leg. When several `<scenario>`
  files run as one scenario, their descriptions are shown together, each
  once, in order.
- It is not a step: it has no number, no outcome and no screenshot, and it
  does nothing in the browser.
- An XML comment is still the place for notes to the script's maintainers
  (why the order matters, which settings to use). The description is for the
  reader of the results.

Where it shows:

| Description of | List of runs (`index.html`) | Film strip and video player | Build log |
|---|---|---|---|
| The suite | Under a heading for the suite, over its members' runs | Above the steps, headed "Suite" and the suite's file | When the suite starts, and again just before its summary, as `SAIL suite <file> description: <paragraph>` |
| The scenario | Under the scenario's heading; on its run for a scenario of one | Above the steps, headed "Scenario" | When the scenario starts, as `SAIL scenario description: <paragraph>` |
| The automation | Under the run's title | Above the steps, headed "This run" | After the settings, as `  Automation: <paragraph>` |
| The interaction | | Under the interaction's name, in the film strip and in the player's list of steps | Under `Interaction: <name>`, as `  About: <paragraph>` |

In the video player, the suite's, scenario's and automation's descriptions are
folded under "What this run tests", so that the video keeps the window's
height. The list of runs' filter also matches the suite's and the scenario's
descriptions.

`Descriptions.normalise` (skyve-core,
`org.skyve.metadata.sail.language`) tidies the text as it is read, and
`getDescription()` on `Suite`, `Scenario`, `Automation` and `Interaction`
returns it (or `null`).

### Contexts

The executor keeps a stack of contexts. Each context names a module, a document
and a view type (`edit` or `create`), or a list. Steps that take a binding
resolve it against the top context. The navigation, zoom and New steps push
contexts, and OK, Cancel, Delete, Remove and ZoomOut pop them. Usually you never
manage contexts yourself.

The context steps are for when a script reaches a view in a way the executor
cannot follow, for example through `<navigateLink/>`, `<execute>` or `<call>`.
None of the script and call steps changes the contexts: see
[Scripts and calls](#scripts-and-calls). An example with `<navigateLink/>`:

```xml
<navigateLink href="?a=e&amp;m=kitchensink&amp;d=ActionsFixture" />
<pushEditContext module="kitchensink" document="ActionsFixture" />
<!-- steps on ActionsFixture -->
<popContext />
```

`<clearContext/>` empties the stack.

**Windows.** Each window has its own stack. `<navigateLink window="new"/>`
sets the stack of the window it runs in aside, untouched, and the new window
starts with an empty one: push a context for its page. `<closeWindow/>` drops
the closed window's stack and puts back the opener's, as it was. Windows nest:
each `<closeWindow/>` returns to the window that opened the one it closes.

```xml
<navigateLink text="Open a new lookup value in a new window" window="new" />
<pushEditContext module="kitchensink" document="LookupDescription" />
<dataEnter binding="description" value="Made in a new window {run}" />
<save />
<closeWindow />
<!-- back in the opener, with its contexts -->
<listGridTool module="kitchensink" query="qListGridFixtureVue" tool="refresh" />
```

A window left open is closed when its interaction does not complete, and when
the automation ends, so the next interaction or automation starts in the first
window.

### The run token and variables

`{run}` in a value is replaced with a token unique to the run. The token is a
time in milliseconds in base 36: 8 or more lower-case letters and digits. It is
the current time, unless an earlier run in the same JVM took that millisecond:
then it is the millisecond after the last token's, so runs started at once (a
load test's virtual users) get different tokens, and a token can be a few
milliseconds ahead of the clock. A new token is made for each automation, which
means once per script file, unless the automation is part of a
[scenario](#scenarios), whose automations share one token. Each member of a
[suite](#suites) is a run of its own, so a value created with `{run}` in one
member cannot be found with `{run}` in the next.

Use `{run}` to make the records a script creates unique, so a script can run
again, or alongside another script, without clashing with leftovers.

`{var:name}` is replaced with the value of a variable. Six steps set one:
`<captureValue/>` from what a widget shows, `<captureCell/>` from a list or
data grid cell, `<captureTitle/>` from the view's title, and `<execute/>`,
`<executeAsync/>` and `<call/>`, which keep their result when they have a
`variable` ([Scripts and calls](#scripts-and-calls)). Use them for values
the application made, such as a generated number, that a later step must find
again:

```xml
<save />
<captureValue binding="number" variable="number" />
<ok />
<listGridFilter module="kitchensink" document="LookupDescription" column="number" value="{var:number}" operator="equals" />
<testGridRows module="kitchensink" document="LookupDescription" minRows="1" maxRows="1" />
```

- The value is the displayed text, trimmed, as `testValue` reads it.
- With `pattern`, a Java regular expression, the value is the part of the text
  that the pattern finds (the first match, not the whole text): its first
  group, or the whole match if it has no group. For example
  `<captureTitle variable="request" pattern="Request (\d+)"/>` keeps the
  number of "Request 1234 - printer". A pattern that finds nothing fails the
  step and shows the text that was read.
- A widget, cell or title that shows no value fails the step. A blank variable
  would match any row.
- A name is a letter, then letters, digits or underscores.
- Capturing the same variable again replaces its value.
- Variables last for one automation, which means one script file, or for a
  whole [scenario](#scenarios). A suite's next member starts with none
  captured.
- Using a variable that has not been captured or supplied fails the step, and
  the message lists the variables that are defined.
- A substituted value is not substituted again.
- The run can supply variables that every automation starts with, as the
  [setting](#settings) `sail.var.<name>`: `-Dsail.var.password=...`, the
  environment variable `SAIL_VAR_PASSWORD`, the properties file, or the test's
  code, `settings().variable("password", "...")` (`variable(name, value)` on
  `AbstractSmartClientInterpretedSail` and `AbstractPrimeFacesInterpretedSail`
  is the same). Passwords belong there, never in a script. A recorded script
  signs in with `{var:password}`, so its run supplies `password`. A value a
  step captures replaces a supplied one, and a scenario keeps what an earlier
  automation captured. The executor's `useVariables` is deprecated.

`{run}` and `{var:name}` are substituted in:

- `dataEnter@value` and `testValue@value`;
- `lookupDescriptionAutoComplete@search` and `@pick`;
- `listGridFilter@value`;
- `login@user`, `login@password` and `login@customer`, to sign in as a user
  created earlier in the same run;
- `testFailure@message` and `testMessage@contains`;
- every `rowContaining`, including `lookupDescriptionPick@rowContaining`;
- `navigateEdit@bizId`, `navigateLink@href`, `navigateLink@text` and
  `dataGridLink@text`;
- `testScript@message`;
- `call`'s `parameter@value`;
- `comment` text, which the trace then shows with the values.

They are not substituted in attributes that name metadata, such as `module`,
`binding`, `column` or a menu item, nor in numbers, flags, file names,
`pattern`s, `call`'s `className`, a `parameter`'s `name` or any `variable`, nor
in any script body (`execute`, `executeAsync`, `waitFor` and `testScript`):
`{` is normal JavaScript, and `{run}` is valid destructuring.

Instead, every script body gets one argument, `sail`, which is
`{run: "<the run token>", vars: {name: "value", ...}}`. It is also
`arguments[0]`. It is a copy of the run's state: changing it changes nothing.
In a script, `sail.run` is the token and `sail.vars.number` is the variable
`number`.

### Scripts and calls

Five steps run code that SAIL has no gesture for. `execute` runs JavaScript in
the page, and `executeAsync` runs JavaScript that waits. `waitFor` polls a
script until it holds, and `testScript` asserts that it holds. `call` runs a
handwritten Java class in the test JVM. All can keep a result in a variable, as
the table under [Other steps](#other-steps) says, except `waitFor` and
`testScript`, which only read.

```xml
<call className="org.skyve.sail.EchoCall" variable="echo">
	<parameter name="text" value="made {run}" />
</call>
<executeAsync variable="status"><![CDATA[
	const response = await fetch(location.href, {method: 'HEAD'});
	return response.status;
]]></executeAsync>
<waitFor timeoutMillis="20000"><![CDATA[
	return document.readyState === 'complete' && ! document.querySelector('.ui-blockui');
]]></waitFor>
<testScript message="The page should answer 200 and the call should echo"><![CDATA[
	return sail.vars.status === '200' && sail.vars.echo === 'made ' + sail.run;
]]></testScript>
```

**The wrapper.** The script is the element's text, usually in CDATA. The
executor runs it as the body of a function that takes `sail`:
`return (function (sail) { BODY }).apply(this, arguments);` for `execute`, and
the same with `async function` for `executeAsync`, `waitFor` and `testScript`.
So `return` gives the result, `await` works in the three `async` steps, and a
script that returned nothing before still returns nothing. The `async` steps use
WebDriver's Execute Script, which waits for the returned promise.

**Results.** With `variable`, the result is kept as `String.valueOf(result)`:
JavaScript `42` is `"42"`, `true` is `"true"`. A `null` or `undefined` result
fails the step, as a blank capture does. The name follows the capture steps'
rule. For a `call`, the value is the string the call returns.

**Time.** `waitFor` and `testScript` run the script every 250 ms until it
returns a truthy value or `timeoutMillis` passes. A run that throws counts as
false (a lost browser session or window fails the step at once), and the failure says what the last one threw. `testScript` without
`timeoutMillis` runs once. `timeoutMillis` defaults to `sail.timeoutSeconds`.
It is also the script timeout for each run, which the executor restores
afterwards. `execute` and `call` take no `timeoutMillis`, so a script runs
under the default. After `execute`, `executeAsync` and
`call`, the executor settles the page as it does after a gesture (PF waits for
the requests and page loads the step started; SC checks for open dialogs, then
waits for SmartClient to settle). `waitFor` and `testScript` do not settle.

**Strategies.** `execute`, `executeAsync` and `call` run under every strategy.
`waitFor` runs under None too, as a timed `testGridRows` does. `testScript` is
an assertion, so None skips it.

**Failures.** The message has the usual interaction, step number, step as XML
and URL. The reason contains:

| Case | Result | Reason contains |
|---|---|---|
| `execute` or `executeAsync` throws or rejects | the step throws | `JavascriptException` and the error's message |
| `executeAsync` does not settle in time | the step throws | `<executeAsync /> did not settle within N ms` |
| `variable` set, and the result is `null` or `undefined` | the step throws | `gave no value to keep in {var:NAME}` |
| `waitFor` times out | the step throws, under None too | `<waitFor /> did not hold within N ms:` and the script's first line, then `; the last poll threw: ...` if one threw |
| `testScript` stays falsy | an assertion | the `message`, else `<testScript /> did not hold:` and the first line; then `; it threw: ...` if the last run threw |
| `call`'s class is missing, is not a `SailCall`, or cannot be constructed | `MetaDataException` | `<call className="X" /> names a class that cannot be loaded`, `... that is not a org.skyve.metadata.sail.execution.SailCall`, `... that cannot be constructed`, `... whose constructor threw` or `... whose static initialiser threw` |
| `call` throws an `AssertionError` | an assertion: recorded under Verify, and the run goes on; ignored under None | `<call className="X" /> failed:` and its message |
| `call` throws anything else | the step throws; under Verify the interaction ends | `<call className="X" /> threw` the exception's class and message |
| two `parameter`s with one `name` | `MetaDataException` | `has more than one <parameter name="N" />` |

An empty script body also fails with a `MetaDataException`. WebDriver does not
return the JavaScript stack, so a rejection's reason is the error's message
only.

**Calls.** `className` names a class that implements
`org.skyve.metadata.sail.execution.SailCall`:

```java
@Nullable String call(@Nonnull Map<String, String> parameters, @Nonnull Executor executor) throws Exception;
```

- The class has a public no-argument constructor. The executor makes a new
  instance for each step, from the thread context class loader, so an instance
  keeps no state between steps. There is no registry.
- `call` runs on the automation's thread, between the step before it and the
  step after it. It may block, and nothing times it out.
- `parameters` holds the `<parameter name value/>` children by name, with
  `{run}` and `{var:name}` substituted in each value. It is a new map that the
  call may change.
- The return value is kept in `variable`. A call may return `null` when the step
  has no `variable`.
- Throw an `AssertionError` for what the call checks and finds wrong: it follows
  the test strategy, so it stops the run under Assert, is recorded under Verify
  and is ignored under None. Any other exception means the call could not do
  what it says, so it stops the interaction, even under Verify. So does a
  Selenide `UIAssertionError` (a missing element, a failed `should`). A step
  the call runs through the executor fails as that step would: a failed
  assertion follows the test strategy (under Assert it stops the run, as that
  step's failure), and a step that throws makes the call throw.
- A handler that needs the browser casts the executor to
  `org.skyve.sail.InterpretedWebDriverExecutor` and calls its `getDriver()`, which
  gives the `WebDriver`, or its `getSelenide()`, which gives the leg's Selenide,
  to restart the browser on another device (see
  [Devices and browser profiles](#devices-and-browser-profiles)). Those are the
  only accessors.

**Contexts.** None of these steps changes the contexts. A script or call that
makes the browser show another view must be followed by a navigate or context
step, as `<navigateLink/>` to a page that is not Skyve's is today
([Contexts](#contexts)).

**Use them sparingly.** Use scripts and calls for what SAIL cannot express: a
custom widget, client-side storage, an asynchronous browser API, browser
DevTools, an extra window or a fixture in the test JVM. Keep the UI assertions
in SAIL steps, which check what a user can do and see. A script that clicks or
types hides exactly the faults SAIL exists to find (see
[Synchronisation Rules](#synchronisation-rules)). Standard calls for the browser's
network, requests, dialogs, cookies, tabs and devices are in
[Browser control and standard calls](#browser-control-and-standard-calls).

### Values

| Widget | `dataEnter` value | `testValue` value |
|---|---|---|
| Text, password, masked, date, time, spinner, colour | The text a user would type. A newline becomes a space, because a typed newline would trip the form's default button. | The displayed text, trimmed. Colours ignore case. |
| Text area | The text. Each newline is typed as Enter. | The text, newlines included (`\r\n` reads as `\n`) |
| Check box | `true` or `false` | `true`, `false`, or empty for unset (PF) |
| Combo, radio | By default, the zero-based position of the option. For a combo, this counts the empty first entry when there is one. With `match="code"` or `match="label"`, the option's code or label; see [Data entry](#data-entry). | The option's position, code or label |
| Slider | A number | The number |
| Rich text, HTML | Plain text. Each newline is typed as Enter. | The plain text or the HTML |
| Lookup description | PF: not supported, so use `lookupDescriptionAutoComplete` or `lookupDescriptionPick`. SC: the search text; the first match is picked. | The displayed description |
| List membership | The `\|`-separated descriptions of the items to select, for example `Admin\|Basic`. Every other item is deselected. New members are added in the order the value names them in SC, and in the candidates' order in PF; use `listMembershipMove` to put an ordered membership's members in order. | The members, `\|`-separated. For an ordered membership (its collection is ordered) they are compared in order; for an unordered one, in any order |

Write a newline in a value as `&#10;`, for example
`value="09:00 10:30 Client A&#10;&#10;13:00 17:00 Client B"`. XML turns a
literal newline inside an attribute into a space before SAIL reads it. Rich
text reads as laid out: a line for each line break or block, and an empty
block is a blank line.

An empty membership cannot be expressed, because a blank value counts as absent.
`testDataEnter` skips membership widgets.

## Op-code Reference

Every element in `sail.xsd`. "Required" attributes are marked with `*`. Some
combination rules cannot be expressed in the XSD. The step checks these when it
runs and fails with a `MetaDataException`, so a bad combination fails when the
step is reached, not when the script loads.

Support: **yes** means implemented; **no** means the step fails with a reason
(by design, when the renderer has no such UI).

### Session

| Element | Attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `login` | `user`\*, `password`\*, `customer`, `remember` | Signs in and waits for the next page. With `remember`, it sets the sign in page's Remember me box before submitting: `true` ticks it, `false` unticks it, and absent leaves it as the page shows it ([Remember me and signed out](#remember-me-and-signed-out)). If a session is still signed in, it signs out first. A rejected sign in fails the step, unless the next step is `<testFailure/>` (which then asserts the rejection) or the strategy is None. `<testSuccess/>` straight after a login asserts that it succeeded. Does not switch renderers. | yes | yes |
| `logout` | | Signs out. | yes | yes |
| `switchMode` | none | Switches to the renderer the automation's `uxui` targets by clicking the user-visible Switch Mode control: `desktop` means SmartClient, and any other UX/UI means PrimeFaces. Does nothing if the target renderer is already showing. Fails if the control is missing (`User.canSwitchMode()` is false). | yes: to PF only, from SmartClient's header menu. Fails for `uxui="desktop"`. | yes: to SC only, through PF's user menu (avatar, then Switch mode). Fails for other UX/UIs. |

### Remember me and signed out

`<login remember="true"/>` ticks the sign in page's Remember me box before it
submits, so the browser gets Skyve's `remember` cookie. With a
[browser profile](#devices-and-browser-profiles) that keeps cookies, a restarted
browser then signs in again by itself when it opens a page. `remember="false"`
unticks a box that the page shows ticked, and an absent `remember` leaves the
box as the page shows it. The harness sets the box as a user does, by clicking
its label: the box itself is hidden, and a script that set its `checked` would
not fire the page's own `change` handling. It fails the step if the click does
not set the box. Generated PrimeFaces code calls `login(customer, user,
password, remember)` on `org.skyve.sail.PrimeFacesSelenium` when `remember` is set.

A signed out browser is sent to the sign in page, which has no error messages,
so a script used to pass while signed out. The harness now checks:

- `navigateList`, `navigateEdit`, `navigateTree`, `navigateMap`,
  `navigateCalendar`, `navigateMenu` and `navigateLink` fail when the page they
  land on is the sign in page, with `<step /> landed on the login page: the
  browser is signed out (session expired, or remember-me didn't sign it in)`.
  The step could not do what it says, so it stops the interaction under every
  test strategy, as a missing element does. A `navigateLink` whose `href` is
  itself the sign in page (its last path segment, without the query, starts
  with `login`, such as `login` or `pages/login.jsp`) may land there. A
  `navigateLink` with `text` is checked once the click has returned, which may
  be before a slow redirect: follow it with `<testSuccess/>`.
- `<testSuccess/>` fails as an assertion, so it follows the test strategy, with
  "expected success, but the browser is on the login page (signed out)". It does
  not fail straight after a `<logout/>`, and after a `<login/>` it keeps its own
  check, that the sign in succeeded.

The sign in page is recognised by its form: `Selenide.isLoginPage()` is true
when the page has `form[name=loginForm]`, which only Skyve's sign in page (`login.jsp`) has (checked there, not in an app's own pages), so the
address is not needed (it is the address of the page that was asked for, after a
redirect). A script that is meant to be on the sign in page, such as one that
tests a rejected sign in, uses `<login/>` and `<testFailure/>`, which are not
checked.

### The server's error page

When a request fails unexpectedly on the server, Skyve sends the browser to its
error page, `pages/error.jsp`, with the failure's reference as the
`errorReference` parameter. That page has no error messages either, so a step
whose request failed used to pass, and so did a following check that a widget
is not shown. The harness now checks, after every step, whether the window
shows the error page. If it does, the step fails with `The server failed the
request and sent the browser to its error page <its address>: the server log
has the failure under that reference`, and the interaction stops under every
test strategy. The page is recognised by its address
(`Selenide.isServerErrorPage`): a path that ends with `/pages/error.jsp`, as
`SkyveFacesFilter`'s `error` parameter in `web.xml` names it.

A page that access control refuses is not a failure of the server: it shows
`pages/refused.jsp` at the address that was refused, which this check does not
see. With access control on, a step after it that needs the view fails because
the view is not there (`document.getElementById('refused')` finds the refusal
page in a script step).

### Navigation

| Element | Attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `navigateList` | `module`\*, `document`, `query`, `model` | Pushes a list context and opens `?a=l&m=<module>&q=<query or document>`, or `&d=<document>&q=<model>` for a model. Needs a query, or a document with an optional model. | yes | yes |
| `navigateEdit` | `module`\*, `document`\*, `bizId` | Pushes an edit context and opens `?a=e&m=…&d=…`. Without a `bizId`, it opens a new instance. | yes | yes |
| `navigateTree` | as `navigateList` | Opens `a=t`. | no: no PF tree page | URL only: waits for the view, with no tree gestures |
| `navigateMap` | as `navigateList`, plus `geometryBinding`, `refreshTimeInSeconds`, `showRefreshControls` | Opens `a=m` with `&b=<geometryBinding>`. `geometryBinding` is required unless a model is named. The two refresh attributes are accepted and ignored. | yes | URL only |
| `navigateCalendar` | as `navigateList`, plus `startBinding`, `endBinding` | Opens `a=c`. The bindings are accepted and ignored. | no: no PF calendar page | URL only |
| `navigateLink` | `href` or `text` (exactly one), `exact`, `window` | With `href`, opens an absolute URL as is, or otherwise a URL relative to the base URL. With `text`, clicks the first displayed link (`<a>`), in page order, whose visible text contains the text (case-sensitive), such as a link in a blurb; with `exact="true"`, the link's visible text, trimmed, must equal the text. No match fails the step with the page's link texts. `exact` with `href` fails the step. Without `window`, a link that opens a new window (a `target` other than `_self`, `_top` or `_parent`) fails the step, and the top context, if any, loses its document and view type: push a context afterwards if later steps need one. With `window="new"`, `text` follows a link that opens a new tab or window, such as a report or a `target="_blank"` link, and `href` opens the URL in a new tab; the step waits for the new window's page (a PDF or other non-HTML page counts once the browser shows it) and the later steps run in that window, which starts with no contexts (see [Contexts](#contexts)). A link that loads its page in the same window, or opens no window, then fails the step. | yes | yes; with `text`, if the link leads to another page the step waits for it to load, then for SmartClient to settle |
| `closeWindow` | none | Closes the window that `navigateLink window="new"` opened (or that its page closed already) and returns to the window that opened it, then waits for its page. The closed window's contexts are dropped and the opener's are back as they were. Windows nest. In the window the automation started in, the step fails: there is no window to close. | yes | yes |
| `navigateBack` | none | Goes back to the previous page, as the browser's Back button does, and waits for it (and for SmartClient to settle); a back to an earlier fragment of the same page counts once the URL changes. No earlier page in the window's history fails the step. The top context, if any, loses its document and view type, as after `navigateLink`: push a context for the page. | yes: PF views are pages, so back returns to the previous view | yes: SmartClient opens views inside one page, so back returns to the previous page load (a navigate step, a link or a sign in), not to the previous view |
| `refresh` | none | Reloads the page, as the browser's Reload button does, and waits for it (and for SmartClient to settle). Values that were not saved are lost. The contexts are unchanged. | yes | yes: the reload shows the view the page's URL names, which is the last page load's; after menus, zooms or New, pop or push contexts to match |
| `navigateMenu` | `module`\*, `item`\* | Clicks through the rendered menu, then sets the context as the equivalent navigate step would. `item` is the menu item's name, or its shown label. Use `/` to qualify it with group names, for example `Security Admin/Users`. | yes; tree and calendar items fail | yes; fails if a window covers the menu |
| `testMenu` | `module`\*, `item`, `present` | Asserts that the module, or an item of it, is shown (`present` true or absent) or not shown (`false`). `item` is named as for `navigateMenu`. | yes | yes |

### Contexts

| Element | Attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `pushListContext` | `module`\*, `document`, `query`, `model`, `uxui`, `userAgentType` | Pushes a list context without touching the browser. | yes | yes |
| `pushEditContext` | `module`\*, `document`\*, `createView`, `uxui`, `userAgentType` | Pushes an edit context without touching the browser. Use `createView="true"` for a document whose create view differs from its edit view. | yes | yes |
| `popContext` | | Pops the top context. | yes | yes |
| `clearContext` | | Empties the context stack. | yes | yes |

`uxui` and `userAgentType` on the push steps default to the automation's.

### Data entry

| Element | Attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `tabSelect` | `path`\* | Selects a tab by its title. | yes; title only, so nested tabs with the same title clash | yes; `Outer::Inner` selects each tab in turn |
| `dataEnter` | `binding`\*, `value`\*, `navigateToWidget`, `match` | Enters the value into the first displayed, enabled widget for the binding; see [Values](#values). Fails if no widget can take it. `navigateToWidget` is accepted and ignored: the executors always scroll the target into view. | yes; after `dataGridNew` or `dataGridEdit` on an inline grid, a binding that is one of the grid's columns is that row's cell (see `dataGridEdit`) | yes; after `dataGridNew`/`dataGridEdit` on an inline grid, bindings are tried as the grid's columns first |
| `dataEnter match` | `index` (default), `code`, `label` | How the value names a combo or radio option: its position, its code or its label. A code or label must name exactly one option. `code` and `label` fail on any other widget. Prefer `code`: labels change with the language, and positions change when options are added. | yes: the option's value or its label as the page shows them (a combo's empty first entry counts) | yes: the option's position is found from the item's options, then it is chosen as with an index |
| `testDataEnter` | `fixture` | Builds a bean with `DataBuilder` (the named fixture, or the `sail` fixture), then enters its values into every scalar widget of the view. Membership widgets are skipped. | yes | yes |
| `upload` | `binding` or `action` (exactly one), `file`\*, `testSuccess` | Uploads a file from the **test** classpath (for example `sail/files/sail-image.png` from `skyve-war/src/test/resources`). With `binding`, it uses the content widget's upload page, and the widget must hold content afterwards. With `action`, it presses the upload action's button, chooses the file and submits it; in SmartClient, `action` can also name a BizPort import action, whose import page (`bizImport.xhtml`) the step drives the same way. An upload action's page that succeeds, and an import page whose import has no problems, close themselves and show their messages in the view's growl, which `testMessage` can check; one with problems (warnings too) stays open, so an import that warns needs `testSuccess="false"`. When the upload page opens the chosen file in its image editor, as it does for an image field, the step presses the editor's Upload button (`#crop`), which uploads it. Otherwise it presses the file list's Upload button. With `testSuccess="false"`, the upload may be refused: the step does not check that the widget holds content or that no error shows. A refusal shown on the upload page is kept, and the upload page is closed with its close button, as a user does after reading it. A following `<testFailure message="..."/>` then checks the refusal, wherever it shows: on the upload page or in the view. | yes; in the image editor, it waits for the cropper before pressing Upload | yes |
| `lookupDescriptionAutoComplete` | `binding`\*, `search`\*, `pick` | Types the search text into the lookup and picks the first suggestion. With `pick`, it picks the first suggestion, in the order shown, that contains the text (case-sensitive). Fails if nothing matches. | yes | yes; only the rows the drop-down has fetched are searched. After `dataGridNew`/`dataGridEdit` on an inline grid, a column of the binding is used first, as for `dataEnter` |
| `lookupDescriptionPick` | `binding`\*, `row` or `rowContaining` (exactly one) | Opens the lookup's drop-down and picks the zero-based row, or the first row, in the order shown, that contains the text (case-sensitive). | yes; `rowContaining` sees only the rows the drop-down shows | yes; `rowContaining` sees only the rows the drop-down has fetched. After `dataGridNew`/`dataGridEdit` on an inline grid, a column of the binding is used first, as for `dataEnter` |
| `lookupDescriptionNew` | `binding`\* | Opens New on the lookup and pushes the related document's context. | no: PF lookups have no New | yes |
| `lookupDescriptionEdit` | `binding`\* | Opens Edit on the lookup and pushes the related document's context. | no: PF lookups have no Edit | yes |

### Actions

Every action step takes `testSuccess`. Unless it is `false`, the step checks
afterwards that no error is shown. Set it to `false` when the next step is a
`<testFailure/>`.

`confirm` answers the confirmation dialog and any server-side questions the
action raises, in turn. These are located by their role, not their caption.

- `confirm="true"` or absent answers positively (Yes, OK or Continue) if
  something asks. It passes if nothing asks.
- `confirm="false"` answers negatively (No or Cancel). It fails if nothing
  asks. A declined step keeps its context and makes no success check.

| Element | Attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `action` | `name`\*, `confirm`, `testSuccess` | Presses the view's button for the action. | yes; an upload action only opens its upload page, which stays open: use `<upload action="…"/>` | yes; an implicit Upload action fails: use `<upload action="…"/>`; a BizPort import only opens its import page: use `<upload action="…"/>` |
| `save` | `confirm`, `createView`, `testSuccess` | Presses Save. `createView` sets the context's view type for what follows: `true` for create, `false` for edit. | yes | yes |
| `ok` | `confirm`, `testSuccess` | Presses OK, then pops the context once the view has closed. | yes | yes |
| `cancel` | `testSuccess` | Presses Cancel, then pops the context once the view has closed. | yes | yes |
| `delete` | `confirm`, `testSuccess` | Presses Delete, then pops the context once the view has closed. | yes | yes |
| `remove` | `confirm`, `testSuccess` | Presses Remove in a zoomed-in child view, then pops the context once the view has closed. | yes | yes |
| `zoomOut` | `confirm`, `testSuccess` | Presses Zoom Out, then pops the context once the view has closed. | yes | yes |
| `zoomIn` | `binding`\*, `testSuccess` | Presses the zoom-in button of an association, then pushes the related document's context. If the zoom is refused, for example by validation with `testSuccess="false"`, it stays in the view and pushes nothing. | yes | yes |

If a closing step is declined, or is refused with errors (expected with
`testSuccess="false"`), its view stays open and its context is kept, so the
script can carry on in that view. A save that is declined or refused keeps its
view type.

A view opened by URL (`navigateEdit`) has no Delete, OK or Cancel buttons:
Skyve renders it as the only view (`onlyView`), which is by design. To exercise
them, reach the view from a list (`listGridZoom`, `listGridNew`) or by zooming
in.

### Grids

Row steps take exactly one of `row` and `rowContaining`. `row` is zero-based.
`rowContaining` picks the first row, in the order the grid shows its rows,
that has a cell containing the text, compared case-sensitively. Matching sees
only the rows the browser has: the current page of a paged list. The list grid
steps identify the grid by `module`, `document`, `query` and `model`, and each
of these defaults from the current context.

| Element | Attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `dataGridNew` | `binding`\* | Adds a row. For a grid that is not inline, this opens the row's view and pushes its context. | yes; inline grids add in place, and the steps that follow address the new row's cells (it is added last), as for `dataGridEdit` | yes; inline grids start an inline edit |
| `dataGridZoom` | `binding`\*, `row` or `rowContaining` | Zooms into the row and pushes its context. | yes | yes |
| `dataGridEdit` | `binding`\*, `row` or `rowContaining` | Starts an inline edit of the row. | inline grids only, with no gesture (the cells are inputs). The following `dataEnter` (also with `match`), `testValue`, `lookupDescriptionPick` and `lookupDescriptionAutoComplete` steps address the row's cells: a binding that is one of the grid's columns means only the row's cell (a cell that is not on the page fails the step; the view's widget of the same binding is not used), and any other binding means the view's widget. Steps that do not touch the page (`comment`, `pause`, `captureValue`, `testWidget`, `testMessage`, `testSuccess`, `testFailure`, `testMenu`) keep the row; any other step ends it, as in SmartClient, including `captureCell` and `testGridRows` (which read the grid's saved rows), `captureTitle` and `testDataEnter`. `rowContaining` also reads the values of the row's inputs. A `row` past the grid's last row fails the step (a data grid shows all its rows: it has no pages). Other grids have no row edit gesture: use `dataGridZoom` | yes; the following `dataEnter`, `testValue`, `testWidget`, `lookupDescriptionPick` and `lookupDescriptionAutoComplete` steps address the row's columns, and any step that touches the page ends the edit |
| `dataGridRemove` | `binding`\*, `row` or `rowContaining` | Removes the row from the collection. The record itself is not deleted. | yes | yes |
| `dataGridSelect` | `binding`\*, `row` or `rowContaining` | Selects the row without zooming. | only on grids with a `selectedIdBinding`; on other grids a selection zooms | yes |
| `dataGridMove` | `binding`\*, `row` or `rowContaining`, `to`\* | Drags the row of an ordered data grid to the zero-based position `to`, counted in the rows as shown, with a real drag-and-drop gesture. The rows are numbered again in their new order, which a save keeps. Fails on a grid that is not ordered (its rows cannot be dragged) and when `to` is past the last row. The context is unchanged. | yes: the row is dragged by its drag handle, and the server reorders the collection at once (`rowReorder`) | yes; it ends any inline edit first |
| `listMembershipMove` | `binding`\*, `row` or `rowContaining`, `to`\* | Drags a member of an ordered list membership to the zero-based position `to` in its member list, counted in the members as shown, with a real drag-and-drop gesture. `row` is the member's position in the member list; `rowContaining` is text its description contains (case-sensitive). The members are numbered again in their new order, which a save keeps. Fails on a membership that is not ordered and when `to` is past the last member. The context is unchanged. | yes: the member is clicked, then its pick list's move up or down button (shown for an ordered membership) once per position | yes; it ends any inline edit first |
| `dataGridLink` | `binding`\*, `row` or `rowContaining`, `text`\*, `confirm`, `testSuccess` | Clicks the first displayed link in the row whose visible text contains `text` (case-sensitive), such as a "Revoke Access" link in every row. A link that runs an action is pressed as an [action step](#actions) presses its button: `confirm` answers its confirmation and questions, and the step checks for errors unless `testSuccess="false"` or it was declined; the view and its context stay. Any other link is followed as `navigateLink` follows one: the top context loses its document and view type. Which kind a link is comes from the view's metadata: the grid's links whose shown value contains the text (or every link of the grid if none does) all have an action reference. No such link in the row fails the step, listing the row's links. | yes; a click on a row's link does not select the row, so it works on a grid that zooms when a row is selected | yes |
| `listGridNew` | `module`, `document`, `query`, `model`, `createView` | Presses New and pushes the new document's context. | yes; on a Vue list grid, its toolbar's New button, or the floating one a list view shows above its paginator | yes |
| `listGridZoom` | as `listGridNew` without `createView`, plus `row` or `rowContaining` | Opens the row and pushes its context. | yes; on a Vue list grid, the row's View Detail button, or a click on the row when the grid zooms on a row click | yes |
| `listGridSelect` | as `listGridZoom` | Selects the row without opening it. | only on grids with a `selectedIdBinding`. On a Vue list grid, it clicks the row. A row that already shows as selected is clicked twice, to unselect and select it: the grid restores its selection by design, without running the selected action. The step fails if the row does not show as selected afterwards. | yes |
| `listGridFilter` | `module`, `document`, `query`, `model`; `column`\*, `value`, `operator` | Filters a column, as a user does in the grid's column filters. `column` is the column's binding. `operator` is `contains` (the default), `startsWith`, `equals`, `notEquals`, `lessThan` or `greaterThan`. Filters on different columns are ANDed, and a new filter on a column replaces its old one. Without `value`, the step clears that column's filter; `operator` then fails the step. | yes; see [Filtering lists](#filtering-lists) | yes; see [Filtering lists](#filtering-lists) |
| `listGridClearFilter` | `module`, `document`, `query`, `model` | Clears every column filter. | yes: Clear in each filtered column's menu (Vue); in a data table it deletes each typed filter's text, chooses each combo filter's empty option and unsets each check box | yes: the toolbar's Clear filter button, which clears the filter row and the advanced filter |
| `listGridSort` | `module`, `document`, `query`, `model`; `column`\*, `descending` | Sorts by the column alone, ascending unless `descending="true"`. Sort before a `rowContaining` when more than one row could match. | yes: clicks the column title until it alone shows the direction. PrimeFaces ignores a sort click on an empty data table, so that fails | yes: clicks the column header, once for ascending and again to reverse |
| `listGridTool` | `module`, `document`, `query`, `model`; `tool`\* | Presses a list grid tool that is not a view action, as a user does with the grid's toolbar. `tool` is `refresh`, which fetches the grid's rows again with its filters and sort (rows added elsewhere show up), or `clearSelection`, which deselects the selected rows (and so clears the grid's `selectedIdBinding`); the schema rejects any other value. The context is unchanged. | no: neither the Vue list grid nor the PrimeFaces data table has a Refresh or Deselect tool, so the step fails saying so; `<refresh/>` reloads the page, and its list grids with it | yes: the toolbar's Refresh button, then waits for the rows; the Deselect button, then checks that no row is selected. A toolbar without the tool fails the step |

A list step that names no `module`, `document`, `query` or `model` uses the
list the context shows: the one `navigateList` or a list menu item opened, with
its query or model. On an edit view, which has no such list, a step that names no
`module`, `document`, `query` or `model` means the view's own document, in both
renderers. Its module is the step's `module` when it has one, and otherwise the
view's module, so it agrees with the identifier `navigateList` gives. A `document` of
the view's own module works without a `module`. Name the
list when the view shows more than one, such as an edit view's list grids.

`listGridFilter` and `listGridSort` check `column` against the list's query
before they touch the page. A column that is not in the query, or that the
query says cannot be filtered or sorted, fails the step with the query's
columns. A model's columns are not checked. Filter or sort a list with more
rows than one page before you find a row in it: `rowContaining` sees only the
rows the browser has.

### Filtering lists

A filter without `operator` means `contains`, so filters on enum, boolean,
date and time columns need `operator="equals"` (or another operator the column
takes). Values are written the same way in both renderers:

- **Enum or constant domain:** the option's shown label exactly, or else its
  code exactly. The step fails, listing the `code=label` pairs, if neither
  matches or more than one option does.
- **Boolean:** `true` or `false`.
- **Date, dateTime, timestamp and time:** as `dataEnter` takes them for that
  field, which is the attribute's converter format. With the default
  converters: `07-Nov-2025`, `07-Nov-2025 15:38`, `07-Nov-2025 15:43:16` and
  `11:11`; with others, for example `06/05/2026 02:47 PM` (`MM_DD_YYYY_HH_MI`)
  or `Jun-05-2026` (`MMM_DD_YYYY`). A date time or timestamp whose converter
  shows only the date (`*_DateTime`, `*_Timestamp`) is filtered by the whole
  local day in both renderers: `equals` is that day, `notEquals` any other or
  none, `lessThan` before it and `greaterThan` after it. In SmartClient's advanced
  filter, `between` is after the start day and before the end day,
  `betweenInclusive` from the start day to the end day, and Match Any and Match
  None (and groups within them) combine these days; export, charts and Tag or
  Untag All use the same days as the rows shown.
- **Numbers:** as the column's cells show them, which is the converter's
  format: `1,234.56`, `12%` (a percentage converter reads it as 0.12, but
  `SimplePercentage` as 12), `-0:30` (`Decimal5TimeDuration`). `equals`
  compares the stored value exactly, so a value a cell shows rounded (`2.35`
  for a stored 2.345) or as a magnitude (`Decimal2DollarsAndCentsAbsolute`)
  is not found by what it shows: filter by what is stored (see
  [Known Limitations](#known-limitations)). In SmartClient's filter row, a
  value the column's converter refuses (`+5`, `1e3`, `$5` in a column that is
  not dollars) shows an error on the cell and the list is not filtered; in its
  advanced filter, such a value is not kept: the clause shows nothing and does
  not filter, or, for a range's start, it can show its previous value again
  and filter by that. `between` is exclusive at both ends and
  `betweenInclusive` inclusive, as SmartClient defines them, on the server too.
  A negation (`notEquals`, not contains, not in, and Match None of a positive
  condition) also lists the rows with no value in the column; Match None of a
  negation, or of `isBlank`, does not. Through an association this
  holds for lists built on a document query (see
  [Known Limitations](#known-limitations)).

A step whose operator the column cannot take fails and names the operators it
can take. Filter, clear and sort steps fail if an error message shows
afterwards.

| Column type | PF Vue list grid | PF data table | SC list grid |
|---|---|---|---|
| Text | `contains`, `startsWith`, `equals`, `notEquals`; all ignore case | `contains` only, as the server decides (also for a variant domain's description and an association's business key) | `contains` in the filter row (ignores case); the others in the advanced filter (`contains` and `startsWith` ignore case) |
| Number | `equals`, `notEquals`, `lessThan`, `greaterThan` | `equals` only | `equals` in the filter row; the others in the advanced filter, where the value is read as the column's field reads what a user types (`1,234.56`, `12%`; signed dollars, `-7.50`, for `Decimal2DollarsAndCentsAbsolute`) |
| Enum, constant domain | `equals`, `notEquals`, from the menu's drop-down | `equals`, from the filter's combo | `equals`, from the filter row's select |
| Boolean | `equals`, `notEquals`, with the three-state check box | `equals`, with the filter's check box | `equals`, with the filter row's three-state check box |
| Date, dateTime, timestamp | `equals`, `notEquals`, `lessThan` (Before), `greaterThan` (After) | `equals` only | `equals` in the filter row; `notEquals`, `lessThan` and `greaterThan` in the advanced filter |
| Time | `equals` | `equals` only | `equals` in the filter row when the list shows the column; `equals`, `notEquals`, `lessThan` and `greaterThan` in the advanced filter, for a shown or hidden column |
| Association | as text, on its business key | as text | `equals`, by the related record's description, from the filter row's select. Use a column through the association, such as `selection.description`, for `contains` |
| Variant domain (text, number or association) | `contains` and `notEquals` (the menu's Contains and Not Contains), matched against the values' descriptions; `startsWith` and `equals` fail the step | `contains` only, on the description | `contains` in the filter row and advanced filter, on the description |

**PF details.** The Vue list grid uses each column's filter menu. A new filter
on a column that already has one presses Clear first. A variant domain column's
menu offers only Contains and Not Contains. The step fails on a
column the grid does not show (show it with the column chooser first) and on a
grid whose toolbar shows Match Any, because its filters are ORed. A Vue grid's
filter calendar takes the column's converter format, so the harness types the
value as written (read and written again by the converter: `5/6/2026` is typed
`05/06/2026`). A number column's filter is a text field that sends the text as
typed. A data table filters each column one way, chosen by the server; the step
opens the filter row with Toggle filters when it is hidden. A data table's text
filter is typed over (select all, then the value), and the step waits until
the table has answered a filter request carrying the typed text, or no text
when it deletes the filter. PrimeFaces filters on the select-all key up too, so
on a slow machine a request carrying the old text can be answered first; that
answer does not end the step.

**SC details.** The filter row is used for the operators it applies:
`contains` on text, `equals` on anything else, and clearing. Other operators,
and columns the row does not show, use the advanced filter. Its toggle and
Filter button are clicked, but the clauses are set through the filter
builder's API, as a saved snapshot sets them; the field, operator and value
pickers are not clicked. The filter row's existing filters become clauses. The
grid then stays in advanced filtering until the view is opened again, so later
filters on it are clauses too. An association `equals` fails once the grid is
in advanced filtering, because that hides the row.

**Engine executor details.** `SailEngineExecutor`, which runs a script through
the agent engine with no browser, reads a list view's list with the agent's
`query` tool and a list grid on an edit view with its `rows` tool. A filter,
sort or clear reads the list once, so a column the list cannot filter or sort
by fails the step with the engine's reason, and is then kept for that list
(by its query, document or model, as the step names it) and applied to every
later read of it: `testGridRows`, `listGridZoom`, `listGridSelect` and
`captureCell`. Filters of different columns must all match, a new filter on a
column replaces its old one, a filter with no value clears its column, and a
sort is by one column, as a click on its title sorts. A value is read as the
column's display text, with the attribute's converter, and compared as typed
(not rounded to what a cell shows); an option by its label, else its code; a
variant domain by its values' descriptions, with `contains` and `notEquals`
(Not Contains) only, as both browsers filter one; a date time shown as a date
by the whole local day, with `equals`, `lessThan`, `greaterThan` and
`notEquals` (`contains` and `startsWith` fail the step, as on any date).
`notEquals` lists the rows with no value, as both browsers do; on a date time
shown as a date it is outside the day or no value, which the agent's tools
take as one term with the day's date. `listGridTool`'s `refresh`, and
`clearSelection` on a list view, read the list again and change nothing;
`clearSelection` on a list grid of an edit view is the agent's `select` with no
row, which clears the grid's selected id binding and runs its selected
handlers, as SmartClient's Deselect does. A menu's list of a list model is read
with `query`, by its document and model. Not supported yet: a filter that would
give a list more than 20 filter terms, the most the agent's `query` and `rows`
tools take (a day is one term, but a variant domain's `notEquals` is a term
for each value whose description contains the text; a browser has no such
limit): the step is not supported and the list keeps its filters. `dataEnter` stores a number as its
field shows it, as the browsers do once the form is saved again (2.345 typed
into a two decimal places field is 2.35; see
[Known Limitations](#known-limitations)). Typed into a date time shown as a
date, the day is stored at local midnight, even when it is the day the field
already has: SmartClient keeps the field's time then, and PrimeFaces stores
midnight on any save of the form, as it reads every field's shown text; a
field the script does not type keeps its time, as in SmartClient.

### Assertions

Assertions follow the [test strategy](#test-strategies-and-failure-reports).
Under None, they are skipped. `testScript` is an assertion written in
JavaScript; see [Scripts and calls](#scripts-and-calls).

| Element | Attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `testValue` | `binding`\*, `value`\* | Asserts that the widget shows the value; see [Values](#values). | yes | yes |
| `testSuccess` | | Asserts that no error message, growl or field error is shown. Information messages do not count. Straight after a login, it asserts that the login succeeded; straight after an `upload testSuccess="false"`, that the upload was not refused. Anywhere else, it also fails when the browser shows the sign in page (signed out), except straight after a `<logout/>` ([Remember me and signed out](#remember-me-and-signed-out)). | yes | yes |
| `testFailure` | `message` | Asserts that an error is shown and, if `message` is given, that the error contains it. Only errors count: error messages and growls, field errors, and in SC the Problems dialog. Straight after a login, it asserts that the login was rejected. Straight after an `upload testSuccess="false"`, a refusal on the upload page counts too. | yes | yes |
| `testMessage` | `contains`\*, `type` (`info`, `warning`, `error`) | Asserts that a growl or message containing the text, case-sensitively, is shown. With `type`, the message must have that severity. Unlike `testSuccess`/`testFailure`, it sees information and warning messages too. | yes: global messages, growls and field messages | yes: `isc.say` is info, `isc.warn` is warning, the Problems dialog and field errors are error, and growls go by their class |
| `testGridRows` | `binding`, or `module`/`document`/`query`/`model`; `rowContaining`, `minRows`, `maxRows`, `timeoutMillis` | Counts the rows, or only those containing the text, and asserts `minRows ≤ count ≤ maxRows`. An absent `minRows` means 0 and an absent `maxRows` means no maximum. With neither, the step asserts at least one row. `maxRows="0"` asserts absence. `binding` (a data grid) cannot be combined with the list attributes. With `timeoutMillis`, the grid is reloaded from the server and recounted every second until the bounds hold or time runs out. Use it to wait for a server job. A timed step still waits under None. | yes; a Vue list grid refetches its rows as it does after an ajax update, and the step waits for that fetch | yes; only list grids are reloaded |
| `testScript` | script text; `message`, `timeoutMillis` | Asserts that the script returns a truthy value. The body is an `async` function body, polled every 250 ms until it holds or `timeoutMillis` passes. Without `timeoutMillis` it runs once. A run that throws counts as false. The failure is `message` (with `{run}` and `{var:name}` substituted), else `<testScript /> did not hold:` and the script's first line. It only reads: it does not wait for the page to settle. See [Scripts and calls](#scripts-and-calls). | yes | yes |
| `testWidget` | exactly one of `binding`, `action`, `tab`; `visible`, `enabled` | `visible="true"` asserts the target is shown. `visible="false"` asserts it is hidden or not rendered. `enabled` asserts it is shown and is, or is not, enabled. With neither, the step asserts visible. `visible="false"` cannot be combined with `enabled`. `tab` is a tab path as for `tabSelect`. | yes | yes |

`testMenu` is listed under [Navigation](#navigation).

### Other steps

| Element | Content or attributes | Semantics | PF | SC |
|---|---|---|---|---|
| `comment` | text | Written to the trace, with `{run}` and `{var:name}` substituted. Does nothing else. | yes | yes |
| `execute` | JavaScript text; `variable` | Runs the script in the browser page, as the body of a function that gets the `sail` argument. Use it sparingly: it bypasses what SAIL is testing. With `variable`, the result is kept for `{var:name}`. An empty body fails the step. See [Scripts and calls](#scripts-and-calls). | yes; then waits for any request or page load that `execute`, `executeAsync` or `call` started | yes; checks for open dialogs first, then waits for SmartClient to settle |
| `executeAsync` | JavaScript text; `timeoutMillis`, `variable` | Runs the script as the body of an `async` function, so `await` works, and waits for it to settle, for up to `timeoutMillis` (default `sail.timeoutSeconds`). A rejection fails the step. With `variable`, the result is kept. | yes; then waits as `execute` does | yes; checks for open dialogs first, then waits for SmartClient to settle |
| `waitFor` | JavaScript text; `timeoutMillis` | Polls the script, an `async` function body, every 250 ms until it returns a truthy value. A poll that throws counts as false. It is a wait, not an assertion: when `timeoutMillis` passes, the step throws, under every strategy, None included, as a timed `testGridRows` does. It only reads: it does not wait for the page to settle. | yes | yes |
| `call` | `className`\*, `variable`; `<parameter name value/>` children | Runs the handwritten Java class, a `SailCall`, in the test JVM, for what a script cannot do in the page. See [Scripts and calls](#scripts-and-calls). | yes; then waits as `execute` does | yes; checks for open dialogs first, then waits for SmartClient to settle |
| `testScript` | script text; `message`, `timeoutMillis` | An assertion written in JavaScript; it follows the test strategy and is listed under [Assertions](#assertions). | yes | yes |
| `pause` | `millis`\* | Sleeps. This is a last resort, for when no observable condition exists: see [Synchronisation Rules](#synchronisation-rules). The kitchen sinks pause once, for 100 ms, only to test the op-code. | yes | yes |
| `captureValue` | `binding`\*, `variable`\*, `pattern` | Keeps the value the widget shows in a variable for `{var:name}`; see [The run token and variables](#the-run-token-and-variables). It is not an assertion, so it runs under every strategy. | yes | yes |
| `captureCell` | `variable`\*, `column`\*, `row` or `rowContaining`, `binding` or `module`/`document`/`query`/`model`, `pattern` | Keeps the text a grid cell shows: the cell in the column whose binding is `column`, of the row. The grid is a data grid named by `binding`, or a list grid named as the [grid steps](#grids) name it, each attribute defaulting from the context; `binding` cannot be combined with the list attributes. A list grid's column is checked against its query first. A cell's input (an inline grid) reads as its value. | yes: a data table's column by its header, a Vue list grid's by its title; the title a card layout repeats in a cell is left out | yes: the grid field of the sanitised binding |
| `captureTitle` | `variable`\*, `pattern` | Keeps the title the current view shows. | yes: the template's title | yes: the view's header (a list view's too) |

## Test Strategies and Failure Reports

| Strategy | A failed assertion | A step that throws | At the end |
|---|---|---|---|
| `Assert` (or absent) | Stops the run | Stops the run | |
| `Verify` | Is recorded; the run continues with the next step | Is recorded; the run continues with the next interaction. The interaction's `<after>` still runs, and the context stack is cleared. | Throws if anything was recorded, listing every failure |
| `None` | Assertions are not made | Stops the run | |

Assertions are `testValue`, `testSuccess`, `testFailure`, `testMessage`,
`testGridRows`, `testWidget`, `testMenu`, `testScript`, a `call` that throws an
`AssertionError`, and the implicit success check after actions. A step throws when it cannot do what it says: its widget is missing,
disabled or covered, a row is missing, nothing asks for a `confirm="false"`
step, or a wait times out. Steps the renderer does not support also throw.

Every failure is an `AssertionError`, so it fails the test. Its message names
the interaction, the step's number within it, the step as XML, the reason and
the page URL:

```text
Interaction "Contacts: create and find" step 4 <save />: expected no error messages after [save] but found: ... [at http://localhost:8180/skyve/?a=e&m=admin&d=Contact]
```

In PF, the messages listed after "but found:" also include the page's script
errors, as `(page script errors: …)`. A script error can stop a response from
being applied.

**Lost OS focus.** A headed browser can lose the OS focus to another window,
such as another headed browser, in the middle of a step. SmartClient then
closes an open pick list (its field blurs) and, when the focus comes back,
selects a text field's whole value, so the next key typed replaces it. To show
when this happened, the harness counts the page's `window` blur events
(`window.__sailBlurs`, installed in each page) before each step. When a step
fails and the count went up during it, the message gets, before the URL:

```text
...; the browser window lost the OS focus during this step (1 time); SmartClient closes an open pick list when its field loses the focus, ... [at ...]
```

If the window did not have the OS focus when the step failed
(`document.hasFocus()`), the message says so instead. A page loaded during
the step (as PF loads a page per view) starts a new count, so losses before it
are unknown and are not reported as none. Opening, closing or switching
windows (`navigateLink window="new"`, `closeWindow`, closing windows left open)
blurs pages, and a blur can arrive in the next step, so losses are unknown in a
step that changes windows and in the step after one. Focus moving into, within
or out of the page's frames (SmartClient's upload page, a rich text editor)
blurs the window it leaves while the browser keeps the OS focus, so a blur
counts only if the page no longer has the focus (`document.hasFocus()`) as it
fires; once a same-origin frame has the focus, its window's blur is what
counts. A page that is not HTML,
such as a PDF in the browser's viewer, has no count. This is a diagnostic only: it never
waits, retries or changes whether a step passes, and if the probe itself fails
it says nothing.

Under Verify, the message starts with `SAIL automation failed with N failure(s):`
and lists one failure per line. Each failure from a step that threw is also
attached to the `AssertionError` as a suppressed exception, with the original
exception as its cause, so the test report shows its stack trace; the trace
shows the cause chain and the harness frames. Nothing is only logged: a script
never prints a failure and then passes.

Two [settings](#settings) help when a run fails:

- `-Dsail.testStrategy=Verify` overrides every script's strategy, so a single
  run lists all the failures. The value is matched ignoring case. An invalid
  value fails before any browser starts, with a message that lists the valid
  strategies.
  - A suite's set-up and restore members, and members with
    `lockTestStrategy="true"`, ignore the override and say so
    ([Suites](#suites)). Under Verify a failed precondition or backup would not
    stop the bracket, and under None nothing would be checked before the
    restore.
  - `PrimeFacesSailTestStrategyIT` refuses any override: it fails fast, naming
    where the override came from.
- `-Dsail.failureDir=<dir>` saves a screenshot (`.png`) and the page source
  (`.html`) for each failure, named `<member>-<run token>-NN-<interaction>-stepNN`,
  where `<member>` is the suite member's file (absent outside a suite) and `NN`
  counts the failures of one automation. The run token keeps apart the files
  of runs that share the directory, a [load run's](#load-testing) virtual
  users included. `sail.evidence` keeps them in
  `target/sail/failures` without naming a directory.

`PrimeFacesSailTestStrategyIT` runs one script under each strategy against the
kitchen sink, and checks that each strategy behaves as this table says.

## Adding SAIL to an Application

This section is for an application built on Skyve, such as one made with Skyve
Foundry. Skyve's own tests are set up in `skyve-war` already.

### The harness

The harness engine is the `skyve-sail` jar, package `org.skyve.sail` (with
`org.skyve.sail.browser`, `org.skyve.sail.call`, `org.skyve.sail.commands` and
`org.skyve.sail.commands.impl`). An app adds it as one
dependency, at test scope, with the version Skyve has:

```xml
<dependency>
	<groupId>org.skyve</groupId>
	<artifactId>skyve-sail</artifactId>
	<version>${skyve.version}</version>
	<scope>test</scope>
</dependency>
```

Keep `<scope>test</scope>`. The jar carries Selenide, Weld, JUnit and the rest of
the [dependencies](#dependencies) at compile scope so that they reach the app
at test scope. At compile scope they would go into the WAR.

Declare it after `skyve-web`. Maven settles a tie between two equally deep
versions by declaration order, and a version that a test dependency wins still goes
into the WAR when a compile dependency needs the same library. Declared first, it
gives Selenide's newer commons-io to the WAR.

The test bases are not in the jar. They are source in `skyve-war/src/test/java/util`:
the H2 bases (`InternalBaseH2Test`, `AbstractH2Test`, `AbstractDomainTest` and the
rest), `AbstractPrimeFacesInterpretedSail` and the other two SAIL bases.
`skyve:assemble` copies them into the app's `src/test/java/util` with the rest of the
Skyve template, and changes the customer in `util.InternalBaseH2Test` to the app's
customer, so the views are built for it. The bases are the app's to customise: the
SAIL bases decide how the browser user is built, and several of their methods are
`final`, so a change is made in the app's copy. Assemble keeps its usual rule for
`util`: it deletes every file under the app's `src/test/java/util` before it copies,
so back up a changed base first and merge Skyve's changes back as usual. Bases
refer only to `org.skyve.sail`, Skyve's main code and each other.

- Do not edit the harness engine in an app. It is a jar. Fix it in Skyve instead.
- Keep the app's own tests and calls out of `util`, for example in a `sail`
  package.
- The jar's tests are in Skyve's repository and do not run in an app's build.
  They are in `skyve-sail/src/test/java/org/skyve/sail/**` when they need nothing
  from `skyve-war`, and in `skyve-war/src/test/java/org/skyve/sail/**` (same
  package) when they need its metadata (such as `schemas/*.xsd`, for tests that
  parse SAIL), H2 or a Skyve server. Two tests guard the split:
  `sail.HarnessSelfContainedTest` (skyve-war) fails when a base in `util` uses more
  than `org.skyve.sail`, Skyve's main code and other `util` classes, and
  `org.skyve.sail.SailSelfContainedTest` (skyve-sail) fails when the jar's main
  source or resources refer to `util` or `modules`.

### Dependencies

Adding `skyve-sail` is all an app needs. It brings these test-scope dependencies,
so an app does not list them, and need not pin them:

- `skyve-web` and `skyve-ext`;
- Selenide (`com.codeborne:selenide`), the browser driver;
- Mojarra (`org.glassfish:jakarta.faces`), for the PF executor's component trees;
  without it the harness fails with `ClassNotFoundException: com.sun.faces.util.Util`;
- JUnit 5 (`org.junit.jupiter:junit-jupiter-engine`);
- Weld (`org.jboss.weld.se:weld-se-core`), CDI for Skyve on H2 in the test JVM;
- Jakarta Mail (`org.eclipse.angus:jakarta.mail`) and Expressly
  (`org.glassfish.expressly:expressly`), the mail and EL implementations;
- `org.springframework:spring-test`, mocks for the OmniFaces CDI bootstrap;
- `org.junit.vintage:junit-vintage-engine`, with JUnit 4.13.2, Hamcrest 1.3 and the
  JUnit 4 runner, which the assembled `AbstractH2TestForJUnit4` and
  `AbstractDomainTest` need.

H2 comes through `skyve-ext`.

Their versions come from Skyve's root `pom.xml`, through the jar's parent. An app's
own pin of one of them is harmless to keep: the app's declaration wins. Removing the
pins is optional, and it changes which version Maven picks where several are on offer
(the nearest wins). An app that removes them should build its WAR before and after,
and compare `WEB-INF/lib`. In one app, an older commons-lang3 from wiremock broke
compilation until it was excluded, and commons-io fell from 2.21.0 to 2.11.0. Weld and
JUnit do not reach the WAR when the pins go: `skyve-web`'s Weld is optional, and
`skyve-ext` excludes the JUnit and `jackson-core` that h2gis brings.

### Where scripts go

| Location | Test call | Maven setup |
|---|---|---|
| `src/test/resources/sail/**` | `sailResource("sail/contacts.xml")` | None |
| Beside the tests, `src/test/java/sail/**/*.xml`, as `skyve-war` does | `sailResource("sail/contacts.xml")` | The test resource below |
| Any file | `sailFile("src/test/java/sail/contacts.xml")` | None, but the path is relative to the directory Maven runs in |

Declaring `testResources` replaces Maven's default, so repeat
`src/test/resources`:

```xml
<testResources>
	<testResource>
		<directory>src/test/resources</directory>
	</testResource>
	<!-- SAIL scripts live beside the SAIL tests that run them -->
	<testResource>
		<directory>src/test/java</directory>
		<includes>
			<include>sail/**/*.xml</include>
		</includes>
	</testResource>
</testResources>
```

To catch schema errors in the unit build, add a test like
`sail.SailScriptsUnmarshalTest`, which finds each script's root with
`XMLMetaData.sailRootOfFile`, then unmarshals it with
`unmarshalSAILSuiteFile`, `unmarshalSAILScenarioFile` or `unmarshalSAILFile`.

### Keeping SAIL out of the build

A plain `mvn test` or `mvn verify` must never run SAIL tests: they need a
server, and they change its data.

- Name every SAIL test class `*SailIT`. Skyve's root pom excludes `**/*IT`
  from surefire; check that the app's pom does too.
- Failsafe is skipped unless `skipIntegrationTests` is `false`.
- Run SAIL tests through surefire with an explicit `-Dtest`, which overrides
  the exclusion, as in [Commands](#commands).
- Turn reruns off; see **Reruns** under [Running safely](#running-safely).
  Biz Hub Apps, whose pom fixes the rerun count, has a profile for it:

```xml
<!-- SAIL ITs: no reruns (a rerun repeats destructive steps); mvn -Psail-it -->
<profile>
	<id>sail-it</id>
	<build>
		<plugins>
			<plugin>
				<groupId>org.apache.maven.plugins</groupId>
				<artifactId>maven-surefire-plugin</artifactId>
				<configuration>
					<rerunFailingTestsCount>0</rerunFailingTestsCount>
				</configuration>
			</plugin>
		</plugins>
	</build>
</profile>
```

```bash
mvn -Psail-it test -Dtest='ContactsSailIT' \
	-Dsurefire.failIfNoSpecifiedTests=false \
	-Dsail.baseUrl=http://localhost:8180/myapp/
```

Run against a disposable server, set up as in
[A disposable server](#a-disposable-server) with the app's own datasource and
JSON. Turn off anything in the app that sends mail or posts to outside
services.

Skyve's own build has a fuller profile, `sail` in the root `pom.xml`, that runs
the ITs through failsafe by JUnit tag ([Commands](#commands)), and a generic
runner, `sail.SailRunIT`, for scripts and suites with no Java
([For BAs and testers](#for-bas-and-testers)). Neither is in the jar nor in `util`, so
`skyve:assemble` copies neither: an app that wants them copies `SailRunIT` into its
own `sail` package, tags its ITs, and adds a profile like Skyve's.

### A test class

A test extends one of the test bases in
[How the Interpreted Executors Work](#how-the-interpreted-executors-work).
Its constructor chooses the browser, whose user agent decides the UX/UI the
server renders (see [UX/UI and user agent](#uxui-and-user-agent)):

```java
package sail;

import org.junit.jupiter.api.Test;

import util.AbstractPrimeFacesInterpretedSail;
import org.skyve.sail.BrowserConfiguration;
import org.skyve.sail.BrowserConfiguration.Browsers;
import org.skyve.sail.Devices;

class ContactsSailIT extends AbstractPrimeFacesInterpretedSail {
	ContactsSailIT() {
		// The script declares uxui="tablet" userAgentType="tablet"
		super(new BrowserConfiguration()
				.browser(Browsers.chrome)
				.userAgentString(Devices.ipad.userAgentString));
	}

	@Test
	void contacts() {
		viewRoles("clerk", "admin.BasicUser"); // only for users with fewer roles
		sailResource("sail/contacts.xml");
	}
}
```

- **Phone:** add `.resolution(Devices.iphone.resolution.getWidth(),
  Devices.iphone.resolution.getHeight())` with `Devices.iphone`'s user agent,
  for `uxui="phone"`.
- **SmartClient:** extend `AbstractSmartClientInterpretedSail` with
  `new BrowserConfiguration().browser(Browsers.chrome)`, for `uxui="desktop"`.
  The script follows `<login/>` with `<switchMode/>`.
- `sailResource`, `sailFile` and `sailString` run a script from the classpath,
  a file or a string. `viewRoles` is described in [The test user](#the-test-user)
  and `variable` in [The run token and variables](#the-run-token-and-variables).
  Scenarios and suites use `AbstractInterpretedSailScenario` (see
  [Scenarios](#scenarios) and [Suites](#suites)).
- `settings()` is the test's code level of the [settings](#settings): every
  `-D` option can be set there, for a quick change without touching the
  command, e.g. `settings().timeoutSeconds(60)` in the constructor.
- Tag the class, as Skyve's ITs are: `@Tag("sail")`, and `smoke`, `admin`,
  `destructive`, `recording` or `performance` (a load test) where they apply
  ([For CI](#for-ci)).
- A failed step throws an `AssertionError`, so the test needs no assertions of
  its own.
- An app with its own `router.DefaultUxUiSelector` may route users by role.
  Check what it gives the user agent and each user the scripts sign in as.

## Running the Tests

### A disposable server

SAIL ITs save, delete, back up, restore and truncate data. Run them only
against a server whose data you can throw away, and never against your
development server.

1. Build the war and the content add-in without running tests. `-DskipTests`
   still runs some skyve-war tests, so use `-Dmaven.test.skip=true`:

   ```bash
   mvn -pl skyve-war,skyve-content -am package -Dmaven.test.skip=true
   ```

2. Make a private WildFly standalone base: a new directory holding a copy of
   the `standalone/configuration` of a WildFly that is configured for Skyve.
   Start it with `-Djboss.server.base.dir=<base>` and a port offset
   (`-Djboss.socket.binding.port-offset=100` serves on 8180), so it cannot
   collide with your usual server on 8080. Point its `java:/SkyveDB` H2
   datasource at a new database file.
3. Deploy `skyve-war` with a `skyve.json` copied from `skyve-war/config/skyve.json`,
   changed as follows:
   - `content.directory`: a new, empty directory;
   - `url.server`: the private port;
   - `environment.accessControl`: `false`. The kitchen sink fixtures have no
     menu items, so access control answers "Forbidden" for them.
   - `environment.showSetup`: `false`. Otherwise admin's first sign in goes to
     the setup page.
   - `environment.jobScheduler`: `false`. The suites expect it off.
   - `sail.recording`: `true`, only for the ITs tagged `recording` (the two
     recorder round trips and `SmartClientServerRolesSailIT`). The other ITs do
     not mind it.
   - Keep `environment.identifier` non-null and the `bootstrap` section as it
     is (`admin`/`admin`, customer `demo`). The bootstrap user is not created
     in a production environment.
4. Copy the `skyve-content` add-in zip, built in step 1 under
   `skyve-content/target`, into `<content directory>/addins/`. The bootstrap
   user is created only after the content manager starts, which needs the
   add-in. Without it, every sign in fails.
5. Start the server and sign in once as `admin`/`admin` to check it.

To reset the server, stop it, delete the H2 database file and the content
directory (including backups), and start it again.

### Commands

The `sail` profile in the root `pom.xml` runs the SAIL ITs through failsafe, by
JUnit tag, with no upstream unit tests, no reruns and one fork:

```bash
mvn -pl skyve-war -am verify -Psail -Dsail.baseUrl=http://localhost:8180/skyve/
```

- `-Dgroups=smoke` (or `admin`, `recording`, ...) runs only the ITs with that
  tag, instead of every IT tagged `sail`; `-DexcludedGroups=destructive` leaves
  tagged ITs out. The tags are in the table below and in [For CI](#for-ci).
- One IT, or several, by name:
  `-Dit.test=KitchenSinkSuiteSailIT -Dfailsafe.failIfNoSpecifiedTests=false`.
  The second option is needed because the upstream modules have no such test.
- Evidence that a suite or `sail.evidence` asks for goes under
  `skyve-war/target/sail/`, and the reports under
  `skyve-war/target/failsafe-reports/`.

Without the profile, run the ITs through surefire with an explicit `-Dtest`.
The root pom excludes `**/*IT` from surefire, and an explicit `-Dtest`
overrides that exclusion. Failsafe is skipped by default
(`skipIntegrationTests`).

```bash
mvn -pl skyve-war -am test \
	-Dtest='PrimeFacesKitchenSinkSailIT,KitchenSinkSuiteSailIT' \
	-Dsurefire.failIfNoSpecifiedTests=false \
	-Dsurefire.rerunFailingTestsCount=0 \
	-DforkCount=1 \
	-Dsail.baseUrl=http://localhost:8180/skyve/
```

Name the ITs explicitly there: a pattern such as `*Sail*` also runs browser
ITs where you meant to run unit tests.

### The SAIL ITs

The ITs marked `org/skyve/sail` test the harness itself. They are in that package, in
Skyve's test source and not in the `skyve-sail` jar, so an app has none of them. The ones
that need no Skyve server (here `SelenideFocusProbeSailIT`,
`PrimeFacesSelenideClickSailIT`, `PasswordPromptSailIT` and `SailMediaPagesSailIT`) are in
`skyve-sail/src/test/java/org/skyve/sail/`; the ones that sign in to a server are in
`skyve-war/src/test/java/org/skyve/sail/`. Run a server-free one from `skyve-sail`, and its
evidence goes under `skyve-sail/target/sail/`:

```bash
mvn -o -pl skyve-sail -am verify -Psail -Dsail.baseUrl=http://localhost:1/skyve/ \
	-Dit.test=SelenideFocusProbeSailIT -Dfailsafe.failIfNoSpecifiedTests=false
```

A `-pl skyve-war -am -Psail` run includes them too.

| IT | Script | Renderer | Tags |
|---|---|---|---|
| `KitchenSinkSuiteSailIT` | `sail/kitchenSink/kitchensink.suite.xml`: the PF and SC conformance scripts, the PF row link script, the SC find script and two one-file scenarios; see [Kitchen sink: conformance](#kitchen-sink-conformance). It supplies `{var:password}` in code. | both | `sail` `smoke` |
| `PrimeFacesKitchenSinkSailIT` | the kitchen sink checks that need Java: a switch to SmartClient with PrimeFaces' user menu and `<switchMode/>` back (`switchModeFromSmartClient`), the find and option steps' failures (`unmatchedOptionsColumnsAndRowsFail`), and the window steps' and `listGridTool`'s failures (`windowAndToolFailures`) | PF, tablet | `sail` `smoke` |
| `ConvertersSuiteSailIT` | `sail/kitchenSink/converters.suite.xml`: a member per group of converters and renderer (`pf/pf-converters-*.xml`, `sc/sc-converters-*.xml`): entry in fields and inline grid cells, then Vue list grid and data table filters (PF) or list grid filters (SC); see [Kitchen sink: converters](#kitchen-sink-converters) | both, PF tablet | `sail` |
| `CockpitSuiteSailIT` | `sail/kitchenSink/cockpit.suite.xml`: the cockpit in each renderer (`pf/pf-cockpit.xml`, `sc/sc-cockpit.xml`): a push to the badge, docking, staying open across a page load, refused record links (SC), mark read; see [Kitchen sink: cockpit](#kitchen-sink-cockpit) | both, PF tablet | `sail` |
| `InboxSuiteSailIT` | `sail/kitchenSink/inbox.suite.xml`: the cockpit's Inbox tab in each renderer (`pf/pf-inbox.xml`, `sc/sc-inbox.xml`), filled by the kitchen sink's stand-in provider: a push fills it, Show more, inert text, overdue items, the three kinds of link and a bad one, a change seen in a second tab, a failing provider and Try again; `99-clear.xml` clears the inbox last, whatever failed; see [Kitchen sink: inbox](#kitchen-sink-inbox) | both, PF tablet | `sail` |
| `VueListGridSuiteSailIT` | `sail/kitchenSink/vueListGrid.suite.xml`: three members (`pf/pf-vue-list-grid-*.xml`) that drive the Vue list grid in an edit view and a list view with the list grid steps and the Vue list grid calls; see [Kitchen sink: Vue list grid](#kitchen-sink-vue-list-grid) | PF, tablet | `sail` |
| `SmartClientKitchenSinkSailIT` | inline scripts that check the find steps' failures (`findFailures`) and the window steps' failures (`windowFailures`) | SC | `sail` `smoke` |
| `KitchenSinkScenarioSailIT` | `sail/kitchenSink/scenario/scenario-1..3`: a scenario of three files (PF tablet, SC, PF tablet); the one-file scenario is a member of the kitchen sink suite | both | `sail` `smoke` |
| `PrimeFacesSailTestStrategyIT` | inline scripts, 3 tests, one per strategy; refuses a `sail.testStrategy` override | PF, tablet | `sail` `smoke` |
| `PrimeFacesFocusSailIT` | where a page puts the focus: a rerender low in a long view keeps the scroll and the focus; a loaded view focuses its first input | PF, tablet | `sail` |
| `PrimeFacesRequiredMessagesSailIT` | when required-field messages show: not when a view first renders, after a rerender without client validation or for an action with `clientValidation="false"`; only for an action with client validation. One inline script per UX/UI | PF, tablet, phone and external | `sail` |
| `PrimeFacesSelectMenuSailIT` | a select menu step ends only when its drop down has closed, even when the item was clicked while the drop down was still opening (its transitions are slowed); the focus PrimeFaces gives the menu at the end of the closing does not scroll the page under the next step | PF, tablet | `sail` |
| `PrimeFacesActionUploadSailIT` | a successful action upload closes its upload page, refreshes the view and shows the page's messages in the view's growl, the upload's and the action's own, with the close icons hidden so that the upload step cannot close the page itself; a growl pushed just before the messages and one pushed after them all stay showing. One inline script per UX/UI | PF, tablet, phone and external | `sail` |
| `MessagesSuiteSailIT` (`sail/cockpit`) | `sail/cockpit/messages.suite.xml`: the cockpit's Messages tab, the administrators' channel list and message auditing, in each renderer, in a backup and restore bracket; see [Cockpit: messages](#cockpit-messages) | both, PF tablet | `sail` `destructive` |
| `AdminSuiteSailIT` | `sail/admin/admin.suite.xml`: the admin module in both renderers, PF tablet and phone and SC, in a backup and restore bracket; see [Admin: application suite](#admin-application-suite) | both | `sail` `admin` `destructive` |
| `SmartClientDataGridSortSailIT` | an inline script, then a column header sort of a data grid and a Save through `SmartClientSelenide` (no SAIL step sorts a data grid) | SC | `sail` |
| `SmartClientListGridSelectedEventSailIT` | selects a List Grid Fixture list grid row whose selected event rerenders: one request and one selection event, and the selection kept | SC | `sail` |
| `SmartClientPushGrowlSailIT` | a growl, then a pushed growl: both stay showing | SC | `sail` |
| `SmartClientRerenderOnceSailIT` | the Rerender Fixture's Week Ending Date, which mirrors the Biz Hub Apps weekly timesheet's week ending date (a date in a text field whose change and blur handlers both rerender): a date entered and left with Tab sends its two rerenders one after the other, as before 16 November 2026, never two at once on one conversation as the fast-typing change did (see SC-8 under [Runtime Bugs Found](#runtime-bugs-found)). It counts the view's requests in flight in the browser, without holding answers, and checks the most at once is 1, and that the server, counting outside the conversation, saw both rerenders | SC | `sail` |
| `SmartClientActionUploadSailIT` | a refused action upload leaves its window open showing why; a successful one closes its window, refreshes the view and shows the page's messages in the view's growl, the upload's and the action's own, with the close buttons hidden so that the upload step cannot close the window itself; a growl pushed as the page refreshes the view, and a growl in the refresh's response, leave the messages showing; a BizPort import that warns leaves its window open, and a clean one (an empty workbook into admin's Data Maintenance) closes it and shows "The import completed successfully." in the view | SC | `sail` |
| `SmartClientServerRolesSailIT` | `sail/admin/sc/03-security-admin.xml` with no `viewRoles` registration: the new user's views are built with the roles the server reports. Needs `sail.recording` on. | SC | `sail` `admin` `recording` |
| `SmartClientRecorderRoundTripSailIT` | records `sail/kitchenSink/sc/sc-recorder-round-trip.xml`, `sc-recorder-round-trip-more.xml` (grids, lookups, uploads, list filters, captures, questions), `sc-recorder-round-trip-windows.xml` (new windows, list grid tools, back and refresh), `sc-recorder-round-trip-converters.xml` (dates, times and numbers on other converters than the defaults, and a decimal with no converter), an ordered list membership, an admin contacts workflow and checks added through the panel, and replays the recordings; also checks that the home page is unchanged unless recording. See [Recording](#recording). Needs `sail.recording` on. | SC | `sail` `recording` |
| `PrimeFacesRecorderRoundTripSailIT` | records `sail/kitchenSink/pf/pf-recorder-round-trip.xml`, `pf-recorder-round-trip-more.xml` (grids, lookups, uploads, list filters and a data table's filters and sorts, captures, questions), `pf-recorder-round-trip-windows.xml` (new windows, back and refresh), `pf-recorder-round-trip-converters.xml` (dates, times and numbers on other converters than the defaults, and a decimal with no converter), an admin contacts workflow and checks added through the panel, and replays the recordings; also checks the sign out warning and that pages are unchanged unless recording. See [Recording](#recording). Needs `sail.recording` on. | PF, tablet | `sail` `recording` |
| `SelenideFocusProbeSailIT` (`org/skyve/sail`) | what counts as the window losing the OS focus, on a `data:` page with a frame; needs Chrome but no server | none | `sail` |
| `SailRunIT` | the suites and scripts that `sail.run` names; skipped when it is not set. See [For BAs and testers](#for-bas-and-testers). | per script | `sail` |
| `KitchenSinkLoadSailIT` (`sail/load`) | a [load run](#load-testing) of the kitchen sink suite: 5 virtual users over 20 seconds, one iteration each, a 20 minute time limit; leaves out `pf-kitchensink-sail.xml`, whose wrong-password sign in would lock admin out for every user | both | `sail` `performance` |
| `PrimeFacesSelenideClickSailIT` (`org/skyve/sail`) | a click on a tab that a scrolled tab strip puts under a fixed side menu: the harness centres the covered element across as well as down, as a user would scroll it into view; on a `data:` page, so it needs Chrome but no server | none | `sail` |
| `SailSuiteLoginSailIT` (`org/skyve/sail`) | a suite of two members in a real browser, opted in with `browserPerMember()`: the first signs in and out in several automations and leaves a local storage entry, and the second signs in first and does not find it | PF, desktop | `sail` |
| `LoginRememberSailIT` (`org/skyve/sail`) | `<login remember="true"/>` on a Chrome profile: after a restart on the profile the browser is still signed in; with `remember="false"` it is signed out, the next `navigateList` fails with the signed out message, and `<testSuccess/>` on the sign in page fails | PF, tablet | `sail` |
| `RememberMePerDeviceSailIT` (`org/skyve/sail`) | two Chrome profiles (a phone and a PC) sign in as `admin` with `<login remember="true"/>`; `<logout/>` on the PC; after a restart the phone is still signed in (signing out ends Remember me in that browser only) and the PC is signed out | PF | `sail` |
| `TwoFactorRememberSailIT` (`org/skyve/sail`) | a two-factor (email) sign in as `admin` with Remember me, entering the code the server logged, is signed in after a restart with no code asked (also after a mistyped code); without Remember me it is signed out. Needs the server set up for email two-factor with bogus mail, and `-Dsail.serverLog` (or `SAIL_SERVER_LOG`) naming its log; skipped without it | PF | `sail` |
| `SignOutOtherSessionsSailIT` (`org/skyve/sail`) | two Chrome profiles (a phone and a PC) sign in as `admin` with `<login remember="true"/>`; on the PC, My Current Sessions, `SignOutOtherSessions` confirmed; after a restart the phone is signed out and the PC is still signed in. A second test does the same with the administrator's `SignOutEverywhere` on their own user (it keeps this browser) | PF | `sail` |
| `SignOutOtherSessionsSmartClientSailIT` (`org/skyve/sail`) | the same two actions in SmartClient: the confirmation, the message and that this browser's own session carries on | SC | `sail` |
| `PasswordPromptSailIT` (`org/skyve/sail`) | real typing reaches a page 3 s after a sign in as `setup` / `setup`, a leaked pair whose Chrome prompt otherwise blocks all input; a JDK `HttpServer` serves the form, so it needs Chrome (headed) and the network but no Skyve server | none | `sail` |
| `SailMediaPagesSailIT` (`org/skyve/sail`) | the media pages in a headless Chrome. The video player: the steps in words by interaction, a clicked step is the step shown, as it finished (also one during which no frame was drawn), the step buttons and arrow keys, seeking, and playing to the end. The list of runs: "Failed only" and the text filter hide the runs, suite, file and scenario headings and sessions with nothing to show, and the filter matches the suite's, scenario's and runs' descriptions. A run page's previous and next run buttons: to the neighbours' pages of the same kind (else the other), across sessions, with the run's place in its session, opened by URL and from the file system; none without `runs-order.js`. A JDK `HttpServer` serves the generated pages, so it needs Chrome but no Skyve server | none | `sail` |

To run the SAIL unit tests without any browser IT, exclude ITs and give a base
URL that nothing answers:

```bash
mvn -pl skyve-core,skyve-ext,skyve-web,skyve-sail,skyve-war -am test \
	-Dtest='org/skyve/impl/sail/**/*Test,org/skyve/metadata/sail/**/*Test,org/skyve/impl/generate/sail/**/*Test,modules/admin/ControlPanel/actions/*SAIL*,sail/SailScriptsUnmarshalTest,sail/SailLanguageCoverageTest,org/skyve/sail/**/*Test,!*IT' \
	-Dsurefire.failIfNoSpecifiedTests=false \
	-Dsurefire.rerunFailingTestsCount=0 \
	-Dsail.baseUrl=http://localhost:1/skyve/
```

If your IDE compiles into `target/classes` while Maven runs (VS Code's Java
support does), run Maven in a copy of the checkout instead.

### Settings

`org.skyve.sail.SailSettings` resolves every SAIL setting, from every place one can
come from, and keeps each value's source. A developer can set every `-D`
option in a test's code too, for a quick change without touching the command.

**Precedence**, highest first:

| Level | Where | Example |
|---|---|---|
| System property | the command | `-Dsail.timeoutSeconds=60` |
| Environment variable | the shell or CI job | `SAIL_TIMEOUT_SECONDS=60` |
| Test code | the test's `settings()` | `settings().timeoutSeconds(60)` |
| Properties file | the file `sail.properties` names, else `~/.skyve/sail.properties` if it exists; a named file replaces the home one, they are not merged | `sail.timeoutSeconds=60` |
| Browser configuration | a `BrowserConfiguration`'s own browser, base URL and headless mode | `new BrowserConfiguration().browser(Browsers.chrome)` |
| Script | an automation's `testStrategy`, else its scenario's, else its suite's; a suite's `evidence` | `<suite testStrategy="Verify" evidence="failures">` |
| Default | the table below | |

- The test's code beats the properties file, so that a quick change in a test
  takes effect even with a personal file; only a `-D` option or an
  environment variable for this run beats it.
- A browser configuration's own values come below the file, so that an IT's
  boilerplate `.browser(Browsers.chrome)` never stops the file or the test's
  `settings()` from choosing another browser.
- Of the script levels the innermost explicit value wins, as the outer ones
  are defaults. Scripts set only what they own: the test strategy, and a
  suite's evidence request (and its [view roles](#suites)). A base URL is never
  in a script. A locked suite member ignores the run levels' test strategy
  ([Suites](#suites)).

**Keys.** The environment variable is `SAIL_` and the upper snake case of the
key after `sail.`.

| Key | Environment variable | Default | Values and meaning |
|---|---|---|---|
| `sail.baseUrl` | `SAIL_BASE_URL` | none: required | The server's base URL, for example `http://localhost:8180/skyve/`. It must be an `http` or `https` URL with a host, and should end in `/` (not checked). |
| `sail.headless` | `SAIL_HEADLESS` | `true` | `false` shows the browser window |
| `sail.browser` | `SAIL_BROWSER` | `chrome` | `chrome`, `firefox`, `safari` or `edge`, for every device of the run. Only Chromium browsers record video. |
| `sail.timeoutSeconds` | `SAIL_TIMEOUT_SECONDS` | `30` | Whole seconds above 0: the limit for every wait on the browser, and for page loads unless the configuration sets its own. A limit, not a delay: waits end as soon as their event happens. |
| `sail.testStrategy` | `SAIL_TEST_STRATEGY` | the scripts' | `Assert`, `Verify` or `None`: overrides every script's strategy, except in locked suite members; refused by `PrimeFacesSailTestStrategyIT` |
| `sail.failureDir` | `SAIL_FAILURE_DIR` | none | Directory for failure screenshots and page sources |
| `sail.snapshotDir` | `SAIL_SNAPSHOT_DIR` | none | Directory for a screenshot after every step and a film strip of the run; see [Snapshots and video](#snapshots-and-video) |
| `sail.snapshotSource` | `SAIL_SNAPSHOT_SOURCE` | `false` | `true` also saves each step's page source with its snapshot |
| `sail.videoDir` | `SAIL_VIDEO_DIR` | none | Directory for a video of the run (Chrome's screencast) and its player |
| `sail.evidence` | `SAIL_EVIDENCE` | none, or the suite's `evidence` | What to keep in the default directories when no directory is set: `none`, `failures`, `snapshots` (and failures), `video` (and failures) or `all`. Failures go to `target/sail/failures`, snapshots and video to `target/sail/media`, under the working directory. A directory that is set always turns its kind on. |
| `sail.keepMedia` | `SAIL_KEEP_MEDIA` | `all` | `failed` deletes the snapshot and video folders of a unit that passed when it ends: a whole scenario, a whole suite member, or one script of a plain IT. Failure screenshots are never deleted. |
| `sail.suite.only` | `SAIL_SUITE_ONLY` | all members | Comma-separated prefixes of the suite members to run, by their file or file name, for example `pf/,03`; see [Suites](#suites) |
| `sail.run` | `SAIL_RUN` | none | Comma-separated suites and scripts for `SailRunIT`: test classpath resources or file paths |
| `sail.var.<name>` | `SAIL_VAR_<NAME>` | none | The value of `{var:name}`, such as a password. Shown as `********`. |
| `sail.profiles` | `SAIL_PROFILES` | `target/sail-profiles` | The folder [device profiles](#device-profiles) go in, under the working directory unless absolute |
| `sail.profiles.keep` | `SAIL_PROFILES_KEEP` | `failed` | Which runs keep their device profile folders when they end: `failed`, `all` or `none` |
| `sail.profiles.keepHours` | `SAIL_PROFILES_KEEP_HOURS` | `12` | Whole hours above 0: how old a run's device profile folder must be before a later run's sweep deletes it |
| `sail.properties` | `SAIL_PROPERTIES` | `~/.skyve/sail.properties` if it exists | The properties file to read. Settable by `-D`, the environment or code, not in the file itself. |
| `sail.load.users` | `SAIL_LOAD_USERS` | none | The number of virtual users of a [load run](#load-testing), a whole number above 0. Set, it makes `SailRunIT` a load run. |
| `sail.load.rampUp` | `SAIL_LOAD_RAMP_UP` | `0`: all at once | How long the load run takes to start all its users, evenly spread; a duration of 0 or more |
| `sail.load.duration` | `SAIL_LOAD_DURATION` | none | How long the load run starts new iterations for, from its start, ramp-up included; a duration above 0 |
| `sail.load.iterations` | `SAIL_LOAD_ITERATIONS` | `1` when no duration is set | How many iterations each user runs, a whole number above 0; with a duration too, whichever ends first |
| `sail.load.timeLimit` | `SAIL_LOAD_TIME_LIMIT` | the duration and 5 minutes; none with only iterations | The longest the load run may take, iterations in flight at its end included; a duration above 0, longer than the duration |
| `sail.load.maxFailureRate` | `SAIL_LOAD_MAX_FAILURE_RATE` | `0`: any failure fails | The percentage of iterations that may fail, from 0 to 100, such as `2.5` |
| `sail.load.maxP95` | `SAIL_LOAD_MAX_P95` | none | The longest any interaction's 95th percentile duration may be; a duration above 0 |
| `surefire.rerunFailingTestsCount` | | `2` (root pom); `0` in the `sail` profile | Pass `0` for SAIL runs without the profile |
| `forkCount` | | `2` (skyve-war pom); `1` in the `sail` profile | `1` is recommended; `2` is safe, because the server lock serialises SAIL ITs |
| `groups` | | `sail & !performance` in the `sail` profile | The JUnit tags to run; see [For CI](#for-ci) |

The last three are Maven properties, not SAIL settings.

**Rules.**

- **Values.** `testStrategy`, `browser`, `evidence` and `keepMedia` ignore case.
  Booleans are strict: `true` or `false` in any case, and anything else fails
  (`-Dsail.headless=yes` once silently meant headed). Values are trimmed,
  except a variable's, which is used as given.
- **Invalid values fail fast**, before any browser starts, with every invalid
  key, its value, its source and the valid values:
  `Invalid SAIL setting: sail.timeoutSeconds=soon (-Dsail.timeoutSeconds): use a whole number of seconds above 0`.
  A value that a higher level overrides is not checked.
- **A blank value counts as not set.** A higher level therefore cannot clear a
  value that a lower level sets: `-Dsail.failureDir=` does not turn off a
  `sail.failureDir` in the properties file; remove it there.
- **Unknown names.** A `-Dsail.*` system property or `SAIL_*` environment
  variable that is not a setting is ignored, and listed on the `SAIL settings:`
  line, except the names other SAIL code reads: `sail.recording`,
  `sail.personas`, `sail.personaPassword` and `sail.scenarioData` (and their
  `SAIL_` forms). A key that is not a setting in the properties file, or in
  `settings().set(key, value)`, fails, as it is most likely a typing error.
- **Variables from the environment.** `SAIL_VAR_<NAME>` sets the variable that
  another source names with the same upper snake case: with
  `sail.var.adminPassword` in the file, `SAIL_VAR_ADMIN_PASSWORD` sets
  `adminPassword`. Otherwise the variable's name is the lower camel case of
  `<NAME>`: `SAIL_VAR_PASSWORD` is `{var:password}`, and
  `SAIL_VAR_ADMIN_PASSWORD` is `{var:adminPassword}`. Name variables in lower
  camel case so the two agree.
- **Paths.** Relative directories, the properties file and the `sail.run`
  files resolve against the test JVM's working directory, which under Maven is
  the module's folder (`skyve-war`).
- **Durations** (the `sail.load.*` times) are a whole number and a unit,
  `500ms`, `30s`, `5m` or `1h` (any case, a space allowed), or ISO-8601, such
  as `PT1M30S`.
- **The properties file** is a Java properties file of the same `sail.*` keys.
  Write paths with `/`, as `\` starts an escape.

**The `SAIL settings:` line.** Each automation prints, as it starts, the
settings that do not come from their defaults, each with its source; then the
directories an evidence request made, the variables with their values masked,
a test strategy override that a lock kept out, and the ignored names. The
film strip and the video player list the same settings:

```text
SAIL settings: baseUrl=http://localhost:8180/skyve/ (-Dsail.baseUrl); browser=chrome (BrowserConfiguration); testStrategy=Verify (suite sail/kitchenSink/kitchensink.suite.xml); evidence=failures (suite sail/kitchenSink/kitchensink.suite.xml); failureDir=/home/me/skyve/skyve-war/target/sail/failures (evidence, suite sail/kitchenSink/kitchensink.suite.xml); var.password=******** (code)
```

**Settings in code.** `settings()` returns the test's code-level builder, a
`SailSettings.Code`. It is on the test bases (`AbstractPrimeFacesInterpretedSail`,
`AbstractSmartClientInterpretedSail`, `AbstractInterpretedSailScenario`), on
`SailScenario` and on `SailSuite`; `settings(code)` on the last two shares a
test's builder. `SailSettings.code()` makes a new one.

```java
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Suite.Evidence;

class ContactsSailIT extends AbstractPrimeFacesInterpretedSail {
	ContactsSailIT() {
		super(new BrowserConfiguration()
				.browser(Browsers.chrome)
				.userAgentString(Devices.ipad.userAgentString));
		// browser-level settings: here, before the browser starts
		settings().timeoutSeconds(60);
	}

	@Test
	void contacts() {
		// per-script settings: they apply from the next script
		settings().testStrategy(TestStrategy.Verify)
					.evidence(Evidence.all)
					.variable("password", "admin");
		sailResource("sail/contacts.xml");
	}
}
```

- The builder has a method for each key: `baseUrl`, `headless`, `browser`,
  `timeoutSeconds`, `testStrategy`, `failureDir`, `snapshotDir`,
  `snapshotSource`, `videoDir`, `evidence`, `keepMedia`, `suiteOnly`, `run`,
  `variable` and `properties`, and `set(key, value)` for any key, where null
  clears it. The `sail.load.*` keys have no builder methods: `SailLoad`'s own
  methods set them ([Load Testing](#load-testing)), or
  `set(SailSettings.LOAD_USERS, "5")`. Values are checked when the settings are
  resolved. `settings().resolve()` returns the resolved settings.
- **Where to set browser-level settings.** The PF and SC test bases start the
  browser before each test method, so set the browser, headless mode and base
  URL, and the configuration's user agent and window size, in the IT's
  constructor. Per-script settings (test strategy, evidence, directories,
  `keepMedia`, variables) are resolved again for each script, so the test
  method can set them. A browser-level change made in a test method still
  takes effect: at the next script the trace says
  `SAIL: the browser's settings changed (...): starting a new browser`, and the
  harness stops the browser, takes the server lock for the new base URL and
  starts another. A timeout change applies without a restart, to the waits and,
  unless the configuration gives its own, to page loads. The scenario
  base, `SailScenario` and suites start each browser as an automation needs
  it, so their settings can be set anywhere before the run.
- `BrowserConfiguration.baseUrl(...)`, `headless(...)` and `browser(...)` set
  the configuration level, and its getters return the resolved values.
  `getBaseUrl()` throws when nothing sets a base URL.
- **`BrowserConfiguration.fixed()`** makes a configuration resolve only its own
  values: no `-D` option, environment variable, properties file or test code
  applies. It is for a browser that is not a SAIL run's, such as
  `org.skyve.util.deployed.DeployedBrowser`'s, so that no SAIL setting can send
  it, and its credentials, to another server.
- An IT that serves its own pages (a `HttpServer` in the test, such as
  `StandardCallsSailIT`) and sets the base URL in code is still outranked by a
  run's `sail.baseUrl`, which every SAIL run gives: give its scripts' URLs
  absolutely (`{var:origin}/page`), or use `fixed()` for a configuration of its
  own. A relative URL, such as a `SwitchTab` call's, resolves against the run's
  base URL, the Skyve server.

### Running safely

**Why there is no default base URL.** SAIL scripts change data. Early in this
work, a run that did not name a server fell back to `http://localhost:8080/skyve/`
and ran an admin script against a developer's own server. That run changed the
admin contact and wrote sign-in and password history. A SAIL test now fails
before its browser starts when nothing sets `sail.baseUrl` (`-D`, the
environment, the test's code, the properties file or the browser
configuration), so a run must name its disposable server. A base URL in
`~/.skyve/sail.properties` applies to every run on the machine: put only a
disposable server there.

<a id="one-test-per-server"></a>**One test per server.** SAIL ITs against one
server share its data and its `admin` user. When the PF and SC admin suites once
ran at the same time, they failed with `StaleObjectStateException` on the admin
user. Worse, one suite's backup or restore would undo the other's work.

The skyve-war pom sets `forkCount` to 2, so surefire runs two test classes at
once in separate JVMs. To keep SAIL ITs serial anyway, the test bases and
`SailScenario` take `org.skyve.sail.SailServerLock` for their base URL before the
browser starts. They hold it until the IT class has finished.

- The lock is an operating-system file lock on
  `skyve-sail-<base url>.lock` in `java.io.tmpdir`.
- It therefore works across forked JVMs, and the operating system releases it
  if a JVM dies.
- A test that has to wait prints a line naming the lock file.
- It serialises only tests on the same machine that share a temporary
  directory.

`-DforkCount=1` is still the simplest way to run, because tests then run in
order and their logs do not interleave; the `sail` profile sets it.

**Headless and headed.** Headless is the default. Headless Chrome is sized to
1920×1080, because its default of 800×600 squeezes the layouts. A headed window
(`-Dsail.headless=false`) keeps the size Chrome gives it, which on macOS can be
about 1000×576 CSS pixels, and it may not have the OS focus. These are realistic
conditions, so the harness does not hide them by enlarging the window. A suite
is considered green only when it passes repeatedly both headless and headed.
Chrome always runs with `--disable-backgrounding-occluded-windows`,
`--disable-renderer-backgrounding` and `--disable-background-timer-throttling`.
Without these flags, a locked screen or a window behind other apps stalls the
page's timers.

**Password manager prompts.** Chrome and Edge start with the password manager's
prompts off (`profile.password_manager_leak_detection`,
`credentials_enable_service` and `profile.password_manager_enabled` are false;
preferences already set on the options win). A test user often has a password
that Chrome knows as leaked, such as one that is the user's name (`setup` /
`setup`). Chrome then shows its "Change your password" prompt about a second
after the sign in. It is tab-modal browser UI, not part of the page, and while it
is up every real key and mouse event to the tab is dropped, though scripts and
`executeScript` still work. A run fails later, with no sign of the cause. A
device's user agent and window size, and a profile, go through the same options.
`PasswordPromptSailIT` shows it.

**Reruns.** The root pom sets surefire's rerun count from the property
`surefire.rerunFailingTestsCount`, which defaults to 2. The `sail` profile
sets it to 0, and failsafe's too; without the profile, pass
`-Dsurefire.rerunFailingTestsCount=0` for SAIL runs. With reruns on, a SAIL IT
that fails and then passes on a rerun is reported as a flake, and the build
passes. A rerun of the admin suite also repeats its destructive steps.

### Snapshots and video

Two opt-in settings record what a run did, for a person to look through
afterwards. Both renderers have them. Without them, the executor does no extra
work.

```bash
mvn ... -Dsail.snapshotDir=/tmp/sail-media -Dsail.videoDir=/tmp/sail-media
```

An evidence request turns them on without naming a directory:
`-Dsail.evidence=snapshots`, `video` or `all` (or a suite's `evidence`
attribute) writes them to `target/sail/media` under the working directory,
which under Maven is `skyve-war/target/sail/media`. `all` writes the film
strip and the player into the same folder.

- **Step snapshots (`sail.snapshotDir`).** After every step, and when a step
  fails (before the test strategy acts on it), the executor saves a
  screenshot, named by sequence, interaction and step, for example
  `012-Contacts-create-save.png`. With `-Dsail.snapshotSource=true` it also
  saves the page source. The run's `index.html` is a film strip: the steps
  under their interactions, each with its number, what it does in words, the
  step as SAIL XML, its outcome (with the failure), its duration and its
  screenshot. Failed steps are highlighted, and a link jumps to the first
  failure. ‹ Run and Run › open the previous and next run's film strip.
- **Video (`sail.videoDir`).** The executor records Chrome's DevTools
  screencast (`Page.startScreencast`: JPEG, quality 60, at most 1280×800),
  saving each frame with the time Chrome drew it, and each step's start and end.
  The run's `player.html` plays the frames at their real timing, fitted to
  the window, with the step that was running underneath: its interaction,
  what it does in words, any failure, and the step as SAIL. It has play and
  pause, previous and next step, a speed of 0.5x to 8x and a slider. Beside
  the frames, the steps are listed in words under their interactions; clicking
  one, or moving a step, shows it as it finished (its last frame, as the film
  strip's screenshot shows it), and Play goes on from there (from the start
  when that is the video's end). Space plays and pauses, and the arrow keys move a
  step. The screencast uses raw CDP commands
  through Selenium's DevTools, so it does not depend on the DevTools version
  Selenium was built for. It is the `SCREENCAST` [capability](#capabilities) of the
  browser's control, which runs it on the control's own DevTools session for the
  window; the video opens no connection or session of its own, because a second
  DevTools session on a page makes any document loaded after the browser goes
  offline report `navigator.onLine === true` (its requests still fail), so video
  would change what a test sees. For the same reason, a Chrome run with video
  makes the control, and so connects to DevTools, at its first step. The control
  acknowledges each frame as it arrives, and the frames are written on a thread of
  their own, so the test does not wait for them. A browser without the capability
  (not Chromium) has no video; the run carries on and the trace says so.
- **Folders.** Each automation run gets its own folder under each directory,
  named by its start time, the test (`Class.method`) and, in a suite, the
  member's file. Suites, scenarios and ITs with several tests therefore keep
  every run. Each directory's `index.html` lists the runs by session (the
  JVM's run of tests), newest first. For the default directory
  (`target/sail/media`, from [`sail.evidence`](#settings)) the list is one
  folder up, in `target/sail`, beside `media/` and `failures/`, so that it is
  the one page to open; it removes a list that an earlier version left in
  `media/`. For a directory that is set, the list is in the directory. In a
  session, the runs are in the order they ran, under their suite and its
  member file (the script that labelled them) and, for a scenario's legs, under the scenario. Each run shows its
  first interaction, outcome, steps and time, and its
  [description](#descriptions). This comes from each run's
  `run.json`; runs written before that file existed come last, by their
  folders' names. Beside it, `runs-order.js` holds the runs in the same order,
  for each run page's previous and next run buttons. The pages are static files that open from the file
  system, light or dark as the system is. When both
  properties name the same directory, a run's film strip and player are in one
  folder and link to each other.

- **Settings.** The film strip and the player have a Settings button that
  shows the run's details and its settings that are not defaults, with their
  sources, as the `SAIL settings:` line does.
- **Keeping only failures.** With `sail.keepMedia=failed`, a unit that passed
  deletes its folders when it ends, and the directory's list of runs is
  written again. The unit is a whole scenario, a whole suite member, or one
  script of a plain IT, so a failed scenario keeps every leg's media.

Snapshots slow a run by the time each screenshot takes. The screencast
costs little. The pages show a login's password as `********` (a
`{var:...}` password is shown as written). Recordings still show whatever
the browser showed, so a run against real data records real data: names,
addresses, amounts. Keep such recordings out of shared places and out of
the repository.

## Devices and browser profiles

A scenario can treat a device as a persistent browser profile. Give a
`BrowserConfiguration` a profile directory and the browser keeps its state
between runs of that configuration, so a leg on "phone 1" can stop, a desktop
leg can run, and "phone 1" can start again as the same device. Two profiles are
two devices.

```java
Path phone1 = Path.of("target/devices/phone-1");
SailScenario scenario = new SailScenario(viewRoles)
		.browser(UserAgentType.phone, () -> SailScenario.defaultBrowser(UserAgentType.phone)
				.profile(phone1)
				.arguments("--use-fake-device-for-media-stream"));
```

- `profile(Path)` sets Chrome's or Edge's `--user-data-dir` (made absolute);
  `null`, the default, is a fresh temporary profile as before. `getProfile()`
  returns it. The caller owns the directory and deletes it.
- `arguments(String...)` appends extra browser arguments, after the built-in
  ones and the profile's. `getArguments()` is an unmodifiable list.
- Both are for Chrome and Edge. Firefox and Safari with a profile or extra
  arguments throw an `IllegalArgumentException` before any browser starts, also
  when `-Dsail.browser` picks that browser at run time. `arguments` refuses
  `--user-data-dir`, which is `profile`'s.
- Two configurations are the same device only if their browser, headless mode,
  server, user agent, window size, profile and extra arguments are the same.
  Otherwise the scenario stops the browser and starts another.

What survives a stop and start on the same profile: IndexedDB, CacheStorage,
the service worker registration, `localStorage` and persistent cookies. Session
cookies do not survive, as on a real restart, so the user signs in again.

A step may restart the leg's browser, for example to change device at the start
of a leg, with `stopBrowser(); startBrowser(configuration)` on the leg's
Selenide. A `<call>` handler gets it from the executor:
`((InterpretedWebDriverExecutor<?, ?>) executor).getSelenide()`. Restart with the
leg's settings (`selenide.getSettings()`) if the run resolves its settings from
anything but this JVM's, and follow the call with a navigation or sign-in, as the
page contexts do not follow a restart. The Selenide remembers what its browser started with, so the next leg
compares against, reuses or stops the restarted browser. A step that stops the
browser without starting it again is not supported.

Each `runResources`, `runFiles` or `runStrings` call, and each suite member,
is a run of its own, with its own `{run}` token and variables. To carry them
from one call to the next, call `SailScenario.shareRunAcrossCalls()` on the
runner first. It covers suite members too, and is for one thread.

`DeviceProfileSailIT` shows the persistence and isolation in a real headless
Chrome, against a page that a JDK `HttpServer` serves, so it needs no Skyve
server: `mvn -o -pl skyve-war -am test -Dtest=DeviceProfileSailIT
-DskipUnitTests=false -DskipIntegrationTests=true -Dsurefire.failIfNoSpecifiedTests=false`.

## Browser control and standard calls

WebDriver can click, type and read, but it cannot take a browser offline,
fail one request, answer a dialog or shrink a storage quota. `org.skyve.sail.browser`
gives tests those controls, and `org.skyve.sail.call` has a library of
[`<call>`](#scripts-and-calls) steps that use them, so a script can test a
slow network, a failing server, a lost response or a second tab without any Java.

Both packages are in the `skyve-sail` jar, so an app has them with the dependency
([The harness](#the-harness)). Their tests are in Skyve: the `*CallsTest` classes,
`AbstractSailCallTest`, `SailCallParametersTest` and the browser control tests in
`skyve-sail/src/test/java/org/skyve/sail/{call,browser}`, and `StandardCallsSailIT` in
`skyve-war/src/test/java/org/skyve/sail/call`.

### Capabilities

A call never talks to a browser directly. It asks `SailBrowserControl.of(driver)`
for the interface of the *capability* it needs. Chrome and Edge get the Chromium
control, which uses the Chrome DevTools Protocol (CDP) for most things and plain
WebDriver for the rest. Any other browser gets the WebDriver control, which has
only what every browser has. No CDP type appears in an interface, so a
control for another protocol can be added later (WebDriver BiDi is planned for
Firefox) without changing a call.

| Capability | Interface | Chromium (Chrome, Edge) | Other browsers |
|---|---|---|---|
| `REQUEST_INTERCEPTION` | `RequestInterception`: rules that fail, hold, answer or change requests, or lose their responses | yes | no |
| `REQUEST_LOG` | `RequestLog`: the requests pages and workers made | yes | no |
| `NETWORK_CONDITIONS` | `NetworkConditions`: offline, online, throttle, for pages and service and shared workers | yes | no |
| `INIT_SCRIPTS` | `InitScripts`: a script that runs before the page's own in every new document | yes | no |
| `DIALOGS` | `Dialogs`: the JavaScript dialogs pages opened, and answering them | yes | no |
| `COOKIES` | `Cookies`: list and delete cookies, HttpOnly included | yes (WebDriver) | yes |
| `STORAGE_QUOTA` | `StorageQuota`: an origin's quota | yes | no |
| `PAGE_LIFECYCLE` | `PageLifecycle`: freeze and resume a tab | yes | no |
| `TOUCH` | `TouchEmulation`: a touch screen | yes | no |
| `TABS` | `Tabs`: open, switch, close, visit a new tab and return | yes (WebDriver) | yes |
| `KEYS` | `Keys`: trusted key presses and chords | yes (WebDriver) | yes |
| `WINDOW` | `Window`: resize | yes (WebDriver) | yes |
| `SCREENCAST` | `PageScreencast`: record a window as a stream of images (the SAIL video) | yes | no |

Chromium supports all thirteen. They are tested on Chrome; Edge and a remote (grid)
Chromium without a DevTools endpoint are not yet verified.

A custom `<call>` can use them too:

```java
NetworkConditions network = SailBrowserControl.of(driver).require(NetworkConditions.class, "MyCall");
network.offline();
```

`supports(Capability)` answers without stopping the test, for code that has a
fallback.

**When watching begins.** A browser's control is made, and the Chromium control
starts watching the browser (its request log and its record of dialogs), the first
time a step asks for it: the first `<call>` of the leg that uses it, or Java code
calling `SailBrowserControl.of`. Nothing from before then is recorded, not even a
request the page sent as it loaded. So `CheckRequests`, `CheckDialog` and `RequestLog`
fail when watching only began in their own step, saying so, rather than pass on an empty
record: put an earlier call, such as `RequestLog` with `clear=true`, before the steps to
watch. `RequestLog` with `clear=true` is the exception that starts it: in that step its
variable is an empty array.
A browser started again (`RestartDevice`) gets a new control, and watching begins again.

### Unsupported means skipped

A call that needs a capability the browser lacks stops the test as **skipped**,
never failed: the test can say nothing about the application in that browser.
`require` throws `SailCapabilityUnavailableException`, a JUnit
`TestAbortedException`, with the message

```
Offline needs NETWORK_CONDITIONS, which firefox doesn't support
```

(the call's class name, the capability, the browser). The harness lets it
through as a skip:

- The step after it does not run, under every test strategy. The scenario's
  message is `SAIL scenario: <automation> skipped: <message>`.
- A [suite](#suites) counts the member as skipped, and the suite's own result is
  skipped, as long as no member failed. If one did, the suite fails.
- Under **Verify**, a failure recorded before the skip wins. The test fails with
  those failures, its message ends `Then a step skipped the test, so no later step
  ran: <message>`, and the skip is attached as suppressed. Only when nothing had
  failed is the test reported skipped.
- A call that throws any `TestAbortedException` is skipped the same way, not only
  this one. This is how `StartDevice` and `RestartDevice` skip in a browser that
  cannot take a profile, with a message of the same shape:
  `StartDevice needs a device profile, which firefox doesn't support`.
- A call checks its parameters before it asks for a capability, so a script's
  mistake (an unknown or missing parameter, a bad value) fails on every browser,
  and only a valid step skips.

### The standard calls

A call is named in `<call className="org.skyve.sail.call.X">`. Parameters are the
`<parameter name value/>` children; `{run}` and `{var:name}` are substituted as in
any call. An unknown parameter name is an error that names the call and the names
it takes, and a missing required one, or a value of the wrong type, says so by name.
A blank value counts as left out. With `variable`, the step keeps the call's
"variable" column, as `String.valueOf`. Each class's Javadoc lists the same
parameters. `url` parameters are a glob over the whole URL (`*` any run, `?` any one
character, `\` escapes), such as `*/api/orders/*`. Where a call waits, its
`timeoutMillis` defaults to `sail.timeoutSeconds`.

| Call | Parameters | Variable | Needs |
|---|---|---|---|
| `Offline` | none | none | `NETWORK_CONDITIONS` |
| `Online` | none | none | `NETWORK_CONDITIONS` |
| `Throttle` | `latencyMillis` (required), `downKbps`, `upKbps` (both unlimited by default) | none | `NETWORK_CONDITIONS` |
| `FailRequests` | `url` (required), `reason` (default `InternetDisconnected`), `method`, `times` | none | `REQUEST_INTERCEPTION` |
| `HoldRequests` | `url` (required), `method`, `times` | none | `REQUEST_INTERCEPTION` |
| `AwaitHeldRequests` | `count` (default 1), `timeoutMillis` (default `sail.timeoutSeconds`) | the number held | `REQUEST_INTERCEPTION` |
| `ReleaseRequests` | `fail` (an error reason; default: let them carry on) | none | `REQUEST_INTERCEPTION` |
| `RespondToRequests` | `url`, `status` (100 to 599; both required), `body`, `contentType` (default `application/json`), `atResponse`, `method`, `times` | none | `REQUEST_INTERCEPTION` |
| `LoseResponses` | `url` (required), `reason` (default `ConnectionReset`), `method`, `times` | none | `REQUEST_INTERCEPTION` |
| `RewriteRequestHeaders` | `url` (required), `set` (`Name=value;...`), `remove` (comma separated), `method`, `times`; `set` or `remove` needed; header names are HTTP tokens | none | `REQUEST_INTERCEPTION` |
| `ClearRequestRules` | none | none | `REQUEST_INTERCEPTION` |
| `CheckRequests` | `matching` (a regex over `METHOD url`, required), `failed`, `exactly`, `atLeast`, `atMost` (at least 1 if none is given), `waitMillis` (default 0), `clear`, `ignoreServiceWorkerCopies` (default true) | the count | `REQUEST_LOG` |
| `RequestLog` | `matching` (default every request), `clear` (also starts the log) | the log as a JSON array | `REQUEST_LOG` |
| `CheckDialog` | `type` (`beforeunload` default, `alert`, `confirm`, `prompt`), `expected` (default true) | none | `DIALOGS` |
| `DeleteCookies` | `names` (comma separated, required) | the number deleted | `COOKIES` |
| `LowerQuota` | `headroomKb` (required unless `restore`), `restore` | the quota in bytes, or `restored` | `STORAGE_QUOTA` |
| `BlockIndexedDb` | none | none | `INIT_SCRIPTS` |
| `ShiftClock` | `days` (required; negative for behind, down to -3650) | none | `INIT_SCRIPTS` |
| `PressKey` | `key` (a Selenium `Keys` name, required), `count` (default 1) | none | `KEYS` |
| `ResizeWindow` | `width`, `height` (both 200 or more, required) | the size as `<width>x<height>` | `WINDOW` |
| `FreezeTab` | `action` (`freeze` or `resume`), `index` (0 is the first tab; both required) | none | `PAGE_LIFECYCLE` |
| `SwitchTab` | `action` (`open`, `switch` or `close`, required), `url` (for `open`), `index` (for `switch`) | the number of tabs open | `TABS` |
| `CheckOpenedTab` | `script` (required), `timeoutMillis`, `close` (default true) | the new tab's address | `TABS` |
| `StartDevice` | `profile` (required), `offline`, `touch`, `remembered` (default true) | the profile's folder | Chrome or Edge; `offline` needs `NETWORK_CONDITIONS`, `touch` needs `TOUCH` |
| `RestartDevice` | `offline`, `touch` | the profile's folder | Chrome or Edge |

`org.skyve.sail.call.RequestLog` is the call; `org.skyve.sail.browser.RequestLog` is the
capability's interface that it reads.

Notes on the less obvious ones:

- **Request rules** apply to pages and to service and shared workers, from the step
  until `ClearRequestRules`. `HoldRequests` returns at once: follow it with
  `AwaitHeldRequests`, do the thing that should stay unanswered, then
  `ReleaseRequests`. `LoseResponses` lets the server handle the request and then
  drops the answer in the browser, as a connection that failed after the server
  committed. `RewriteRequestHeaders`' `set` and `remove` are applied before the
  request is sent.
- **`CheckRequests`** counts what the log holds from when the browser's control began
  watching ([When watching begins](#capabilities)), or the last `clear`. When a service worker answers a request for the page,
  the log has the page's copy (marked) and, if the worker went to the network, the
  worker's own; by default the marked copy is not counted, so a request counts once.
  The exception: a request the worker forwards that fails in the network counts twice, as
  Chrome reports no answer for the page's copy, so nothing marks it as the worker's.
  `waitMillis` keeps looking until the count holds, for requests the page sends a little later.
- **`RequestLog`**'s variable is a JSON array of `{method, url, status, failure,
  fromServiceWorker}` in the order the requests started; a script reads it with
  `JSON.parse(sail.vars.name)`.
- **`CheckDialog`**: ChromeDriver accepts a `beforeunload` prompt at once, so this is the
  only way a script sees one. Chrome asks only after the user used the page, so
  press a key or click first.
- **`LowerQuota`** limits writes to CacheStorage and IndexedDB. Chrome's
  `navigator.storage.estimate()` still reports the real quota.
- **`ShiftClock`** and **`BlockIndexedDb`** affect documents loaded after the step, so
  call them before navigating to the page under test. Nothing puts them back while the
  browser runs, and a second `ShiftClock` adds to the first.
- **`SwitchTab`** and **`CheckOpenedTab`**: the executor's contexts stay with the tab the
  automation started in, so work in another tab with script steps and calls only, and
  come back before the next gesture. `CheckOpenedTab` visits a new tab and returns within
  one step, because a SmartClient leg waits for SmartClient in the tab in front after every step.
- **`StartDevice`** and **`RestartDevice`** make a named browser profile that a leg can
  put down and pick up again; see [Devices and browser profiles](#devices-and-browser-profiles)
  and [Device profiles](#device-profiles) below. Use `StartDevice` first in a device's leg and
  follow it with a navigate step. `RestartDevice` refuses a profile that isn't this run's
  device (one from another run, or set outside `StartDevice`): use `StartDevice` first.

This is a script that runs against a page with a service worker (from `StandardCallsSailIT`,
which serves its own page, so it needs no Skyve server; `{var:origin}` is that server's address). It fails the first
request to `/fail`, holds one to `/held` and lets it go, answers `/answer` itself, then clears the rules.
In Firefox it is skipped at the first call that needs interception.

```xml
<automation uxui="external" userAgentType="desktop" testStrategy="Assert"
			xmlns="http://www.skyve.org/xml/sail">
	<interaction name="request rules">
		<method>
			<navigateLink href="{var:origin}/" />
			<call className="org.skyve.sail.call.FailRequests">
				<parameter name="url" value="*/fail*" />
				<parameter name="times" value="1" />
			</call>
			<testScript message="FailRequests failed the first request only"><![CDATA[
				const first = await fetch('/fail', {cache: 'no-store'}).then(r => r.status, () => 'ERR');
				const second = await fetch('/fail', {cache: 'no-store'}).then(r => r.status, () => 'ERR');
				return first === 'ERR' && second === 200;
			]]></testScript>

			<call className="org.skyve.sail.call.HoldRequests">
				<parameter name="url" value="*/held*" />
			</call>
			<execute><![CDATA[ window.held = fetch('/held', {cache: 'no-store'}).then(r => r.text(), () => 'ERR'); ]]></execute>
			<call className="org.skyve.sail.call.AwaitHeldRequests" variable="held" />
			<call className="org.skyve.sail.call.ReleaseRequests" />
			<testScript message="The request was held, then let through"><![CDATA[
				return sail.vars.held === '1' && (await window.held) === 'real';
			]]></testScript>

			<call className="org.skyve.sail.call.RespondToRequests">
				<parameter name="url" value="*/answer*" />
				<parameter name="status" value="503" />
				<parameter name="body" value="busy" />
				<parameter name="contentType" value="text/plain" />
			</call>
			<testScript message="RespondToRequests answered without the server"><![CDATA[
				const r = await fetch('/answer', {cache: 'no-store'});
				return r.status === 503 && (await r.text()) === 'busy';
			]]></testScript>
			<call className="org.skyve.sail.call.ClearRequestRules" />
		</method>
	</interaction>
</automation>
```

### The Vue list grid calls

PrimeFaces renders list views and list grids with skyve-vue's list grid. The list
grid steps (`listGridFilter`, `listGridSort`, `listGridSelect`, `listGridZoom`,
`listGridNew`, `testGridRows`, `captureCell`) do with it what they do with every
renderer's grid. These calls, also in `org.skyve.sail.call`, reach the rest of it, as a
user does. They run in a PrimeFaces leg only, and need no capability.

Each takes the grid's names as the list grid steps take them, all optional: `query`
(with `module` if two modules have one of that name), `model` and `document`, or
`document` alone for a grid with no query or model, such as a list view's. With
none, the call takes the page's only Vue list grid. A call reads its own parameters
before it looks for the grid, so a mistake in them fails whatever the page shows.

| Call | Parameters | Variable |
|---|---|---|
| `VueListGridCheck` | expectations, each optional: `columns`, `rows`, `empty`, `footer`, `operator`, `snapshot`, `newButton`, `fab`, `zoom`, `rowClickZooms`, `filterable`, `filtered`, `sortable`, `sort`, `selected`, `toolbar`, `pager`, `page`, `pages`, `rowsPerPage`, `summary`, `chooser`, `error`, `images`, `links`, `header`, `absent` (see its Javadoc) | what the grid shows, as a JSON object |
| `VueListGridColumns` | `show` (column titles, comma separated) or `reset` (`true`: the query's columns) | the titles shown |
| `VueListGridSummary` | `summary` (`none`, `count`, `avg`, `sum`, `min` or `max`, required) | the footer, as `Title=value; Title=value` in column order |
| `VueListGridOperator` | `match` (`all` or `any`, required) | `Match All` or `Match Any` |
| `VueListGridFilterRule` | `column` (a binding, as `listGridFilter` takes it), `matchMode` (the label, such as `Equals`), `value` (typed: text and number columns); all required; `match` (`all` or `any`, for the column's rules) | none |
| `VueListGridSnapshot` | `action` (`new`, `select`, `update`, `delete` or `none`, required), `name` (required but for `none`) | the snapshot the button shows (`None`) |
| `VueListGridPage` | `rowsPerPage` (5, 10, 25, 50, 75 or 100), `page` (`first`, `previous`, `next`, `last` or a number); one or both | the page shown |
| `VueListGridContextMenu` | `row` or `rowContaining` (one required), `item` (`View Detail` or `Popout Detail`; left out, the menu is read and closed), `expected` | the menu's items, each followed by `(disabled)` if it is, or `none` |
| `VueListGridOpenRow` | `row` or `rowContaining` (one required) | the row's first cell |
| `VueListGridUnselect` | none | the first cell of the row unselected |
| `VueListGridDismissError` | `contains` | the load error dialog's text |

Notes:

- **`VueListGridCheck`** fails with one `AssertionError` that names every
  expectation that doesn't hold. `none` stands for an empty list, no footer, no
  summary, no selected row or no error. `newButton` and `zoom` are `enabled`,
  `disabled` or `absent`; `fab` (a list view's floating New) can also be `hidden`;
  `toolbar` is `row` or `stacked`; `pager` is `centred`, `uncentred`, `stacked` or
  `compact`; `header` (a list view's) is `inPlace`, `pinned` or `scrolledAway`;
  `absent` lists the controls the grid must not show, from `chooser`, `snapshot`,
  `operator`, `summary` and `paginator`. `footer` checks the cells it names.
- **Match Any**: `listGridFilter` refuses a grid that matches any of its filters
  (its filters would not be ANDed), so filter first, then `VueListGridOperator`.
- **`VueListGridFilterRule`** adds a rule to a column that `listGridFilter` has
  filtered: `listGridFilter` sets a column's first rule and replaces its filter.
- **`VueListGridOpenRow`** clicks a row, which opens it in a grid with no selected
  action whose zooming isn't disabled; `listGridZoom` presses the row's View Detail
  button. Follow it with `pushEditContext`, as for `View Detail` below.
- **`VueListGridContextMenu`**: `View Detail` opens the row's edit view in this
  window: follow it with `pushEditContext` for the row's document, as the
  executor's contexts don't follow a call. `Popout Detail` opens it in a new tab,
  which `CheckOpenedTab` checks. A grid that continues the conversation has no
  context menu.
- **`VueListGridUnselect`** is for a grid with a selected action: a click on its
  selected row runs the action with no row, which clears its `selectedIdBinding`.
  `listGridSelect` selects a row.
- **`VueListGridDismissError`**: a grid shows a Warning dialog when the server
  answers a fetch with an error. `RespondToRequests` on `*/smartlist*` with a body
  such as `{"response":{"status":-1,"data":"..."}}` and `times` 1 makes one.

`skyve-war/src/test/java/sail/kitchenSink/vueListGrid.suite.xml` uses each of them;
see [Kitchen sink: Vue list grid](#kitchen-sink-vue-list-grid).

### Writing your own call

An application's own call can use the browser control the same way the standard
calls do, by extending `org.skyve.sail.call.AbstractSailCall` instead of implementing
[`SailCall`](#scripts-and-calls) directly. The base:

- checks the step's parameters against the names the call takes, so an unknown
  name fails with a message naming the call and the names it takes;
- gives the call its leg as an `AbstractSailCall.Context`: `driver()` and `control()` for the
  browser running now (they follow a restart), `selenide()`, `baseUrl()`, `runToken()` (what
  `{run}` gives) and `timeout()` (`sail.timeoutSeconds`, for a wait that takes no `timeoutMillis`);
- fails with an `IllegalStateException` if the automation runs without a browser.

Put the class in the application's own test source, in its own package, not under
`util`: `skyve:assemble` deletes every file under the application's
`src/test/java/util` before it copies the bases in.

```java
package sail.calls;

import java.time.Duration;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.browser.NetworkConditions;
import org.skyve.sail.call.AbstractSailCall;
import org.skyve.sail.call.SailCallParameters;

/**
 * Slows the leg's browser to a mobile network, until {@code org.skyve.sail.call.Online}.
 * <ul>
 * <li>{@code speed}: {@code slow3g} (the default) or {@code fast3g}</li>
 * </ul>
 * Its variable, if the step names one, is the speed. Needs {@code NETWORK_CONDITIONS}.
 */
public final class MobileNetwork extends AbstractSailCall {
	enum Speed {
		SLOW_3G(400, 400, 400),
		FAST_3G(150, 1600, 750);

		final int latencyMillis;
		final int downKbps;
		final int upKbps;

		Speed(int latencyMillis, int downKbps, int upKbps) {
			this.latencyMillis = latencyMillis;
			this.downKbps = downKbps;
			this.upKbps = upKbps;
		}
	}

	/** Takes speed. */
	public MobileNetwork() {
		super("speed");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Context context) {
		Speed speed = parameters.choice("speed", Speed.class, Speed.SLOW_3G);
		slow(require(context, NetworkConditions.class), speed);
		return speed.name();
	}

	static void slow(@Nonnull NetworkConditions network, @Nonnull Speed speed) {
		network.throttle(Duration.ofMillis(speed.latencyMillis), speed.downKbps * 1000L / 8L, speed.upKbps * 1000L / 8L);
	}
}
```

A script runs it as `<call className="sail.calls.MobileNetwork"><parameter name="speed" value="fast3g" /></call>`.

The standard calls follow these rules, and an application's calls should too:

- **Read every parameter before the first `require`.** Then a mistake in the
  script (a missing or bad value) fails on every browser, and only a valid step skips.
- **Get capabilities only through `require(context, Interface.class)`.** It names
  the call in the skip message. Use `context.control().supports(...)` only where the
  call has a fallback.
- **Read parameters with `SailCallParameters`**, so the messages match the standard calls':
  - `required` and `optional`, where a blank value counts as left out;
  - `bool`, `integer` and `requiredInteger`, each with a minimum;
  - `list`, comma separated;
  - `choice` and `requiredChoice`, which take an enum constant's name in any case, with or
    without underscores (`fast3g` is `FAST_3G`).
- **Throw the right exception.** Throw an `AssertionError` for what the call checks and
  finds wrong, and an `IllegalArgumentException` for a parameter it can't use. See
  [Scripts and calls](#scripts-and-calls) for what each exception does to the run.
- **Check that a record began before the call's own step.** A call that reads the
  request log or the dialogs calls `requireWatchingBefore(context, log.watchingSince(),
  "request log")` first, as `CheckRequests` does
  ([When watching begins](#capabilities)).
- **Document it the way the standard calls are.** The class Javadoc lists each
  parameter with its default, the variable, and what the call needs.

**Testing a call without a browser.** `org.skyve.sail.browser.FakeBrowserControl`
implements every capability's interface and records each operation called, in order,
as text. `FakeBrowserControl.supportingAll()` has every capability;
`new FakeBrowserControl("firefox")` has none. The `with...` methods give it the
requests, dialogs, cookies, held requests and tabs a call should find.
`AbstractSailCall.Context` can only be made by the harness, so test what the call
does with the interface, as `MobileNetwork.slow` takes it:

```java
@Test
void fast3gThrottles() {
	FakeBrowserControl browser = FakeBrowserControl.supportingAll();
	MobileNetwork.slow(browser, MobileNetwork.Speed.FAST_3G);
	assertEquals(List.of("throttle PT0.15S 200000 93750"), browser.calls());
}
```

Test what is in `run` itself, reading the parameters and the skip, in a SAIL IT, as
`StandardCallsSailIT` does.

### Test files

`org.skyve.sail.SailTestFiles` makes files for upload steps, so a test does not need
a fixture in the repository (JPEG photos, a file of zeros of any name and size, and a WebM video). It is separate from `SailMedia`, which writes a run's
evidence. Every method returns the file's absolute `Path`.

| Method | Makes | Reused when |
|---|---|---|
| `photo(long bytes)` | a JPEG of exactly that many bytes (`photo-<bytes>.jpg`); one byte over a limit tests the limit | the file is that size |
| `photo(int width, int height)` | a small labelled gradient JPEG of that size in pixels (`photo-<w>x<h>.jpg`) | its header has those dimensions |
| `oversizePhoto()` | a 9000 by 7000 JPEG of about 14 MB, over Skyve's 10 MB upload limit, which a page must redraw smaller | the file is over 10 MB |
| `file(String name, long bytes)` | a file of the name you choose and exactly that many bytes, all zeros, that is not an image (so a page does not redraw it smaller), for a file a page must refuse, e.g. `file("too-large-12582912.bin", 12L * 1024 * 1024)`; 0 bytes is an empty file. The name must be a plain file name: no `/` or `\`, not empty, `.` or `..`, and not ending in `.partial` or starting with `photo-` or `video-` (`IllegalArgumentException`) | the file is that size |
| `video(WebDriver, long bytes)`, `video(WebDriver, long bytes, Duration timeout)` | a playable WebM of at least that many bytes (`video-<bytes>.webm`), 640 by 360; the timeout defaults to `sail.timeoutSeconds` | the file is at least that size |

The video is recorded in the browser the driver drives (a canvas of noise, `captureStream`,
`MediaRecorder`), so ffmpeg is not needed, and it takes about a second for every 3 MB. The photos need no
browser. Files go under `target/sail-test-files/` (`SailTestFiles.FOLDER`), are written under a temporary name and then moved into
place, and are the same every run (the video's noise aside), so JVMs that share the folder don't collide. Like any
`MediaRecorder` WebM, the video's header has no duration: a `<video>` reports an infinite one until it has seen the end.

```java
Path photo = SailTestFiles.photo(10L * 1024 * 1024 + 1);
Path video = SailTestFiles.video(driver, 6_000_000L);
```

### Promoting a capability to an op-code

There are no op-codes for these, and `sail.xsd` is unchanged. A capability becomes an
op-code once it has an implementation for Chromium **and** Firefox, so a script written
with it runs in both. A script that uses such an op-code then declares the capabilities
it needs, so a browser without them skips it, as a `<call>` does today. Until then, a
`<call>` is the way, and its skip is the declaration. Request interception, the request log, init scripts and
dialogs are the first candidates (WebDriver BiDi can do them in Firefox); network conditions, quota and lifecycle stay
Chromium-only until BiDi settles.

### Device profiles

`StartDevice` and `RestartDevice` put a leg on a named browser profile (see
[Devices and browser profiles](#devices-and-browser-profiles) for what survives a
restart). `org.skyve.sail.SailProfiles` owns where those profiles live and when they go.

**Where.** Every profile is the folder `<root>/<run token>-<pid>/<profile>`, the pid being
the JVM's. The root is the setting `sail.profiles` (`-Dsail.profiles=...`, `SAIL_PROFILES`,
`sail.properties`, as any [setting](#settings)), `target/sail-profiles` under the working
directory by default. Each run starts with new devices, because the run token
([The run token and variables](#the-run-token-and-variables)) is in the path, and the pid
keeps apart two JVMs (lanes) that start a run in the same millisecond. `SailProfiles` makes
the run folder with a marker file in it, `.sail-run`, which the sweep looks for. Code that
builds its own `BrowserConfiguration.profile(Path)` still owns and deletes its folder.

**When they are deleted.** When a run ends, after its browsers have quit:

- A run that **passed** has its folder `<root>/<run>-<pid>` deleted.
- A run that **failed** keeps it, and prints
  `SAIL device profiles kept for the failed run <run>: <folder>`. A run that was skipped counts as not
  passed, so its folder is kept too, and the message says "failed run". A run folder that holds only its
  marker (no browser started on a profile in it) is deleted either way.
- A run of its own ends when its `runResources`, `runFiles` or `runStrings` call returns,
  or its suite member does. A run shared with `shareRunAcrossCalls()` ends when the
  scenario is closed: `SailScenario.close()` (a plain method; `SailScenario` is not `AutoCloseable`)
  stops a kept browser, then ends the shared run's profiles. That run failed if any of its calls threw.
  Calling `shareRunAcrossCalls()` again ends the run shared so far in the same way, and after `close()` no
  run is shared. `AbstractInterpretedSailScenario` closes its scenarios in its `@AfterAll`
  (`closeScenariosAndReleaseServer()`), each even if closing another fails; a test that builds its own
  shared scenario closes it itself, in a `finally`.
- The single-renderer bases, `AbstractPrimeFacesInterpretedSail` and `AbstractSmartClientInterpretedSail`, don't run
  through `SailScenario`, so a `StartDevice` in one of their tests leaves its folder to the sweep.

**Settings.**

| Setting | Values | Default |
|---|---|---|
| `sail.profiles` | the profile root | `target/sail-profiles` |
| `sail.profiles.keep` | `failed` keeps a failed run's folder; `all` keeps every run's; `none` deletes every run's | `failed` |
| `sail.profiles.keepHours` | a whole number of hours above 0: how old a run folder must be before the sweep deletes it | `12` |

Set `sail.profiles.keep=all` to open a profile after a run that passed.

**The sweep.** Once for each root in a JVM, before the first profile folder under it is given out, `SailProfiles`
deletes the run folders under the root that are old enough and not in use. This catches runs that
were killed, stopped with Ctrl-C or ended in a JVM that never closed its scenario, and the
failed runs that were kept. A folder is deleted only if it:

- is a real folder (a link is never followed) named like a run folder, `<run token>-<pid>` (`[0-9a-z]{8,13}`, the
  run's start time in base 36, a hyphen and digits);
- holds the marker `.sail-run`, so it is a folder `SailProfiles` made. Anything else under the root, whatever its
  name, is left alone;
- is not one of this JVM's runs;
- is older than `sail.profiles.keepHours` by both its token's start time and the newest last-modified
  time of any file inside it;
- is not in use: no profile in it has a Chrome `SingletonLock` that names a live process. On macOS and Linux the
  lock is a symbolic link to `host-pid`, and the pid is checked with `ProcessHandle.of(pid)`.

Before it deletes a run folder (a passed run's, or one the sweep found), `SailProfiles` renames it under the root,
to `<run token>-<pid>.deleting-<pid>` (the second pid the deleting JVM's), and deletes its marker last. On Windows,
where Chrome's lock is a file, a folder with a profile in use can't be renamed, so it is skipped whole rather than
partly deleted (not verified on Windows); and two JVMs sweeping at once can't both delete one folder. A delete that
stops halfway leaves the renamed folder, with its marker, and a later sweep deletes it.

Several JVMs (parallel lanes) can share a root. Housekeeping never fails or skips
a test: a folder that cannot be deleted or checked gets a one-line warning,
`SAIL device profiles: could not delete <folder>: <reason>`, and is left for a later sweep.

**Chrome and Edge launch flags.** A profile's bulk is Chrome's own background downloads, not the application's
data. Chrome and Edge now start with:

- `--disable-component-update`, which stops `component_crx_cache`, `WasmTtsEngine`, `CertificateRevocation`
  and the other components;
- `--disable-features=OptimizationGuideModelDownloading,OptimizationHintsFetching,OptimizationTargetPrediction,OptimizationHints`,
  which stops `optimization_guide_model_store` and `OnDeviceHeadSuggestModel`.

Both are needed. Measured on Chrome 158, headless, after loading a page with a service worker and keeping the
browser open for 240 s, a profile was **151 MB** without them (`optimization_guide_model_store` 47 MB,
`component_crx_cache` 47 MB, `WasmTtsEngine` 25 MB, `CertificateRevocation` 9 MB, `OnDeviceHeadSuggestModel` 8 MB) and
**12 MB** with both: a saving of about 139 MB per profile. (The device profiles of a `StandardCallsSailIT` run, whose
fixture page stores almost nothing, were about 8.5 MB each; an application's profile adds its own data, such as its
cache and IndexedDB.) A restart on the same folder still kept IndexedDB, CacheStorage, the service worker
registration and a persistent cookie. Chrome honours only the last `--disable-features`, so the features of any
`--disable-features` in a configuration's `arguments(...)` are merged with the built-in list into the one argument
(each once, in order). The flags apply to every SAIL Chrome and Edge, with or without a profile. Edge gets the same
flags, but nothing was measured on Edge, so what they save there isn't known. Not measured either: headed Chrome and
runs longer than 240 s.

## The Suites

### Kitchen sink: conformance

The kitchen sink scripts are the renderer conformance scripts. They exercise
every op-code that the renderer supports against the `kitchensink` module's
fixtures. They are the members of the kitchen sink suite,
`sail/kitchenSink/kitchensink.suite.xml`, which `KitchenSinkSuiteSailIT` runs
(tags `sail` `smoke`):

| Member | Covers |
|---|---|
| `pf/pf-kitchensink-sail.xml` | PrimeFaces conformance (below) |
| `pf/pf-kitchensink-row-link.xml` | PrimeFaces: a data grid row's Run From Row link, declined and confirmed, by the row's text and, in a second row, by its number. Its own `testStrategy="Assert"`. |
| `sc/sc-kitchensink-sail.xml` | SmartClient conformance (below) |
| `sc/sc-kitchensink-sail-find.xml` | SmartClient: finding by content: list grid filters and sorting, values the server generates (`captureValue`, one with a `pattern`, and `{var:name}`), combo and radio options by code or label, lookup rows by their text, a model's list grid (filtered, sorted and read by `captureCell`), and a delete refused because another record refers to the row. Its own `testStrategy="Assert"`. |
| `scenario/kitchensink-scenario.xml` | A one-file scenario: PrimeFaces' external UX/UI makes a lookup value and keeps its number, then SmartClient, in the same browser, finds it by the number and `{run}` and deletes it. Locked (`lockTestStrategy="true"`). |
| `scenario/kitchensink-grid-rows.xml` | A one-file scenario, in PrimeFaces' external UX/UI and then in SmartClient: makes an Ordered Grid Fixture with 55 rows by its Fill Rows action, reopens it from its list, and changes, saves and checks its 55th row, found by its text past the 50 rows an observation shows; then deletes it. It gives the SAIL-to-task converter's oracle a row read with the `rows` tool. Locked (`lockTestStrategy="true"`). |

The suite shows the suite features that the admin suite does not need:

- **No bracket.** Each member makes and deletes its own data, made unique with
  `{run}`, so the suite can run again and again against any disposable server,
  and no member requires another.
- **A default strategy.** `testStrategy="Verify"` on the suite is the default
  for the two conformance scripts, which state none, so a run lists every
  failure. The find and row link scripts state their own `Assert`, which wins.
  Run on their own, outside the suite, the conformance scripts run under
  Assert, the default.
- **A lock.** The scenario members are locked: `kitchensink-scenario.xml`'s
  second automation deletes the row it found, and each automation of
  `kitchensink-grid-rows.xml` checks what it changed and deletes its fixture,
  which must not carry on after a failed check, so a run's
  `-Dsail.testStrategy` is not applied to them. Each scenario's own
  `testStrategy="Assert"` is the default for its automations.
- **Evidence.** `evidence="failures"` keeps a screenshot and the page of each
  failure in `target/sail/failures`, unless the run names a directory or asks
  for more with `sail.evidence`.
- **A supplied variable.** The scenarios sign in with `{var:password}`.
  `KitchenSinkSuiteSailIT` supplies it in code,
  `settings().variable("password", "admin")`; `-Dsail.var.password` or
  `SAIL_VAR_PASSWORD` beats that, and is how `SailRunIT` supplies it:
  `-Dsail.run=sail/kitchenSink/kitchensink.suite.xml -Dsail.var.password=admin`.

The kitchen sink ITs keep only what needs Java: `PrimeFacesKitchenSinkSailIT`
switches to SmartClient with PrimeFaces' own user menu and checks
`<switchMode/>` back, and checks the find and window steps' failure messages;
`SmartClientKitchenSinkSailIT` checks the find and window steps' failure
messages. `KitchenSinkScenarioSailIT` runs the scenario of three files.

`pf-kitchensink-sail.xml` has these interactions:

- sign in failure and success;
- lookup values created and found by `{run}` content;
- ListGridFixture: the same lookup values in a Vue list grid and a PrimeFaces
  data table, chosen by each list grid's `componentBuilderClass` property
  (`vue`, `faces`). The same steps run on each grid: count, select, zoom, New,
  and delete from the zoomed record;
- generated `testDataEnter`;
- `dataEnter` and `testValue` on every KitchenSink widget, with values checked
  again after server round trips;
- data grids: container, ordered and inline grids;
- ActionsFixture: toolbar, form and tab buttons, change events and uploads,
  an upload that is refused, a click low on the page straight after an
  upload (PF), a row's cell and the view's title;
- DialogsFixture: confirmations and server-side questions, answered yes and no;
- EscapingFixture: zoom in and out;
- contexts, links, a map, and `execute`;
- windows, back and refresh: a link into a new window where a lookup value is
  made, a nested window opened by `href`, a PDF in a new window, then back and
  refresh with a `testValue` after each;
- menus;
- switch mode;
- sign out.

`sc-kitchensink-sail.xml` covers the same ground for SmartClient, except
membership and ListGridFixture (`componentBuilderClass` only applies to
PrimeFaces). It also clicks the ActionsFixture's Run From Row link in a row,
declined and confirmed, which PF does in its separate row link script. It opens
the kitchen sink's Condition Node Tree and List Attribute Calendar menu items by
URL, with `navigateTree` and `navigateCalendar`, and checks that each page shows
no error. The SC kitchen sink also covers ConditionsFixture's visible and
enabled conditions: it enters a value in its slider, then turns Show and Allow
off and on, checking with `testWidget` that a slider and a password field are
hidden, disabled and enabled again. Its list membership (the kitchen sink's only
one) is covered in SmartClient by the admin suite only.

The SmartClient windows interaction also presses the List Grid Fixture's list
grid tools: Deselect, which clears the selected id, and Refresh, which shows
the lookup value made in the new window. PrimeFaces has no such tools, so its
kitchen sink reloads the page instead, and `windowAndToolFailures` checks why
`listGridTool` fails there. Each kitchen sink IT's window failure test checks
the window steps' failures: a link that loads its page in the same window
under `window="new"`, a link that opens a new window without it,
`closeWindow` with no window to close, and `navigateBack` with no earlier
page; and that a window an interaction left open is closed when the
interaction fails.

Both kitchen sinks make their records unique with `{run}`, so they can be rerun
without resetting the database.

Kitchen sink fixtures for the newer steps:

- `KitchenSink.combo` and `KitchenSink.radio` have codes `one`, `two` and
  `three`, and labels `First`, `Second` and `Third`, for `dataEnter match`.
- `LookupDescription` has a `number` that its Bizlet sets from a number
  sequence when a value is first saved. It is the generated value for
  `captureValue`. Its default query, listed by the "Lookup values" menu item,
  has the text column `description` and the number column `number`, for
  `listGridFilter` and `listGridSort`.
- `KitchenSink.lookupDescription` picks from the same lookup values, for
  `lookupDescriptionPick rowContaining` and `lookupDescriptionAutoComplete
  pick`. The kitchen sinks also read a lookup value's number from its list cell
  with `captureCell`.
- ModelLookupFixture's inline data grid `rows` has model lookup description
  columns, `selection` and `singleSelection`, which the form above it also
  has. The SC kitchen sink sets them in a new row, and changes one again
  after `dataGridEdit`.
- `OrderedGridFixture` (the "Ordered Grid Fixtures" menu list) is saved and has
  three ordered collections:
  - `rows`, a data grid whose rows are added through their own view. Both
    kitchen sinks add three rows, `dataGridMove` them, save, and reopen the
    fixture from its list to check each row's position with `captureCell` and
    a `pattern`.
  - `lines`, an inline data grid. The SC kitchen sink adds lines inline, moves
    one, edits one, saves and checks their positions once reopened (the PF
    kitchen sink types into the KitchenSink inline grid's cells, a combo by code
    and by label, and a ModelLookupFixture inline row's lookups; the converters
    scripts type into inline cells of every converter in both renderers).
  - `members`, an ordered list membership of lookup values. `dataEnter`
    assigns members in the order its value names them in SC, and in the
    candidates' order in PF. Both kitchen sinks then reorder them with
    `listMembershipMove` (a drag in SC; PF's move up and down buttons, which
    Skyve shows for an ordered membership), save, and check
    their order once reopened.
- ListGridFixture's "PrimeFaces data table of column types" has a filter
  parameter (`text` not null), so SmartClient completes its criteria in the
  browser; the SC kitchen sink filters its time column there.
  PF does not use that grid.
- ActionsFixture's Upload action refuses a file named `sail-refused.txt` with
  "The file sail-refused.txt already exists" (an `UploadException`), as Upload
  Backup refuses a backup that exists, and one named `sail-invalid.txt` with
  "The file sail-invalid.txt is not a valid upload" (a `ValidationException`),
  and one named `sail-unavailable.txt` as an unavailable action ("This action
  is no longer available."), for `upload testSuccess="false"`. The upload page
  shows the first two as the upload's problems, and the third as the refusal of
  an unavailable action. A file it takes adds a growl, "Actions Upload took the
  file", which the upload page carries to the view as it closes.
- ActionsFixture's rows grid has a Run From Row link in each row, whose action
  asks for a confirmation, for `dataGridLink`.
- ListGridFixture shows `selectedVueId`, the selected id of its first list grid,
  for `listGridTool tool="clearSelection"`. It has two blurb links with
  `target="_blank"`, for `navigateLink window="new"`: "Open a new lookup value in
  a new window", and "Open a PDF in a new window", which opens the kitchensink
  module's resource `sail-new-window.pdf`. Chrome shows a PDF in the new tab,
  headless or headed, and the tab closes like any other.
- `ListAttributes` has dates and times on converters other than the defaults
  (`monthFirstDate` MM_DD_YYYY, `twelveHourDateTime` MM_DD_YYYY_HH_MI,
  `monthNameTimestamp` MMM_DD_YYYY_HH_MI_SS, `twelveHourTime` HH_MI_SS) and a
  date time shown as a date (`dateTimeAsDate`, MM_DD_YYYY_DateTime; its Bizlet
  keeps it equal to `dateTime`), listed by ListGridFixture's "Vue list grid of
  column types". The PF kitchen sink filters each one with values written as
  their cells show them, including `05/06/2026` against a `06/05/2026` that
  would match if day and month were swapped, and `dateTimeAsDate` by day with
  each operator; both recorder round trips record and replay such filters
  unedited.
- `RerenderFixture`, which has no menu item, mirrors the Biz Hub Apps weekly
  timesheet's week ending date: Week Ending Date is a date shown by a text
  field whose change handler and blur handler both rerender the view. Its
  Bizlet counts the rerenders the server is sent for Week Ending Date outside
  the conversation, so two sent at once count as two, and Show Rerender Count
  shows the count, for `SmartClientRerenderOnceSailIT`.

`KitchenSinkScenarioSailIT` and the suite's scenario member are the
conformance for [scenarios](#scenarios): in the three files, PrimeFaces makes a
lookup value and keeps its number, then SmartClient finds it by the number and
`{run}` and changes it, and PrimeFaces finds the change and deletes it.

### Kitchen sink: converters

`kitchensink.ConvertersFixture` has an attribute for each of the
60 converters (`ConverterName`), named after it in lower camel case
(`DD_MMM_YYYY_HH24_MI` is `ddMmmYyyyHh24Mi`) and labelled with the converter's
name, of the type the converter takes, and `plainDecimal2`, a decimal with no
converter. Its edit view groups them (dates, date times, timestamps, date times
and timestamps shown as dates, times, numbers) in bordered forms, each with an
inline data grid of `ConvertersFixtureRow` (the same attributes), and a query
per group (`qConvertersDates`, `qConvertersDateTimes`, `qConvertersTimestamps`,
`qConvertersDateOnly`, `qConvertersTimes`, `qConvertersNumbers`) lists its
columns: the list views are the PF Vue list grid and the SC list grid, and
`ConvertersDataTables` shows the same queries as PrimeFaces data tables. Its
menu list, "Converters Fixtures", shows a few non-default converters and
`plainDecimal2` (the recorder round trips' sample). `ConvertersFixtureBizlet`
stores the absolute converter's value negated when a fixture is created with a
name that ends with " negative", once, so that the scripts check both how a
stored negative is shown and what a later save without typing stores: the record
is saved again with OK, which stores its magnitude in PrimeFaces (the absolute
column's `lessThan 0` filter finds no row) and keeps the negative in SmartClient
(it finds the record, as does `equals -7.50`).

The converters suite, `sail/kitchenSink/converters.suite.xml`, which
`ConvertersSuiteSailIT` runs (tag `sail`), has a member per group and renderer
(`pf/pf-converters-<group>.xml`, `sc/sc-converters-<group>.xml`), each
independent with its own run token, so it needs no bracket;
`-Dsail.suite.only=pf/` runs one renderer's, and
`-Dsail.suite.only=pf/pf-converters-dates` one script. In each script, records
a, b and c (and d and e in the numbers group) are typed into every field as a
user types them, and into an inline grid row with the next record's values (so
that a cell's value differs from its field's); both are checked with `testValue`
after the save and once reopened from the list; then each list grid is filtered,
column by column, with values written as the cells show them, and the rows each
filter leaves are counted and named. The values catch a day and month swapped (a
is 05 Jun, b 06 May), a day above 12, 12 hour times at PM, noon and midnight,
month names, seconds, negatives, separators, `$` (typed, not shown), percentages
typed with and without `%` and over 1000%, rounding past the shown places,
durations rounded to the minute (`0:20` for 0.33333 hours, `0:29` for 0.49166,
`2:30` for 2.4999, `-0:01`, `1:00` for 0.99999, typed with decimal minutes), the
absolute converter's stored negative shown as its magnitude, and values half way
between two shown values (1.005 is `1.01`, -2.345 is `-2.35`, 0.12345 is
`12.35%`), a negative that rounds to zero (`0.00`) and the largest whole number
a browser holds exactly (9,007,199,254,740,991). `ConvertersFixtureBizlet`
stores the values a field does not keep when they are typed, for a fixture whose
name ends with " half way". The rules they check are in [Converters](#converters).

### Kitchen sink: cockpit

The cockpit suite, `sail/kitchenSink/cockpit.suite.xml`, which
`CockpitSuiteSailIT` runs (tag `sail`), has one script per renderer
(`pf/pf-cockpit.xml` on the editorial template, `sc/sc-cockpit.xml`), each
independent. It needs the `demo` customer's cockpit roles. A script marks the
admin's notifications read through `/cockpit`, then sends one from the server
with the Kitchen Sink's Notify Me action (`modules.kitchensink.KitchenSink.actions.NotifyMe`,
which notifies the signed-in user with a link to their contact; the view's
required Text is typed first, as the server validates the bean before an
action), waits for the push to reach the cockpit's badge and checks the page did
not load again; opens the panel and checks it docked and the page made room for
it; opens another page and checks the panel is still open; in SmartClient,
sends record links with a module the desktop does not know or a document that is
not a plain name and checks each is refused with the view unchanged; and marks the
notification read and checks the badge clears. Each wait is a `waitFor` on what
the step names (the module loading, the push, the counts fetch, SmartClient's
reflow).

### Kitchen sink: inbox

The inbox suite, `sail/kitchenSink/inbox.suite.xml`, which `InboxSuiteSailIT`
runs (tag `sail`), tests the cockpit's Inbox tab, with one script per renderer
(`pf/pf-inbox.xml` on the editorial template, `sc/sc-inbox.xml`), each
independent, and a restore member, `99-clear.xml`. It needs the `demo`
customer, which has the cockpit roles and declares the kitchen sink's inbox
observer (`modules.kitchensink.KitchenSinkInboxObserver`). The observer
registers a stand-in provider, `modules.kitchensink.KitchenSinkInbox`, that
holds each user's items in the server's memory and nothing until an action
gives them some. Three Kitchen Sink actions change the signed-in user's items
and push `inbox` to them: Fill My Inbox (25 tasks: tasks 1 to 4 overdue, task 2's
title holding an image tag with an `onerror` handler and `**bold**`, task 3
linking to the contacts list, task 4 to the tags query's list, task 5 to a module
that does not exist, task 6 to a notification, which no role opens, the others to
the user's contact), Clear My Inbox (empties
it and mends it) and Break My Inbox (the provider then throws for the user). As
for Notify Me, the view's required Text is typed before an action.

A script clears the inbox and marks the admin's notifications read; opens the
Inbox tab and checks it says nothing is waiting; runs Fill My Inbox and waits for
the push to fill the tab (its count of 25, the group and its first 20 rows) on
the same page; presses Show more and checks the last 5 rows and the focus; checks
task 2's markup shows as text and runs nothing, tasks 1 to 4 are marked overdue,
task 5 has no link, and task 6 has none and says the user has no access to it;
opens the contact and the contacts list from their rows,
in PrimeFaces by a page load with the panel still open; in SmartClient opens the
contact, the tags query's list and the contacts list in the desktop with no page
load, the contacts list with the data source of the admin menu's Contacts item
(`admin_qContacts`, the document's default query); opens a second tab
(`org.skyve.sail.call.SwitchTab`) on the Inbox tab, clears the inbox from the first,
and waits for the second tab to empty on the push with no reload; and runs Break My Inbox, checks the group says it
could not be loaded with Try again and no banner, presses Try again (it waits for
the browser to report the new answer of `GET cockpit/inbox`), and clears the
inbox again. The scripts assert the Inbox tab's own count and its group's, never
the whole badge, which unread notifications and messages left by other suites
also count.

The suite runs with access control on or off. With it on, only the desktop opens
the tags list (its menu item says so), so in PrimeFaces task 4 says it may not be
available in this view; with it off it says nothing. The PrimeFaces script cannot
know the server's setting, so it takes task 4's access from the server's answer
(`here` or `elsewhere`) and checks the row against it; that the answer is right
for each setting is the unit tests' check (`CockpitInboxServletH2Test`). In
SmartClient task 4 opens in the desktop either way.

`99-clear.xml` runs last, after failures too, and runs Clear My Inbox as admin,
so a failed run leaves no items in the badge that the cockpit and Messages
suites assert. The suite writes no row, so it is not `destructive` and needs no
backup. A run killed before its last step leaves the items in the server's
memory until a Clear My Inbox or a restart. Each wait is a `waitFor` on what the
step names (the module loading, the server's answer, the push, a page load).

### Converters

The rules the converters scripts check, and what changed for users:

- **`Decimal2DollarsAndCentsAbsolute`** is for entering positive dollars, or for
  showing a magnitude whose sign the label gives (an amount due, a balance
  carried forward). Its fields show a value without its sign in every renderer.
  In an editable field, a stored negative is saved as its magnitude: in
  PrimeFaces on any save of the form, and in SmartClient once the field has been
  focused (a click into it and out again is enough); a save in SmartClient
  without focusing the field keeps the negative. Show a signed amount that must
  keep its sign in a read-only field, or with the display-only `Absolute*`
  formatters (`FormatterName.AbsoluteTwoDecimalPlaces` ...). Its list column is
  filtered by signed dollars in SmartClient (`-7.50` is -7.5).
- **`Decimal5TimeDuration`** shows hours and minutes: the hours truncated, the
  minutes rounded once, half up, from the exact fraction of an hour (0.49166 is
  `0:29`, 2.4999 is `2:30`, -0.01 is `-0:01`); a value that rounds to no minutes
  is `0:00`. It reads hours, a colon and minutes, each a decimal number (`1:75`
  is 2.25 hours, `-0:30` is -0.5); `1.5` (no colon) is not a duration, in any
  renderer.
- **The other number converters** show the value rounded once, half up, from the
  decimal (1.005 is `1.01` in every renderer, not the `1.00` of its binary
  fraction), grouped in thousands, with no sign on a value that rounds to zero
  (`0.00`, not `-0.00`); a percentage converter shows the value times 100 with a
  `%` (`1,250%`), `SimplePercentage` the whole number of percent without
  grouping (`1000%`). They read the whole text, trimmed: an optional `-`, ASCII
  digits with optional `,` grouping between them and an optional `.` with
  places; a percentage with or without a `%` at its end (rounded to the places
  shown); dollars with or without a `$` before the number or between a `-` and
  it (`$-1.00`, `-$1.00`); whole numbers also an optional `+`. Anything else
  (`12abc`, `1E3` or `1e3`, `12%3`, `1$2`, a `,` not between digits such as `1,`
  or `,1`, other digits than 0-9) is refused in every renderer. A number typed
  with more places than shown is kept to the type's scale by the converter, then
  stored as shown when its form is saved (see
  [Known Limitations](#known-limitations)). The symbols are English whatever the
  JVM's locale. A data file import with one of these converters (the data file
  loaders behind admin's Import Export, a tag's uploaded criteria and similar
  uploads; not BizPort's own import, which reads number cells as numbers) also
  reads the number at the start of a cell (`1,234.50 kg` is 1234.50), as it
  did before.
- **User-visible changes in SmartClient:** 12 hour times show `AM`/`PM` in upper
  case for every locale, as the converters write them and PrimeFaces' pickers
  show them (`02:47 PM`, not `2:47 pm`); a duration field refuses decimal hours
  without a colon (`2.5`), as PrimeFaces does; a date-only date time field keeps
  a value's time unless a different day is typed; a number the filter row cannot
  read shows an error instead of being dropped, and one the advanced filter
  cannot read is cleared from its clause; the absolute dollars column is
  filtered by signed dollars; a list with a date-only column fetches from the
  server when its filter changes.
- **User-visible changes on the server:** a list's `between` and `iBetween`
  exclude their ends, as SmartClient defines them (`iBetween` included them, and
  `between` was not read); Match None of a range, a blank check or a variant
  domain's description now matches the rows outside it, and Match None of a
  description that matches nothing lists every row; rows with no value now
  appear under not-equal, not-contains (and not starts or ends with), not-in and
  Match None of a positive condition, as SmartClient's own evaluation and
  in-memory lists have them, in SmartClient, the Vue list grid and archived
  lists alike; a spreadsheet read by a data file import (as above) is read as
  English text whatever the JVM's locale. The number converters (and
  `DecimalFormatter`, so the number formatters) write and read English numbers
  whatever the JVM's locale. Before, a German JVM showed `1.234,50` and read
  `1.5` as 15 and `12.5%` as 1.25 (while SmartClient and the Vue list grid
  showed `1,234.50`), and whether `1E3` or `1e3` was read as 1000 depended on
  the locale.

### Kitchen sink: Vue list grid

The Vue list grid suite, `sail/kitchenSink/vueListGrid.suite.xml`, which
`VueListGridSuiteSailIT` runs (tag `sail`), checks the list grid PrimeFaces shows
in list views and edit views, as a user uses it. Its rows come from the kitchen
sink's Vue List Grid Fixture: Make Rows makes the given number of `ListAttributes`
rows tagged with the fixture's Tag (row n has Text `<tag> 0n`, Normal Integer n,
Decimal 2 1.25 x n, Constant Enum one, two and three in turn, and only row 1 has
an image), and Delete Rows deletes them. The fixture's grids show only the tag's
rows, so members and runs don't see each other's. Its queries, `qVueListGrid*`, have
an expression column, Doubled (`bean.normalInteger * 2`), which is shown and sorts
but has no filter. Each member is independent and deletes its rows at the end:

- `pf/pf-vue-list-grid-tools.xml`: the toolbar and paginator of the fixture's "Rows
  with conditions" grid: the column chooser, the summaries (Count counts each
  column's values, Min and Max include Text, Avg only the numbers), sorting the
  expression column, two filters under Match All and Match Any, a column's filter
  with two rules, paging, and a snapshot made, applied, updated and deleted.
- `pf/pf-vue-list-grid-conditions.xml`: the conditions that disable New (`disableAdd`,
  and `disabled`, which disables New in a Vue grid) and opening rows (`disableZoom`),
  turned on and off by the fixture's check boxes; a grid with a selected action, whose
  row is selected and unselected; a grid in a box 180 pixels wide (a stacked toolbar
  and a compact paginator); a grid with a query parameter and every tool hidden; an
  aggregate query; the row context menu; New, which puts the grid's filter parameter
  in the new row's URL; and the dialog a grid shows when its rows fail to load.
- `pf/pf-vue-list-grid-list-view.xml`: the list view of `qVueListGridRows` over 40
  rows: its floating New, thumbnails (and the query's empty thumbnail), markup
  rendered as HTML, a hidden column shown with the chooser, the header pinned under
  the page's header as the page scrolls, the stacked toolbar and the uncentred, then
  stacked, paginator of a window 560 pixels wide, a row opened with a click on it,
  and the filter, sort and page size it keeps when the user comes back to it.

A run stopped before a member's `<after>` leaves that member's rows behind, in the
table the kitchen sink suite's SmartClient List Attributes list shows too. A few
hundred leftovers push that suite's new rows out of the rows the list shows, and its
find member fails. Delete them with the fixture's Delete Rows: the tags are `vt`, `vc`
and `vl` followed by the run's id, and `ve` for the PrimeFaces kitchen sink's Escaping
Fixture interaction, which makes 50 rows for its view's list repeater.

### Admin: application suite

The admin suite tests the admin module as an application, through its menus,
as an administrator would use it, in both renderers. It is
`sail/admin/admin.suite.xml`, run by `AdminSuiteSailIT` (tags `sail` `admin`
`destructive`): a backup and restore bracket around independent members for
PrimeFaces (`pf/`, tablet, and one phone member) and SmartClient (`sc/`).

| Member | Role | Covers |
|---|---|---|
| `00-precondition.xml` | set-up, PF | No "SAIL restore marker" data group is left over from an earlier run |
| `00-backup.xml` | set-up, a scenario: PF, then SC | In each renderer: clears the completed jobs list (PF with its Refresh button), backs up with no redaction, and waits for the backup job. SC then checks that both backups are listed; its view has no Refresh Backup List button, so the timed `testGridRows` fetches the list again. |
| `00-marker.xml` | set-up, SC | Leaves the restore marker data group, after the backups, for the restore to remove |
| `pf/01-session.xml`, `sc/01-session.xml` | member | User Dashboard and Update My Details; sign in with a bad password, an unknown user and the right one; sign out and in; Update My Details again |
| `pf/02-contacts-communications.xml`, `sc/02-…` | member | Contact create, find, change and delete, with an image upload and a declined delete; Communication Templates; Communications: every tab, attachments, and the send actions' refusals; generated contacts (`testDataEnter`) from the contacts query |
| `pf/03-security-admin.xml`, `sc/03-…` | member | Data Groups; Groups (roles through list membership); the User wizard; the new user signs in, sees a role-filtered menu and changes their password; Sign In History; Security Log; Configuration tabs; Mail Log; generated data groups (and, in SC, a generated group with a role), each saved twice |
| `pf/04-devops.xml`, `sc/04-…` | member | Control Panel (every tab, a query, cache statistics, generated SAIL); Data Maintenance (the backup list, import/export; in PF also a save and the upload backup page); Document Creator, and its Submit refused (PF without a module, SC without an output location); Monitoring Dashboard |
| `pf/05-reports-misc.xml`, `sc/05-…` | member | Audits, System Dashboard, Document Numbers (and generated ones), and that the backup job completed |
| `pf/06-import-export.xml`, `sc/06-…` | member | Data Maintenance Import/Export for Contact: an import definition from an uploaded spreadsheet (`sail/files/sail-import-contacts.xlsx`), Clear Import and Run Import each declined then confirmed, the three imported contacts found in the Contacts list; an export definition, Reset Columns and Run Export; both definitions and the contacts deleted |
| `pf/07-reports.xml` (a scenario: SC, PF, SC, PF, SC), `sc/07-…` | member | SC: the report tools in the menu; a report designed with constant and BizQL datasets, the BizQL parameter added for the query and refused until typed; a duplicate name refused; Test Query (and its refusal for a missing class), Test Report, the template download and specification export; Report Schedules following the enabled flag; Report Manager export (refused with nothing selected), validate-only import, an invalid file refused, import and re-import. PF (the Reports list and scheduling are PF only): the report listed and run with a parameter; scheduling refused while a parameter is required, then without Run As or a recipient; a schedule saved and read back. SC then finds it in Report Schedules and deletes it |
| `pf/08-tags-communications.xml`, `sc/08-…` | member | Two tags loaded from a spreadsheet (`sail/files/sail-tags.xlsx`) and combined (intersect, union, except, an untagging upload, Clear), each count asserted; Tag All on a third tag; Copy Tag To User; a communication to a tag: Get Count, Get Results, Create Files, the batch listed, zipped, its delete declined then confirmed; a Bulk Document Action that deletes the tagged contacts. SC also: Snapshots made, reordered, copied and deleted. Tags and Snapshots are SC menu items; PF reaches Tags through the `qTags` list |
| `pf/09-operations.xml`, `sc/09-…` | member | Data Refresh refused without an option, then run and read through its job; a refresh notification logged, not sent, in the Mail Log (mail settings restored afterwards); Control Panel cache eviction by its entry counts, and a built-in cache refusing to stop; Monitoring Dashboard Save and Purge. SC also: User Hits counting, a content item in the Content list, Reindex Data, Reindex Content and Reindex read through their jobs |
| `pf/10-phone-smoke.xml` | member | The admin menu items the phone UX/UI shows, in a phone browser |
| `pf/12-refused-link.xml` | member | A link to the Tags list, which is SmartClient only. With access control on: the refusal page, its one button, and the list in SmartClient after it; then back to PrimeFaces, where the link is refused again. With access control off nothing is refused, and it checks that the list opens |
| `pf/11-user-list.xml`, `sc/11-…` | member | Create Users refused without a group, without addresses and with a bad address; then run as a job whose log and the Users list show two users, one of whom signs in once given a password; Invite Users (with `mailBogusSend` on, which it leaves on) and its invitations in the Mail Log; the User wizard's Back steps and password mismatch; Generate Unique User Name and Generate Password, whose password signs in to the change password page |
| `pf/98-destructive.xml`, `sc/98-…` | member | Clears the completed jobs list; Configuration saved with safe values (`mailBogusSend` on, so mail is only logged); a mail send that is refused; generate tagged test data, check that its job cannot be rerun, and delete the data; delete completed jobs (declined, then confirmed) |
| `sc/99-truncate.xml` | member | Checks that a backup is listed, then truncates all data, keeping the bootstrap user, and checks the result |
| `99-restore.xml` | restore, a scenario: SC, PF, SC | SC restores the newest backup, its own (declined, then confirmed), waits for the restore job, signs in again, checks that the marker has gone and deletes its backup. PF checks that the marker has gone, selects its own backup, declines a restore of it and deletes it, then uses Update My Details. SC then uses Update My Details. |

The SC members mirror the PF ones file by file and interaction by
interaction. They also cover the menu items and actions that only SmartClient
has, among them User Hits, Heap Dumps, Report Manager, Snapshots and Tags. SC's
98 also drops the content index and reindexes, and truncates the audit log.
Where a function is split between the renderers, a member is a scenario:
report design is SmartClient only, and the Reports list and scheduling are
PrimeFaces only, so `pf/07-reports.xml` moves between them.

**How the functional members were written.** The metadata gives the steps:
the menu (`admin.xml`), the documents' attributes and conditions, and the
views' tabs, bindings and actions. The action and Bizlet Java gives the
assertions: what each action changes, refuses and says. Each step that does
something is followed by a check of what it did (a count, a value, a listed
row, a job's status and log, or a sign in that works only if it worked), and
refusals are covered where the Java has one. What could not be driven or
checked is recorded in an XML comment where the step would be: downloads
(no step reads one), job logs and mail log details (blurbs, read with
`testScript`), Run Job Now (hidden while the job scheduler is off), a link
that only an email carries, and Heap Dumps (nothing in the UI makes one).

**The bracket.** The three set-up members run first, in this order: a marker
made before the backups would be in them, so the restore could not show that
it restored. Every member requires the set-ups, so when one fails nothing
else runs. `99-restore.xml` requires `00-precondition.xml` and `00-backup.xml`:
it runs last, after failures too, including a failure of the truncate, but only
when those passed, so it never restores a backup that is not this run's. The
bracket uses both renderers whatever the selection: two backups are made, one
in each, there is one real restore, the first step of the restore member, so
that nothing can fail before the data is back after `sc/99-truncate.xml`, and
both backups are deleted.

**Independent members, in an order.** Each member signs in, makes what it
needs with its own run token, and cleans up; none requires another. The order
still matters for one thing: both 05 members check the backup job's row in the
completed jobs list, and both 11 and both 98 members clear that list, so the 11
members run after both 05 members, the destructive members run after every
other member, and `sc/99-truncate.xml` runs last, just before the restore. The
06 and 08 members use fixed contact names (their spreadsheets cannot hold the
run token), and 06 the one Contact import definition, and each asserts first
that none is left over; the 11 members use a generated user name family. So a
failed run of one of them, outside the suite's restore, leaves data that fails
the next run; reset the server's data then. Each 98 member clears the list first, so that a row
the other renderer's 98 left, if it stopped early, cannot satisfy its waits.

**Running part of it.** `-Dsail.suite.only=pf/` or `sc/` chooses one
renderer's members; `-Dsail.suite.only=03` both 03 members. The bracket always
runs, in both renderers. Each
member states its own strategy (Assert); `-Dsail.testStrategy=Verify` applies
to the ordinary members, while the set-ups and the restore stay locked to
theirs and the summary says so. The `<viewRoles>` entry registers the roles of
the user `03-security-admin.xml` makes (`sail{run}`), so its views are built
as that user's.

**The backup/restore bracket.** 00-backup backs up the data and 99-restore
restores it, so the suite leaves the server as it found it (less the completed
jobs list) and can be run again.

**Which backup is restored.** The backups list shows the newest backup first,
and 99-restore's SmartClient leg restores row 0: the second backup 00-backup
made, SmartClient's. Other backups can be on the server: they are older, so they
are not restored. A backup made by something else while a suite runs, such as a
scheduled backup, would be newer and would be restored instead, so run the suite
with the job scheduler off, as the test servers are. Each leg deletes row 0, its
own backup (after SmartClient's delete, PrimeFaces' backup is the newest), and
checks the delete by the backup being deselected, as other backups may be
listed. The restore is held back unless 00-backup passed, so it never restores a
backup that is not this run's. (Until a fix in 2026-11, the list showed the
oldest backup first, and 00-precondition asserted that no backup existed.)

**The leftover-marker precondition.** 00-precondition asserts that no restore
marker is left over. A marker is left when a run was interrupted, or its
restore failed, so the data may hold what that run did. If it fails, check the
data (or restore that run's backup), delete the marker by hand, and run again.
The suite asserts rather than restoring or deleting, because a test should not
decide what someone's data should be.

**Waiting for jobs.** Backup, restore and test data generation run as jobs.
The suite waits for each job with `testGridRows ... timeoutMillis` on its row
in the completed jobs list (`qCompletedJobs`). To make the rows of this run
distinguishable, 00-backup clears the completed jobs list first, in each
renderer, so the server's earlier job history is lost, and the 05 members find
exactly one Backup row. No `<pause>` is used.

The admin suite must never lock `admin` out. It runs no `testDataEnter` on
Configuration, changes passwords only for the user it creates, and backs up with
data sensitivity "none". A backup with any other data sensitivity redacts every
password, by design, so after its restore `admin` could not sign in until its
password was reset.

With 99-restore deleting the suite's two backups, the suite can run again
against the same server, once the run before it has finished.

### Cockpit: messages

The Messages suite, `sail/cockpit/messages.suite.xml`, which
`MessagesSuiteSailIT` runs (tags `sail` `destructive`), tests the cockpit's
Messages tab as its users meet it, and the admin screens around it, in
PrimeFaces (`pf/`, the editorial template) and SmartClient (`sc/`). It needs
the `demo` customer's cockpit role (`admin.BasicUser`). Run it only against a
disposable server: it backs up, changes and restores the data.

```bash
mvn -o -B -pl skyve-war -am verify -Psail -Dsail.baseUrl=http://localhost:8180/skyve/ \
	-Dit.test=MessagesSuiteSailIT -Dfailsafe.failIfNoSpecifiedTests=false
```

| Member | Role | Covers |
|---|---|---|
| `00-precondition.xml` | set-up, PF | No "SAIL messages restore marker" data group is left over from an earlier run |
| `00-backup.xml` | set-up, PF | Clears the completed jobs list, backs up with no redaction, and waits for the backup job |
| `00-marker.xml` | set-up, PF | Leaves the restore marker data group, after the backup, for the restore to remove |
| `01-users.xml` | set-up, a scenario of two PF legs | admin makes two groups and, with the user wizard, Ada, Ben and Cleo; then Cleo, a security administrator, grants `admin.MessageAuditor` by making a group that holds it, and Dev in that group |
| `pf/01-conversations.xml`, `sc/01-…` | member | Ada makes a channel with Ben, mentions him (chosen from the mention list with Enter) and sends him direct messages, one holding a script tag, strong emphasis, a `javascript:` link and an image with an `onerror` handler, which show as text and emphasis only. Ben's badge and Messages tab count what is unread, both conversations are bold with their counts, the direct one shows the "New messages" line before the first new message, and he replies and edits his reply inside its window. It checks last that the New form closed after making the channel, and where the line was, so that the rest of the member runs either way |
| `pf/02-live-push.xml`, `sc/02-…` | member | Ben sends Ada a direct message. Ada, with two tabs open (`org.skyve.sail.call.SwitchTab`), reads it in the first, and the second tab's badge and list catch up; she posts in the first, and the conversation open in the second shows it; neither tab reloads |
| `pf/03-record-discussion.xml`, `sc/03-…` | member | A new tag offers no discussion until it is saved, then "Start a discussion"; Ada posts, opens the tag again and finds the discussion as "This record"; `?t=<thread>` and the tag's link with `t` open the panel on the discussion, and `t` leaves the address |
| `pf/04-channel-list.xml`, `sc/04-…` | member | Ada makes a channel and posts in it; Cleo, who is not a message auditor, finds it in Messages/Channels with its owner, members and count and no message, has no Message Audit in her menu, and the cockpit answers 404 for the channel and its messages |
| `pf/05-message-audit.xml`, `sc/05-…` | member | Ada sends Ben a message holding an image with an `onerror` handler; Dev finds it with Message Audit's search, with the tag inert, opens its conversation on the Thread tab, and finds both reads, by what he searched for and by the conversation's id, in the Message Audit Log |
| `99-restore.xml` | restore, PF | Restores the newest backup (declined, then confirmed), waits for the restore job, signs in again, checks that the marker and the suite's people have gone, and deletes the backup |

**Its people have fixed names.** A member's `{run}` cannot be found by the
next member, so the set-up makes the people every member signs in as, with
fixed user names and one password, `SailMessages1`, used only on the suite's
disposable server:

| User | Contact | Group | Roles |
|---|---|---|---|
| `sailada` | Ada Sail | SAIL Messages Users | `admin.BasicUser` |
| `sailben` | Ben Sail | SAIL Messages Users | `admin.BasicUser` |
| `sailcleo` | Cleo Sail | SAIL Messages Administrators | `admin.BasicUser`, `admin.SecurityAdministrator` |
| `saildev` | Dev Sail | SAIL Messages Auditors | `admin.BasicUser`, `admin.MessageAuditor` |

The suite's `<viewRoles>` register each one's roles. Users, conversations and
messages cannot be deleted through the UI, so the restore is what takes them
away and lets the suite run again on the same server. When a run stops before
its restore, the precondition fails the next run: restore that run's backup,
or start the server on a fresh database.

**The bracket.** As the admin suite's, but in PrimeFaces only, with one
backup: the marker is made after the backup, every member requires the
set-ups, and `99-restore.xml` requires `00-precondition.xml` and
`00-backup.xml`, so it runs last, after failures too, and never restores a
backup that is not this run's. Run it with the job scheduler off, as the
admin suite.

**Independent members.** Each member signs in as the people it needs, makes
its own conversations with names that hold its run token, and, where it
counts unread messages, first marks its people's conversations read through
`/cockpit`, as a user opening them would. Members can run in any order.

**Working the panel.** The panel is not a Skyve view, so the members work it
as the kitchen sink's cockpit scripts do: clicks are `execute` steps and
checks are `testScript` steps. Typing is real keys, so the mention list and
Enter to send behave as they do for a user: `sail.cockpit.TypeText` types
into the element a CSS selector finds (an element that has the focus keeps
its caret and selection), and `org.skyve.sail.call.PressKey` presses Enter. Each
`waitFor` names the asynchronous event it waits for: the cockpit module
loading, the server's answer to a fetch or a post, or, in the second tab, what
a push makes the panel fetch. There are no pauses. The PrimeFaces Message
Audit renders both its grids on each request, so its log can hold more rows
than reads made: the members check the log for the reads, never for a count.

**Running part of it.** `-Dsail.suite.only=pf/` or `sc/` chooses one
renderer's members; the set-ups and the restore always run. The `sc/` members
are the `pf/` ones, step for step, in the SmartClient desktop (a
`<switchMode/>` after each sign in, and the desktop's cockpit button).

## Load Testing

`org.skyve.sail.SailLoad` runs SAIL as many virtual users at once, for a load or
stress test. It is a utility, not a test base, so any test can use it; this is
for developers. A BA can run the same through `SailRunIT`
([For BAs and testers](#for-bas-and-testers), step 9), and CI as its own tier
([For CI](#for-ci)).

```java
@Tag("sail")
@Tag("performance")
class ContactsLoadSailIT extends AbstractH2Test {
	@Test
	void load() {
		SailLoad load = SailLoad.users(10)
				.rampUp(Duration.ofSeconds(30))
				.forDuration(Duration.ofMinutes(5))
				.maxFailureRate(1)
				.maxP95(Duration.ofSeconds(5));
		load.settings().variable("password", "admin"); // the test server's password; never in the scripts
		load.run("sail/contacts.suite.xml");
	}

	@AfterAll
	static void releaseServer() {
		SailServerLock.releaseAll();
	}
}
```

`sail/load/KitchenSinkLoadSailIT.java` is the shipped example.

**Virtual users.** Each user is a thread of its own, with its own browser and
its own `SailScenario` engine, which has the test's settings and the view roles
and browsers given to the load run (`viewRoles(user, roles...)`,
`browser(userAgentType, configuration)`). A user runs iterations one after
another:

- `run(entries...)`: an iteration runs each entry in order, a `<suite>`, a
  `<scenario>` or an `<automation>`, a file path if such a file exists, else a
  classpath resource. The entries are independent: each runs, and the
  iteration fails if any failed. Each scenario run has its own run token, so
  `{run}` data never collides between users or iterations.
- `run(VirtualUserTask)`: custom Java, for example
  `user -> user.scenario().runResources("sail/x.xml")`. The `VirtualUser` gives
  its `number()`, `name()` (such as `user 03`), `iteration()` and `scenario()`,
  its engine with its own browser. `measure(name, work)` times work as an
  interaction of the summary, as the executor times each SAIL interaction.
  `stopping()` is true once the run is stopping (its time limit passed, or it
  was interrupted): a task that loops checks it, so it starts no more work.
- Each iteration ends with the user's browser closed, so the next starts a new
  session, like a new visit.
- Each user's trace lines start with the user, such as `[user 03] `.

**The load shape.**

| Method | Setting | Meaning |
|---|---|---|
| `SailLoad.users(n)`, or `SailLoad.create()` to take it from the settings | `sail.load.users` | The number of virtual users |
| `rampUp(duration)` | `sail.load.rampUp` | User `n` of `N` starts `rampUp * (n - 1) / N` after the first; none means all at once |
| `forDuration(duration)` | `sail.load.duration` | New iterations start until the duration, counted from the run's start, ramp-up included, has passed |
| `iterations(n)` | `sail.load.iterations` | Each user runs `n` iterations. With a duration too, whichever ends first; with neither, one iteration each |
| `timeLimit(duration)` | `sail.load.timeLimit` | The longest the run may take, iterations in flight at its end included. Default: the duration and 5 minutes; none with only iterations, as each step's own timeout bounds them. At the limit no iteration starts, the users are interrupted and given the settings' timeout to end, and the run fails, saying so. |

The ramp-up must be shorter than the duration, which includes it, and than the
time limit when only a time limit is set; the time limit must be longer than
the duration. A wrong shape, or no number of users, fails before any browser
starts. The methods are a code level of the [settings](#settings), so
`-Dsail.load.users=2` or `SAIL_LOAD_USERS` beats them for a run.
`settings()` is the run's own code-level builder; `settings(code)` gives it a
test's builder instead (refused if the run's own builder already holds a
setting other than a load setting).

**Thresholds, a performance gate.** The test fails, with one failure for each
reason:

- if any iteration failed, unless the percentage that failed is within
  `maxFailureRate(percent)` (`sail.load.maxFailureRate`, default 0). The
  failures are reported once per kind, the failed interaction's name (or the
  root cause's class, for a failure outside any interaction): how many, the
  first user and iteration, and the message;
- if any interaction's 95th percentile duration is above `maxP95(duration)`
  (`sail.load.maxP95`, default none).

Percentiles are nearest-rank, over every sample of the interaction, failed
ones included.

**The summary and the report.** The trace ends with a summary, which starts
`SAIL load <name>: 10 virtual users, 85 iterations (85 passed, 0 failed, 0.0%) in 5m 04s: ...`
with the throughput, then lists each interaction (by name, across users) with
its count, failures and median, 95th percentile and longest durations; each
user's iterations passed and failed; and the first failure of each kind. The
same is written to `target/sail/load/<time>-<name>/` under the working
directory (`skyve-war/target/sail/load/` under Maven): `index.html`, and
`interactions.csv`, `iterations.csv` and `samples.csv` (every interaction of
every iteration). Evidence works as usual: the users share its directories,
so each media folder's name carries the user and iteration (`user03-it002-`),
and each failure file the run's token.

**Suites with a bracket are refused.** A suite with set-up or restore members,
such as the admin suite with its backup and restore, would run its bracket in
every user at once. `SailLoad` refuses it before anything runs, unless
`allowSuiteBracket()` says the bracket is safe to run concurrently.
`SailRunIT` always refuses one.

**Scripts must be safe to run concurrently** against one server. Each user
makes its own data with `{run}`, but anything shared makes the users fail each
other:

- A sign in with a wrong password counts against the account for every user:
  with several users signing in as admin, the failed attempts lock admin out
  for all of them. `pf-kitchensink-sail.xml` does this on purpose, so
  `KitchenSinkLoadSailIT` leaves it out with `suiteOnly(...)`.
- A script that changes the signed-in user's own details, such as admin's
  Update My Details, collides with the same script in another user.

**The test thread needs a persistence.** Each user's thread gets a Skyve
persistence with the test thread's user, as the test bases set it up, so the
test must extend `AbstractH2Test` (or one of the test bases, which do). With
none, the run fails at once, saying so. The server lock is taken once for the
JVM, and the users share it.

**Running a load test.** Tag it `sail` and `performance`. The `sail` profile
leaves `performance` out; run it with `-Dgroups=performance`, against a
disposable server that nothing else uses while it runs:

```bash
mvn -pl skyve-war -am verify -Psail -Dgroups=performance \
	-Dsail.baseUrl=http://localhost:8180/skyve/ -Dsail.load.users=2
```

## Examples

The shipped tests are a complete example of SAIL. Each mechanism and the files
that show it, relative to the repository root:

| Mechanism | Shown in |
|---|---|
| Every element and attribute of `sail.xsd`, or the reason one is unused | `skyve-war/src/test/java/sail/SailLanguageCoverageTest.java` (its allow-list, 33 entries, each with its reason) |
| [Descriptions](#descriptions) | Every shipped suite and SAIL file, and the scripts built in the ITs under `skyve-war/src/test/java/sail/`, for example `skyve-war/src/test/java/sail/kitchenSink/kitchensink.suite.xml` (a suite's, in paragraphs), `skyve-war/src/test/java/sail/kitchenSink/scenario/kitchensink-scenario.xml` (a scenario's and its automations') and `skyve-war/src/test/java/sail/kitchenSink/pf/PrimeFacesActionUploadSailIT.java` (a script built in Java) |
| A suite of independent scripts per renderer | `skyve-war/src/test/java/sail/kitchenSink/converters.suite.xml` |
| Calls that drive a component the steps don't reach, and a fixture that makes its rows | `skyve-war/src/test/java/sail/kitchenSink/vueListGrid.suite.xml` and its members, with `org.skyve.sail.call.VueListGrid*` and `modules/kitchensink/VueListGridFixture` |
| Op-codes: [Session](#session) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Login", "Switch mode" and "Logout"; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Login" (with `switchMode`) and "Logout" |
| Op-codes: [Navigation](#navigation) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Windows, back and refresh", "Menus", "Contexts, links, maps and scripts" (`navigateMap`); `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Windows, back, refresh and list grid tools", "A tree and a calendar", "Menus" |
| Op-codes: [Contexts](#contexts-1) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Contexts, links, maps and scripts"; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail-find.xml`: "Links: a link in page markup, and tokens in href and bizId" |
| Op-codes: [Data entry](#data-entry) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Kitchen Sink: every widget", "Kitchen Sink: generated test data" (`testDataEnter`), "Actions Fixture: actions, buttons and change events" (uploads); `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Widgets", "Test data entry", "Lookup descriptions"; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail-find.xml`: "Lookup description rows by their text" |
| Op-codes: [Actions](#actions) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Actions Fixture: actions, buttons and change events", "Kitchen Sink: every widget" (`cancel`, `remove`), "Escaping Fixture: zoom in" (`zoomIn`); `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Zoom in"; `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml` and `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Ordered grid: drag rows into a new order, and keep it once saved" |
| Op-codes: [Grids](#grids) | `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Data grids", "Ordered inline grid and ordered list membership: keep their order once saved", "List grids in a view" (`listGridSelect`), "Windows, back, refresh and list grid tools" (`listGridTool`); `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Ordered grid: drag rows into a new order, and keep it once saved"; `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-row-link.xml` (`dataGridLink`) |
| Op-codes: [Filtering lists](#filtering-lists) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "List Grid Fixture: filters on each column type", "List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table"; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail-find.xml`: "List filters and sorting"; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "List grids in a view" |
| Op-codes: [Assertions](#assertions) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Actions Fixture: actions, buttons and change events", "Menus"; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Lookup values to pick" |
| Op-codes: [Other steps](#other-steps) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Contexts, links, maps and scripts" (`execute`, `pause`), "Lookup values: generated numbers, filters and sorts" (captures); `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Actions Fixture: a refused upload, a link in a row, a cell and the title" |
| [Scripts and calls](#scripts-and-calls) (`execute@variable`, `executeAsync`, `waitFor`, `testScript`, `call`) | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`: "Contexts, links, maps and scripts"; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml`: "Actions"; the failures in the `*Failures` tests of `PrimeFacesKitchenSinkSailIT` and `SmartClientKitchenSinkSailIT` |
| PrimeFaces op-codes | `skyve-war/src/test/java/sail/kitchenSink/pf/pf-kitchensink-sail.xml`; `pf-kitchensink-row-link.xml` (`dataGridLink`) |
| SmartClient op-codes, with `navigateTree` and `navigateCalendar` | `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail.xml` |
| Filters, sorting, captures with a `pattern`, `dataEnter match`, lookups by text | `skyve-war/src/test/java/sail/kitchenSink/sc/sc-kitchensink-sail-find.xml` |
| Windows, `navigateBack`, `refresh`, `listGridTool` | the kitchen sink scripts' windows interaction; `skyve-war/src/test/java/sail/kitchenSink/sc/sc-recorder-round-trip-windows.xml`, `skyve-war/src/test/java/sail/kitchenSink/pf/pf-recorder-round-trip-windows.xml` |
| Recording and replay | `skyve-war/src/test/java/sail/kitchenSink/pf/PrimeFacesRecorderRoundTripSailIT.java`, `skyve-war/src/test/java/sail/kitchenSink/sc/SmartClientRecorderRoundTripSailIT.java` |
| Failure messages, checked in Java | `skyve-war/src/test/java/sail/kitchenSink/pf/PrimeFacesKitchenSinkSailIT.java`, `skyve-war/src/test/java/sail/kitchenSink/sc/SmartClientKitchenSinkSailIT.java` |
| Test strategies | `skyve-war/src/test/java/sail/kitchenSink/pf/PrimeFacesSailTestStrategyIT.java` |
| A scenario in one file, with a `testStrategy` default and `{var:password}` | `skyve-war/src/test/java/sail/kitchenSink/scenario/kitchensink-scenario.xml` |
| A scenario across files, sharing `{run}` and captured values | `skyve-war/src/test/java/sail/kitchenSink/scenario/KitchenSinkScenarioSailIT.java` with `scenario-1-pf-create.xml`, `scenario-2-sc-change.xml`, `scenario-3-pf-delete.xml` |
| A suite with a bracket: set-ups, a restore with `requires`, `viewRoles`, PF and SC members, a phone member | `skyve-war/src/test/java/sail/admin/admin.suite.xml`, run by `skyve-war/src/test/java/sail/admin/AdminSuiteSailIT.java` |
| A suite without one: a `testStrategy` default, `evidence`, `lockTestStrategy` | `skyve-war/src/test/java/sail/kitchenSink/kitchensink.suite.xml`, run by `skyve-war/src/test/java/sail/kitchenSink/KitchenSinkSuiteSailIT.java` |
| `requires`, skips, selection and locks | `skyve-war/src/test/java/org/skyve/sail/SailSuiteTest.java`; the model and its validation: `skyve-core/src/test/java/org/skyve/metadata/sail/language/SuiteTest.java` and `SuiteXmlTest.java` |
| Settings from `-D`, the environment, code, the properties file, a browser configuration and the scripts | `skyve-sail/src/test/java/org/skyve/sail/SailSettingsTest.java` |
| A variable supplied in code | `skyve-war/src/test/java/sail/kitchenSink/KitchenSinkSuiteSailIT.java` (`settings().variable(...)`) |
| Refusing a test strategy override | `skyve-war/src/test/java/sail/kitchenSink/pf/PrimeFacesSailTestStrategyIT.java` (`refuseTestStrategyOverride`) |
| A fixed browser configuration | `skyve-war/src/test/java/org/skyve/util/deployed/DeployedBrowser.java` (`fixed()`) |
| The generic runner | `skyve-war/src/test/java/sail/SailRunIT.java` |
| Tags | every `*SailIT` and `*IT` under `skyve-war/src/test/java/sail/`, for example `skyve-war/src/test/java/sail/admin/AdminSuiteSailIT.java`, and those under `skyve-sail/src/test/java/org/skyve/sail/`, for example `SelenideFocusProbeSailIT.java` and `PrimeFacesSelenideClickSailIT.java` |
| The Maven profile | the `sail` profile in `pom.xml` |
| Snapshots, the film strip, video, `keepMedia` and media units | `skyve-war/src/test/java/org/skyve/sail/SailMediaTest.java` |
| The video player's controls, the list of runs' filters and the previous and next run buttons, in a browser | `skyve-sail/src/test/java/org/skyve/sail/SailMediaPagesSailIT.java` |
| The runs' order for the previous and next run buttons (`runs-order.js`): its order, deleted runs, separate snapshot and video directories | `skyve-sail/src/test/java/org/skyve/sail/SailRunNavTest.java` |
| The media pages' CSS and JavaScript | `skyve-sail/src/main/resources/org/skyve/sail/media/` |
| A suite's browser lifecycle: handed on, stopped after a failure, closed at the end | `skyve-war/src/test/java/org/skyve/sail/SailScenarioTest.java` |
| A click on a covered element | `skyve-sail/src/test/java/org/skyve/sail/PrimeFacesSelenideClickSailIT.java` |
| A load run | `skyve-war/src/test/java/sail/load/KitchenSinkLoadSailIT.java`; the runner's shape, thresholds and stopping: `skyve-war/src/test/java/org/skyve/sail/SailLoadTest.java`; its statistics and report: `skyve-sail/src/test/java/org/skyve/sail/SailLoadReportTest.java` |
| Java from the Control Panel | `skyve-war/src/test/java/modules/admin/ControlPanel/actions/DownloadSAILH2Test.java` and `ExecuteSAILH2Test.java` (the generated source compiles against the harness), `DownloadSAILTest.java`, `ExecuteSAILTest.java`; the generator: `skyve-web/src/test/java/org/skyve/impl/sail/execution/pf/PrimeFacesInlineWebDriverExecutorTest.java`; the generated test's gestures: `skyve-sail/src/test/java/org/skyve/sail/PrimeFacesSeleniumTest.java` |
| What generation leaves out, and the rollback | `skyve-ext/src/test/java/org/skyve/impl/generate/sail/GenerateViewVisitorTest.java`; `skyve-war/src/test/java/modules/admin/ControlPanel/actions/GenerateMenuSAILH2Test.java` and `GenerateSAILRollbackH2Test.java` |

## Synchronisation Rules

Timing problems show up as flakes, especially in SmartClient and in headed runs.
The harness follows these rules, and changes to it must keep them.

1. **No sleeps or fixed delays.** Every wait waits for a named asynchronous
   event, such as:
   - a page or ajax response;
   - the PrimeFaces ajax queue emptying;
   - a Vue list grid being mounted in its container, and its fetch ending (its
     paginator spinner shows from the fetch's debounce until the rows arrive);
   - SmartClient having no pending RPC or deferred timer;
   - a widget being drawn;
   - a dialog opening or closing;
   - an animation ending;
   - an upload finishing;
   - a new window opening and loading its page, a back or reload replacing
     the page (the page is marked with a token first, so the new one can be
     told from it), and a closed window's opener settling again.

   In PF, after a confirmation is accepted, the executor waits for the request
   it sends to start, because the page can look idle in between.

   SmartClient pairs two clicks on the same widget within its double-click
   interval into a double click, which silently swallows the second click.
   A click therefore waits for that interval to pass, but only when it would
   pair with the previous click. The only `Thread.sleep` in the interpreted
   harness is behind the `<pause>` op-code. The older `PrimeFacesSelenium`
   class, which the interpreted harness does not use (the Control Panel's
   generated `Sail.java` and the deployed-environment tests' `DeployedBrowser`
   do), follows the same rule: its lookups wait for the element, bounded by
   `sail.timeoutSeconds`, and its only sleep is behind the generated
   `pause(...)`.
2. **One condition-wait mechanism.** All waits go through `Selenide.waitFor(...)`
   (a `WebDriverWait` polling every 100 ms), or Selenide's `should(...)`. Both
   are bounded by the browser's resolved `sail.timeoutSeconds`
   ([Settings](#settings)). The constant `Selenide.TIMEOUT` is deprecated: it is
   read once, when the class loads, from the settings outside code. The only other
   polling intervals are the ones an author asks for: `testGridRows@timeoutMillis`
   checks every second, and `waitFor` and `testScript` poll every 250 ms, through
   the same `Selenide.waitFor(timeout, polling, condition)`. The deliberate waits outside this mechanism are
   `SailServerLock`, which blocks while another JVM's SAIL test is using the
   same server, and a [load run's](#load-testing) own: each virtual user's
   start, delayed by its share of the ramp-up, and the test thread's wait for
   the users to end, bounded by the time limit, then by the settings' timeout
   for users that were interrupted. These are the load shape the test asked
   for, not waits on the browser.
3. **No script clicks for user gestures.** A click goes through WebDriver, after
   the target is scrolled to the centre of the window and nothing covers it. In
   PF, a covered target is also centred across, as a user would scroll a tab
   strip that puts a tab under the side menu (`PrimeFacesSelenideClickSailIT`). In
   a Vue list grid, the click also waits for the target to be in the same place
   twice in a row: the grid lays its toolbar out again over the next animation
   frames when it is shown, for example when its tab is selected. A
   click a user could not make fails the step, with a diagnosis: the element,
   its position, the window, and what covers it. A script click would hide
   exactly the faults SAIL exists to find. Two pointer gestures are named
   per-widget cases, and both are real pointer actions, not scripts:
   - **PF side bar toggle.** The editorial side bar toggle hangs outside its
     off-canvas side bar, so WebDriver reports it as not interactable,
     although it is drawn on top. It is pressed with a pointer click at its
     drawn centre, after `elementFromPoint` confirms that the toggle is the
     topmost element there (`PrimeFacesSelenide.clickToggle`).
   - **SC hover.** When SmartClient's hover covers the target, the pointer
     is first moved onto the target, which hides the hover, as a user's pointer
     would. The click is then made.

PF drives every widget with real gestures. The slider is dragged, then
adjusted with the arrow keys. A colour picker is typed into and left with Tab
(a click would open its popup). Pick list items are clicked, then Add or Remove.
Both executors use a few script calls that are not gestures:

| Renderer | Script call | Why |
|---|---|---|
| both | Scrolling: DOM `scrollIntoView` (PF also `window.scrollBy`); SC `Canvas.scrollIntoView()`, `ListGrid.scrollToRow()` and the menu tree's `scrollToRow()` | Bring the target to the centre before a real click |
| both | Reloading a grid for `testGridRows timeoutMillis`: PF the data table's `filter()`, or for a Vue list grid setting its `skyveConfig.renderedAt`, as an ajax update does; SC `BizListGrid.refresh()` or `invalidateCache()` | Refetch the rows from the server, as the author asked |
| SC | `Slider.setValue()` after the thumb is scrolled into view and checked | The widget's own API, which fires the same change events as a drag |
| SC | Selecting existing text before typing: `select()`, a DOM range in rich text, `execCommand('selectAll')` in the HTML editor | So that typing replaces the text |
| SC | `blur()` when SmartClient keeps the focus after Tab | The field must be left before the next click |
| SC | `FormItem.updateValue()` / `RichTextItem.storeValue()` | Confirm that the typed value reached the form and its ValuesManager. This is a no-op when it already has. |

Scripts follow the same rules. Use `testGridRows timeoutMillis` or
`testMessage` to wait for a server job, not `<pause>`.

A headed run must not share the screen with another headed browser: losing the
OS focus mid-step closes SmartClient's pick lists and makes it select a field's
text when the focus returns. The harness does not try to hide this; a failure
caused by it says so (see [Lost OS focus](#test-strategies-and-failure-reports)).

## Recording

The SAIL recorder writes a script of what a user does in SmartClient or PrimeFaces. The script is a first draft: an
editor (a person or an AI) adds assertions, puts `{run}` into values that must be unique, and removes steps that do not
matter.

### The gate

A session records only when all three of these hold. When any fails, the server sends no recorder code: the pages are
byte for byte what they are without the recorder.

1. **Configuration.** `sail.recording` in `skyve.json` is `true`. It defaults to `false`, and an absent `sail` section
   means `false`. Recording is allowed in production (a null `environment.identifier`), but Skyve then logs a warning at
   startup, and Start warns the user that the script will hold the data they see and type.
2. **Role.** The user has `admin.SAILRecorder`. The role is separate from DevOps: it gives the Control Panel menu item
   and only its recording actions. A user without DevOps sees only the Control Panel's Recording controls.
3. **Started.** Recording was started for the session in the Control Panel, and has not been stopped.

`sail.maximumSteps` (default 5000) caps the steps one recording keeps. When a recording is full, the recorder stops and
tells the user to stop and download it; nothing is lost silently.

### Start, stop and download

1. Open **DevOps / Control Panel**, select the **SAIL** tab, and press **Start** in the Recording box. In SmartClient
   the recorder loads into the page at once, without a reload; in PrimeFaces the page loads again, with the recorder
   (the reload is not recorded).
2. Use the application. Every page of the session loads the recorder until recording stops, and shows its panel.
3. Press **Stop** in the panel, or in the Control Panel. The recorder sends its last steps first, then the server
   checks and builds the script. Going back to the Control Panel to stop is left out of the script.
4. Press **Download** (the panel offers it as soon as recording stops) for the script,
   `sail-recording-<yyyyMMdd-HHmm>.xml`. It can be downloaded again until the next recording starts or the session ends.

The recording lives only in the server session. It is never written to the database, and signing out or the session
expiring discards it, so download it first. The panel asks before the header menu's Logout signs out while recording,
and offers to stop and download first.

### The panel

While recording, each page shows the recorder's panel. It is drawn in a Shadow DOM root, so the application's styles
and the panel's cannot affect each other, and nothing done in the panel is recorded or reaches the application.

- **Collapsed**, it is a small bar in the bottom right corner (in PrimeFaces, 76 pixels from the right edge, clear
  of a scrolled list's floating New button), which can be dragged elsewhere: a red dot, the number of recorded gestures, **Check**, **Note**, **Stop**,
  and a control that expands it.
- **Expanded**, it slides out on the right and shows the script as it is written, newest at the bottom, with the context
  comments greyed. Scrolling to the top loads earlier entries. The script is read-only: each gesture has a delete
  button, **Undo** removes the last gesture (with the context recorded after it), and **Copy** and **Download** take the
  script as it stands. Edit it later, in the IDE or with AI.
- **Check** turns Check mode on: the field, message or grid under the pointer is outlined, and a click adds a check
  instead of reaching the application. **Esc** turns it off. An alt-click adds a check without turning Check mode on. A
  short notice confirms each step added. Checks go into the script where they are added:
  - a field adds `testValue` with the value it shows, written as `dataEnter` would enter it (a combo's code; in
    SmartClient, a list membership's members, `|`-separated, in order); a field showing a validation error adds
    `testMessage contains` with the error instead;
  - a growl or a dialog's message (an `isc.say`, `isc.warn` or the Problems dialog) adds `testMessage contains` with
    its text;
  - a grid row adds `testGridRows rowContaining` with the row's bizKey or most distinctive cell, and `minRows="1"`;
    elsewhere on a grid, `testGridRows` with `minRows` and `maxRows` set to the rows it shows.
- **Note** opens a small input in the panel: the text becomes a `<comment>` step.
- The panel's state (expanded or not, where the bar is, the scroll) is kept in the browser tab's `sessionStorage`.
  PrimeFaces loads a page per view: each page comes back with the panel as it was, without its slide-in, from that
  state and from the recording's state, which the page carries (see [How it works](#how-it-works)).

### What is recorded

A SmartClient recording has `uxui="desktop"` and `userAgentType="desktop"`; a PrimeFaces recording has the UX/UI and user
agent type the user got (for example `uxui="tablet" userAgentType="tablet"`), so that it replays through the PrimeFaces
executor. The script has one step per line, and each element's attributes in a fixed order. Its `<before>` signs in as
the user who recorded, then switches mode (to SmartClient for desktop; in PrimeFaces, when PrimeFaces already shows, it
does nothing):

```xml
<before>
	<login user="admin" password="{var:password}"/>
	<switchMode/>
</before>
```

The password is never recorded. The login takes it from the variable `password`, so a run supplies it to run the script
as downloaded: `-Dsail.var.password=...` or `SAIL_VAR_PASSWORD` (as a run through `SailRunIT` does), or
`settings().variable("password", "...")` in a test (see [The run token and variables](#the-run-token-and-variables)).
The login names the customer only when the sign in page asks for one (no `environment.customer`).

| Gesture | Step |
|---|---|
| A menu item | `navigateMenu`, the item's shown labels with its groups, for example `DevOps/Control Panel` |
| A page loaded with `a=e` or `a=l` in its URL (a link, a typed URL) | `navigateEdit` (with `bizId` from `i`) or `navigateList` |
| The browser's Reload, or Back | `refresh` or `navigateBack`, read from how the page that loads was loaded (Navigation Timing's `reload` or `back_forward`; the Navigation API's activation says back from forward), followed by `pushEditContext` or `pushListContext` for the view the page's URL names, since the executors keep the context as it was (refresh) or drop its document (back). In SmartClient, menus, zooms and New do not change the URL, so Back returns to the last full page load (a navigate step, a link or a sign in) and Reload shows the URL's view, and that is what is pushed. Forward, or a move through the history whose direction the browser does not tell, is an unmapped comment before the page's `navigateEdit` or `navigateList`. |
| A link that opens a new window (a `target` other than `_self`, `_top` or `_parent`, or a `window.open` from the link) | `navigateLink window="new"` with `text`, the link's visible text, when it finds the link (the first displayed link whose text contains it; with `exact="true"` the first whose text equals it), otherwise `href`, the URL relative to the application. Recording goes on in the new window if it shows a Skyve page (the recording is the session's): its first page is not loaded again, but becomes `pushEditContext` or `pushListContext`. A new window that no recorded link opened (a typed URL, the browser's "Open in new tab", a window a button opened) is `navigateLink href window="new"` with its first page's URL, opened from the window in front. |
| Closing a new window, or coming back to the window that opened it | `closeWindow`, once for each window closed, before the first step made in (or the "in front again" signal of) a window under it. Each step carries its browser window's id, so a step from the opener is a reliable sign that the user left the windows above it; a window that opened one also says when its tab shows or it gets the focus again, which covers coming back from a page that records nothing (a PDF) and then stopping. A step made in a window the script has closed, or in one the recording did not see open, is an unmapped comment: SAIL cannot switch windows. |
| Typing into or changing a field | `dataEnter` with the final value, written before the next step or server response. Combos and radios record the option's code with `match="code"`; check boxes `true` or `false`; dates, times and numbers the text as shown (SmartClient: `12.50%`, `1,234.56`, not the field's value 0.125 or 1234.56); rich text its plain text. New lines are written as `&#10;`. |
| Selecting a tab | `tabSelect`, with `::` for nested tabs. Selecting the tab already shown records nothing. |
| A view's buttons | `ok`, `save`, `cancel`, `delete`, `zoomOut`, `remove`, or `action name="..."` for the view's own actions. A declined confirmation adds `confirm="false"`. |
| A list grid's New, or zooming into a row | `listGridNew`, `listGridZoom`. A row is named with `rowContaining`: its bizKey when a cell shows it, otherwise the cell the fewest loaded rows show, the leftmost on a tie; `row` only when no text finds the row first. The list view's own grid is named by the context; a grid in a view by `module` and `query` (or `document` and `model`). In PrimeFaces, both a Vue list grid (its New, its View Detail or a zoomable row) and a PrimeFaces data table. |
| Selecting a list grid row | `listGridSelect`, for a list grid whose selection does something (a `selectedIdBinding` or a selected action); a click on another list grid's row is not a gesture. In SmartClient the selection is written only if the next step does not act on the same grid. |
| Filtering, clearing the filter of, or sorting a list grid | `listGridFilter` for each column whose filter changed (no `value` for a column the user cleared), `listGridClearFilter` when the user cleared them all, `listGridSort` with `descending="true"` for a descending sort. `operator` is written unless it is `contains`; an enum's value is its label; a date, time or number as the column shows it (its converter's format: `06/05/2026 02:47 PM`, `12.50%`, `1,234.56`); in PrimeFaces, a number column's filter as typed. SmartClient: the filter row and the advanced filter; PrimeFaces: a Vue list grid's column filters and headers, and a PrimeFaces data table's column filters (typed text, a constant domain's combo by its label, a boolean's check box) and headers, whose operator is the one its filter makes (`contains` for text, `equals` otherwise). A data table sends a request for each change (a typed filter at each pause, a check box filter for each state it passes through, a header for each click), so its filters and its sort are written as they end up, once the user goes on to something else. A filter SAIL cannot write as column filters ANDed together (an OR, two clauses on a column, an operator SAIL has not) and a sort by more than one column are unmapped comments. |
| A data grid's New, zoom, remove, select or row edit | `dataGridNew`, `dataGridZoom`, `dataGridRemove`, `dataGridSelect` and (SmartClient's inline grids) `dataGridEdit`, named by `binding` and the row as for list grids. A selection followed by a step on the same grid's row is written as that step only. |
| Typing into an inline data grid's cells (SmartClient) | `dataEnter` into the grid's columns, after the `dataGridNew` or `dataGridEdit` that started the row's edit. An inline lookup's pick is `lookupDescriptionPick`. |
| Dragging an ordered data grid's row | `dataGridMove` with the row and its new position, `to`. |
| The list grid toolbar's Refresh or Deselect (SmartClient) | `listGridTool` with `tool="refresh"` or `tool="clearSelection"`, naming the grid as the other list grid steps do. The same items in the grid's context menu are unmapped comments. |
| Changing a list membership's members (SmartClient) | `dataEnter` with the members' descriptions, `\|`-separated, in the order shown, written as the final value like a field's, whether the user used the assign and unassign buttons or dragged members between the lists. In an ordered membership, dragging a member to another position is `listMembershipMove` with the member (`rowContaining` its description, or `row` when an earlier member's description contains it) and its new position, `to`; a member dropped in from the candidates anywhere but last is also moved there after the `dataEnter`, which adds new members last. Removing every member is an unmapped comment (SAIL cannot enter an empty value). |
| A link in a data grid's row | `dataGridLink` with the row and the link's text; a declined confirmation adds `confirm="false"`. |
| Picking from a lookup | `lookupDescriptionPick rowContaining` the description picked; when the user typed into the lookup first, `lookupDescriptionAutoComplete` with `search` (what was typed) and `pick` (the description picked). Never a row number, and never `dataEnter`. SmartClient's New and Edit on a lookup are `lookupDescriptionNew` and `lookupDescriptionEdit`. |
| Uploading a file | `upload` with the content widget's `binding` or the upload `action`, and `file="sail/files/<the file's name>"`, with a comment saying the editor supplies the file there (the test classpath). An upload the page refused is written with `testSuccess="false"`, and the refusal as context. |
| Answering a server-side question No or Cancel | `confirm="false"` on the step that raised it. |
| A tree, map or calendar menu item, or such a page loaded by URL | `navigateTree`, `navigateMap` (with `geometryBinding`) or `navigateCalendar`; PrimeFaces has a map page only. What is done inside the tree, map or calendar is unmapped. |

In PrimeFaces, data entry is read from the fields the page's map names: what a field shows when the next step is taken,
or when the next ajax request is sent, is compared with what it showed when the page loaded or the last response
arrived, and each change becomes a `dataEnter` with the final value, in page order. A check box that can be empty keeps
its empty, true or false state. A widget the PrimeFaces executor cannot enter data into (a geometry, a comparison) is an
unmapped comment for its change.

**Values the application made.** When a value the user types later (or filters by, or searches a lookup for), or the
text a later step finds a row by, equals a value the application showed earlier and the user did not type or choose,
the script captures it where it was shown and uses `{var:name}` later: `captureValue` after the response that showed
it in a field, `captureCell` before the zoom or select of the row that showed it in a cell, or `captureTitle` before
the step on the view whose title it was. For example, a lookup value's generated number, shown after the save, then
typed into the list's filter:

```xml
<save/>
<captureValue binding="number" variable="number"/>
<ok/>
<listGridFilter column="number" value="{var:number}" operator="equals"/>
```

A value counts when it is not blank, not `true` or `false`, and has a digit or at least 4 characters; the latest value
shown wins. The variable is named after the binding or column (its last part), or `title`, numbered if the name is
taken. No `pattern` is written: the whole text is captured. The script is built this way on Stop
(`SailRecordingCaptures`).

The script also carries context for whoever edits it, as XML comments:

- a header: who recorded it and when, the password note, the user's effective roles (groups expanded) written as
  `viewRoles("user", "module.Role", ...)` ready to paste into the test, and the UX/UI the user got;
- a heading whenever the screen changes: module and document (with its name), the edit or create view, and the
  renderer, or the list's data source;
- before each `dataEnter`: the field's label and the value it showed before the change;
- before each `listGridZoom`: the row's bizKey and the values its cells showed;
- after each step: the growls, messages, problems and field errors the response showed (`shown: ...`), and the bound
  values the response changed on screen, without the user's own entries (`changed on screen: ...`).

An action whose response showed errors (a problem, field errors, an error message or growl, or validation in the
browser that stopped the request) is written with `testSuccess="false"`, so that its replay does not expect success.

When recording stops, the server checks each step against the metadata, building the views as the recording user
with the same locators the SmartClient executor uses: a data entry's binding, an action and a tab must be on the
screen's edit or create view, and a row named by text must have shown that text. A step that fails becomes an
`<!-- unconfirmed: ... - why -->` comment instead; it is never dropped.

Anything else is written as an `<!-- unmapped: ... -->` comment where it happened, so the editor sees the gap: a click on
a control that records no step (a list grid tool other than Refresh and Deselect, a link outside a grid that stays in the
window, a header menu item), clearing a field (SAIL
cannot enter an empty value), and typing into a password field (passwords are never recorded). A gesture is never
dropped silently.

### How it works

- SmartClient: `desktop/home.xhtml` adds `skyve/sail/recorder-sc-min.js` after `skyve-min.js` only through
  `#{desktop.sailRecording}`, which checks the gate. The Control Panel's SAIL tab loads the same bundle when Start's
  response says the session records. The bundle is built by `skyve-web/build.xml` (`compress`) from
  `skyve-web/src/js/sail/recorder-sc.js`, and is never merged into `skyve-min.js`.
- Skyve's client code has no recorder checks. The recorder wraps a few of Skyve's SmartClient methods when it loads
  (each is marked in `skyve-web/src/js/desktop` with a comment) and listens to SmartClient's `ValuesManager.itemChanged()`
  and to the DOM in the capture phase. It detaches when recording stops. A date, time or number filter value is
  written with the column type's `shortDisplayFormatter`, as the grid's cells show it.
- It sends its steps as JSON batches, one request at a time through SmartClient's RPC manager, to the `sailrecording`
  endpoint (`org.skyve.impl.sail.recording.SailRecordingServlet`). Each page gets the recording's CSRF token from the
  endpoint (one token per recording, so a page left from an earlier recording cannot add to a new one), and the endpoint checks
  the gate on every request. Steps the page has not seen acknowledged are sent again from a beacon as it
  unloads, and the server adds each step once. `GET sailrecording?from=i&count=n` returns a range of the steps.
- On Stop, `org.skyve.impl.sail.recording.SailRecordingBuilder` builds the `Automation`, with
  `SailRecordingChecks` checking the steps, and writes its XML.
- The bundle is the shared core (`recorder-core.js`: the panel, Check mode, the step model, the requests and uploads)
  followed by the SmartClient adapter (`recorder-sc.js`); the PrimeFaces bundle reuses the core. The core's
  `SKYVE.SailRecorder.mount(container)` puts the panel into a container instead of the page's corner.
- The panel reads the script back in ranges (`GET sailrecording?from=&count=`), and deletes, undoes and stops with the
  same batches the steps go in (`delete`, `undo`, `stop`). `GET sailrecording?format=xml` gives the script as it stands,
  and with `download` as a file.
- `GET sailrecording?roles` returns the signed-in user's effective roles whenever `sail.recording` is on, for any
  signed-in user (no recording or SAILRecorder role needed): the harness uses it (see [The test user](#the-test-user)).
- PrimeFaces: `skyve/sail/recorder-pf-min.js` is the same core followed by the PrimeFaces adapter (`recorder-pf.js`).
  Everything a page adds goes through the same gate, which every page bean inherits from `LocalisableView`, inside a
  `c:if` with no text of its own, so a page whose session is not recording is byte for byte what it was:
  - each theme's `head-resources.xhtml` adds the bundle after `skyve/prime/skyve-min.js` (`#{bean.sailRecording}`);
  - `external/edit.xhtml` and `external/list.xhtml` render, inside the form, a hidden `#sailRecorderMap` span with the
    page's client-id map, so that an ajax update of the form brings the map of what the view now shows; and, after the
    form, a hidden `#sailRecorderState` span with the recording's state: its CSRF token, its counts and its last 50
    entries (`FacesView.getSailRecordingState()`), so that the recorder and its panel start with no request.
  - `org.skyve.impl.sail.recording.PrimeFacesRecordingMap` builds the map: each element's client id (a data table's
    row index left out) and what a step calls it (a binding and widget kind, an action, a tab path, a grid and its
    controls), and each grid's columns (a Vue list grid's projected columns, its date and time columns with their
    converter's format pattern, `format`, in which the recorder writes their filters). It uses the executors' own mock
    render, as the signed-in user, under a mock Faces context. `FacesView.getSailRecordingEditMap()` and
    `getSailRecordingListMap()` build it only while the session records.
  - The adapter listens to the DOM in the capture phase and to PrimeFaces' `pfAjaxSend` and `pfAjaxComplete` events:
    data entry is flushed before each request, and each response's messages, growls, field errors and changed values
    become context. A gesture that loads the next page (a menu item, a list's New or zoom, OK) marks it in
    `sessionStorage`, so the load is not recorded again as a navigation. A button that asks for confirmation holds
    its step until the confirm dialog is answered.
  - Its requests to `sailrecording` go through jQuery, so that a page's own ajax wait (and the PrimeFaces Selenide
    harness's) covers them.
  - Lookups are recorded from their drop-down's items, data table drags and selections from the PrimeFaces ajax request
    they send (`rowReorder`, `rowSelect`), a Vue list grid's filters and sort from the grid's own state each time it
    fetches its rows (`smartlist`), and a data table list grid's filters and sort from its filter and sort requests: its
    column filters as the page shows them, and the sorted column's header id, which the map's columns name (with the
    comparison each column's filter makes).
- Windows, in both renderers: the core gives each browser window an id in its sessionStorage (a new tab starts
  without one), which every step carries; it records a link into a new window on its click (or its `window.open`),
  marks a page load with how it was loaded and whether it is a window's first page, and a window that opened one says
  when it is in front again (`visibilitychange` or `focus`). On Stop, `SailRecordingWindows` turns these into the
  window, back and refresh steps and the context pushes; the panel shows each entry as it will be written.
  - The PrimeFaces Control Panel (`views/external/edit.xml`) has the Recording controls, as the desktop one does.
- Uploads, in both renderers: the upload page (`upload.xhtml`) opens in an iframe, and the core listens to its file
  upload, naming the binding or action from the page's URL. The PrimeFaces recorder does not start in a frame.
- `SmartClientRecorderRoundTripSailIT` and `PrimeFacesRecorderRoundTripSailIT` each record kitchen sink and admin
  contacts workflows, a second kitchen sink workflow of grids, lookups, uploads, list filters, sorting and selection,
  a captured number and server-side questions (`moreGestures`), and checks, notes, a delete and an undo through the
  panel, and replay each recording unedited through their renderer's executor (PrimeFaces as `tablet`). They also
  check that pages are unchanged unless the session records; the PrimeFaces one also checks the sign out warning.

### Limits

- Not recorded, as unmapped comments: what is done inside a tree, map or calendar; PrimeFaces list memberships;
  PrimeFaces inline data grid cells (their inputs are not in the page's map); list grid tools other than SmartClient's
  toolbar Refresh and Deselect (export, chart, tags, snapshots, and the grid's context menu); the browser's Forward
  button; gestures in a window the script has closed or did not see open (SAIL cannot switch windows). A SmartClient
  lookup's pick from the Pick button's pop-up list is recorded as a drop-down pick.
- Steps are written in the order the server receives them, except that a link into a new window is written before its
  window's steps even when its entry reaches the server after the window's first page (each window sends on its own,
  and the link's entry can wait behind an earlier request). A window that records is matched to the link that opened
  it by its URL, or, when it landed elsewhere (a redirect, a link that opens another URL), by its referrer, the page
  the link was on; a link with `rel="noreferrer"` whose window lands elsewhere is not matched, and its window is
  written as opened by its URL. A link's window whose first page with the recorder is not its first page (a PDF or another
  site that led to a Skyve page) is written with its page's `navigateEdit` or `navigateList` instead of a context push.
  Windows are told apart by an id in their sessionStorage; a window opened with `window.open` gets a copy of it, which
  is marked as a copy while the recorder's `window.open` runs.
- Back and Reload are read from the page that loads. Skyve's pages are never kept in the browser's back/forward cache
  (their responses are `Cache-Control: no-store`, and SmartClient has an unload listener), so a Back always loads the
  page; the recorder still handles a page shown from that cache (`pageshow` with `persisted`) as a page load.
- A filter on a date, time or number column is written as the column shows it (its converter's format). A value the
  user types that equals one the application showed but the user did not type is recorded as a capture.
- The kitchen sink has a tree and a calendar menu item (SmartClient only) and a map menu item: the SmartClient round
  trip navigates all three, and the PrimeFaces one the map.
- A PrimeFaces list grid shows its first page of rows, and a replay finds a row only among them: a recording that zooms
  into a row replays only while that row is on the first page.
- A recording starts in the Control Panel. If its first gesture is not a navigation, the script says so in a comment.
- Recorded values are user data. A recording against real data holds real names and values; edit them out before a
  script is committed.
- Replaying a recording finds rows by the text they showed when recorded, so it expects the same data. Records the
  recording created are created again with the same values: put `{run}` into values that must be unique.

### From a recording to a test

A recording replays as downloaded, but it is a first draft. It runs with no
Java through `SailRunIT`, alone or as a member of a suite file
([For BAs and testers](#for-bas-and-testers)). To commit it as a test:

1. Save it. A BA or tester keeps it in a folder of their own and adds it to a
   suite file ([For BAs and testers](#for-bas-and-testers)); a developer
   saves it with the other scripts ([Where scripts go](#where-scripts-go)),
   and adds it to a suite file or writes its test with the base for its
   `uxui`: SmartClient for `desktop`, otherwise PrimeFaces with that device.
2. Register the header's view roles: paste its `viewRoles(...)` line into the
   test, or write it as a `<viewRoles>` element of the suite. Supply the
   password from the run (`sail.var.password`), or with
   `settings().variable("password", ...)` in the test; never in the script.
3. Put `{run}` into values that must be unique, so the test can run again.
4. Resolve each `unmapped` and `unconfirmed` comment: write the step by hand or
   remove it.
5. Add the checks that were not added with Check while recording.
6. Put each uploaded file under `sail/files/` on the test classpath.
7. Remove real data: names, addresses, amounts.

## Known Limitations

- **No tree or calendar in PF.** The PF UX/UIs have no tree or calendar page,
  so `navigateTree`, `navigateCalendar` and `navigateMenu` to such items fail
  in PF. SC only opens these views; there are no steps that act inside them.
- **Missing gestures.** PF has no gesture for `lookupDescriptionNew`,
  `lookupDescriptionEdit` or `dataGridEdit`. PF select steps work only on
  grids with a `selectedIdBinding`, so the same script can behave differently
  by renderer.
- **`checkMembership`** is rendered by neither PF nor SmartClient, so it
  cannot be tested.
- **No step for**: content signatures, downloads (content, reports, exports),
  opening a collapsed box, or waiting for a job. A report or PDF that opens in a
  new window can be followed with `navigateLink window="new"` and closed, but
  its content is not checked.
- **List grid tools in PF.** `listGridTool` fails in PF, whose list grids have
  no Refresh or Deselect tool. Use `<refresh/>` to reload the page. Only
  `refresh` and `clearSelection` exist; there is no step for export, chart,
  tags or snapshots.
  - The Monitoring Dashboard's Refresh buttons sit in boxes that start
    collapsed, so they are not tested.
  - Jobs are waited for through the completed jobs list, which is why the admin
    suite clears it.
- **Server configuration.** InviteUsers, CreateUsers, SendMail, JobSchedule
  editing and RunJobNow are not covered. They need mail or the job scheduler,
  which the test server runs without.
- **View roles.** Views are built as an every-role user, unless the IT
  registers the signed-in user's roles with `viewRoles`. A script that signs in
  as an unregistered, less privileged user must avoid views that differ for
  them. See [The test user](#the-test-user).
  - `viewRoles` takes module roles and customer roles, not groups. Groups are
    data, which the test JVM cannot read, so list the roles a user gets
    through their groups, or turn `sail.recording` on in the server, and the
    harness asks the server for them (see [The test user](#the-test-user)).
  - An app whose UX/UI selector routes by role can send the every-role user
    somewhere the script does not expect. Biz Hub Apps, for example, routes
    any user with a client role to its support centre UX/UI. Sign in as a
    user with the roles the scenario needs, and register them.
- **Two Save buttons.** `<save/>` presses the first Save button of the view.
  A view with `<defaults/>` and its own Save action shows two, so
  `<save confirm="..."/>` presses the default one, which asks nothing. The
  kitchen sink's only confirming Save is such a one, so `save@confirm` is on
  `SailLanguageCoverageTest`'s allow-list.
- **Generated SAIL decides conditions without running the script.** The
  Control Panel's generator leaves out what the SAIL user cannot have, and
  comments out each step that a non-constant condition may hide
  ([What generation leaves out](#what-generation-leaves-out)). It judges
  conditions on two unsaved test instances, so a condition on saved state is
  decided as for an unsaved document, although action steps run after the
  script's Save. Its test data is random, and session conditions read the
  generating session, so the output can differ from one generation to the
  next.
- **Links in rows.** `dataGridLink` clicks links in data grid rows only, not in
  list grid rows.
- **Unused attributes.** `dataEnter@navigateToWidget`,
  `navigateMap@refreshTimeInSeconds`, `navigateMap@showRefreshControls`,
  `navigateCalendar@startBinding` and `navigateCalendar@endBinding` are accepted
  and ignored.
- **Paged lists.** `rowContaining` and `testGridRows` see only the rows the
  browser has, which is the first page of a paged list. Use `listGridFilter`
  and `listGridSort` to bring the row onto it.
- **Restored Vue list grid selections.** A Vue list grid restores its
  selection without running its selected action, by design, so the PF
  executor clicks a row that already shows as selected twice (see
  `listGridSelect`).
- **Equals on a rounded value.** `equals` compares the stored value exactly. A
  value a cell shows rounded (`2.35` for a stored 2.345, `1,235` for 1,234.5) or
  as a magnitude (`Decimal2DollarsAndCentsAbsolute`) is not found by what the
  cell shows, in any renderer; filter by the stored value, or with
  `lessThan`/`greaterThan`.
- **Numbers and the browser's locale.** The Vue list grid formats numbers in the
  browser's locale; the server's converters and SmartClient write English
  numbers (`1,234.50`) whatever the JVM's or browser's locale. The suites run
  the browser in English.
- **Filters through an association.** A list built on a document query left
  outer joins the path of every filter condition through an association, so a
  negation, a "no value" check and Match Any keep the rows with no association.
  A custom `from` that joins the association itself keeps its own join, `with`
  condition included, so an inner join there still leaves those rows out; so
  do SQL based lists.
- **Inline cells in PF** are addressed by `dataEnter`, `testValue` and the
  lookup steps; `testWidget` and `captureValue` keep the row but address the
  view's widget.
- **A variant domain's description filter takes at most 100 matching codes.**
  With more matching descriptions, a filter misses the rest, and a negated one
  (Match None, `notEquals`, Not Contains) lets the rest through.
- **Script and call steps.** Scripts and calls are an escape hatch.
  - No JavaScript stack: WebDriver does not return it, so a rejected
    `executeAsync` or a failing `execute` reports the error's message only.
  - No generated code for `call`. The Control Panel's generator emits a comment
    for it, and for `executeAsync`, `waitFor` and `testScript`.
  - No recorder support: there is nothing to record. The recorder never writes
    these steps.
  - Scripts and calls bypass what SAIL tests. They do not follow the gestures,
    the settling or the contexts of the other steps
    ([Scripts and calls](#scripts-and-calls)).
- **Numbers beyond a browser's precision.** The server sends numbers to
  SmartClient and the Vue list grid as JSON numbers, so a value beyond 15
  significant digits (a Decimal10 with a large whole part, a Decimal5 above
  10^10 with all its places) or a long beyond 2^53 (9,007,199,254,740,993 shows
  as ...992) is shown as the nearest double there, and a value typed or filtered
  in SmartClient is read as one. PrimeFaces forms and data tables, formatted on
  the server, are exact.
- **A number typed with more places than shown is stored as shown.** A number
  field reads back what it shows when the form is saved again (OK after Save),
  in both renderers: 2.345 typed into a two decimal places field is stored 2.35,
  and -0.001 is stored 0. A value the server sets keeps its places in
  SmartClient while the user does not edit it; PrimeFaces sends every field's
  shown text on every save. This is by design: what is stored is what the user
  saw.

## Runtime Bugs Found

The suites found Skyve runtime bugs that are outside SAIL's scope. All but one
are now fixed, or were found to be by design. Their reproductions, causes and
fixes were in `docs/sail-runtime-issues.md`, removed on 2026-11-16; see its git
history.

**SC-8 (open): the User wizard's password field loses fast typing.** In
SmartClient, a burst of keys typed into the User wizard's new password, whose
change handler rerenders, keeps only the first key. The first key's change
handler sends the rerender, and SmartClient's prompt for the request puts up a
click mask that takes the focus, so the keys after it are dropped. Typing at
human speed works. It was fixed in `c42551e257` (with follow-ups in
`4e518f6c2e` and `8bac256689`): a typed item whose change handler called the
server changed on commit and deferred its server events as a blur handler's
do. Mike reverted that fix for this release: the deferred change handler raced
the field's blur rerender, so a field with a rerender in both its change and
blur handlers sent its two rerenders at once on one conversation. That broke
the Biz Hub Apps weekly timesheet's W6b scenario: its week ending date has a
rerender in both handlers, the rerender rebuilds the timesheet's lines, and the
view then showed lines the conversation did not hold. Before it, and again now,
typing a value and leaving with Tab sends the change's rerender at once and the
blur's after its 100 ms deferral, when the first has been answered; nothing
makes the deferred rerender wait, so a server slower than that could still
overlap them. The revert also takes out the follow-ups' commit of a field's
typed text before a gather, so a save, action or zoom made while a date, time
or number item's text is still being typed gathers the value from before the
typing, as before 16 Nov (SmartClient commits those items' text only when they
are left). The change and blur handling is to be redone as a whole after the
release; `SmartClientRerenderOnceSailIT` checks that the Rerender Fixture,
which mirrors the Apps week ending date, sends its change and blur rerenders
one after the other, never at once.

*Workaround in the suites.* The SmartClient executor types a field with a
change handler one key at a time, waiting for what each key starts before it
types the next, then leaves the field with Tab (see `SmartClientSelenide.text`).
A script that types into such a field keeps every key; only a real user, or a
test that sends a burst of keys itself, sees the bug.

## Java Tests from the Control Panel

The Control Panel's **SAIL** tab can turn a SAIL automation into Java, as well
as record one ([Recording](#recording)). It is for DevOps users. Enter or
generate the SAIL (**Menu SAIL** and **Module SAIL** write one from a module's
menu or documents, for the user, UX/UI and user agent type chosen above them),
then, under **Execute**:

- **Generate Test** shows, in the results, the Java that the PrimeFaces Inline
  Web Driver executor (`org.skyve.impl.sail.execution.pf.PrimeFacesInlineWebDriverExecutor`)
  generates: one method per interaction, and a `@Test` method that calls them.
  The **Executor** combo has that one value, and defaults to it.
- **Download** gives the same as `Sail.java`: a JUnit 5 class `Sail`, in the
  default package, tagged `sail`, that extends `org.skyve.sail.PrimeFacesSelenium`.
  Before each test it starts the browser that
  `SailScenario.defaultBrowser(...)` gives the automation's user agent type,
  and stops it after.
- The external (PrimeFaces) Control Panel's **Download** does the same for the
  chosen module's menu: it generates the menu SAIL for the external UX/UI and
  a desktop browser, and downloads it as `Sail.java`.

What the generated test does:

- **The base URL** is the Control Panel's **Base URL**, as the browser
  configuration's own value, so it is only a default: `-Dsail.baseUrl`,
  `SAIL_BASE_URL` or the properties file overrides it
  ([Settings](#settings)), and `sail.browser`, `sail.headless` and
  `sail.timeoutSeconds` apply.
- **Gestures fail** with an `AssertionError` naming the element and the page
  when the element is not on the page, not shown, disabled, or (for text) read
  only. Each lookup waits for its element, up to `sail.timeoutSeconds`.
- **Steps the generator cannot write** become "not supported by this
  generator" comments; the steps are listed in [Other Executors](#other-executors).
  In PrimeFaces, so do `listGridNew`, `listGridZoom` and `listGridSelect` on a
  grid with no button for them on the generated page, such as a list view's
  Vue list grid.
- `<execute>` becomes `execute("...")`, which runs the script in the page.
- Values are written as Java string literals, as the SAIL has them: `{run}`
  and `{var:name}` are not substituted, and the sign in password from the
  SAIL is in the source, so keep a downloaded test with real credentials out
  of the repository.

To run `Sail.java`, save it as `src/test/java/Sail.java` in a project that has
`skyve-sail` (`org.skyve.sail`) in its test dependencies:

- in the Skyve repository:

  ```bash
  mvn -pl skyve-war -am verify -Psail -Dit.test=Sail \
  	-Dfailsafe.failIfNoSpecifiedTests=false -Dsail.baseUrl=http://localhost:8180/skyve/
  ```

- in an application, through surefire with an explicit test
  ([Keeping SAIL out of the build](#keeping-sail-out-of-the-build)), adding
  the application's no-rerun profile if it has one (Biz Hub Apps: `-Psail-it`):

  ```bash
  mvn test -Dtest=Sail -Dsurefire.failIfNoSpecifiedTests=false -Dsail.baseUrl=http://localhost:8180/myapp/
  ```

### What generation leaves out

**Menu SAIL** and **Module SAIL** generate only what the SAIL user is shown,
so that the script never names a widget its view lacks:

- **Privileges and constant conditions.** A step the user's privileges do not
  let the view show is left out without a word, as the renderers leave the
  widget out: a custom or class-based action the user cannot execute, Save
  without create or update, Delete without delete, a new data grid row without
  create on the grid's document. So is a step that a constant condition
  (`true` or `false`) hides or disables.
- **Other conditions.** A step that any other condition hides or disables, or
  could, on the step or on its button's containers, is never dropped
  silently. The generator evaluates the condition on two test instances, the
  new instance the script opens (the Bizlet's `newInstance`) and one holding
  test data as `<testDataEnter/>` enters, and leaves the step out with a
  comment naming the condition as the view declares it:
  - `not generated: action Restore depends on disabled="notBackupSelected", which hides or disables it on both test instances`;
  - `not generated: tab tab depends on visible="shown", which depends on what the script enters`,
    when the two instances disagree; a condition on `persisted` or `changed`
    "depends on what the script enters and saves", and one that throws
    "cannot be evaluated here (...)".

  The script's author decides whether to write the step by hand.
- **Generation runs application code**: the Bizlets' `newInstance`, view
  conditions and the test data builder. The Control Panel rolls back what
  generation wrote, which also discards anything else the request wrote
  before; work done in an autonomous transaction stays committed, so document
  numbers taken while generating with `DocumentNumberAutonomousTransactionGenerator`
  are used up.
- Limits are under [Known Limitations](#known-limitations).

The interpreted executors ([How the Interpreted Executors Work](#how-the-interpreted-executors-work))
run the same SAIL without generating Java, with every op-code; prefer them for
tests you keep.

## Parity layer 2

Parity layer 2 runs a SAIL script twice against one deployed server, once in
a browser and once through the agent engine over `/mcp`, from the same data,
and compares what each run **saved**, as the server's audit rows record it.
Layer 1 (the engine's own step checks, on H2) judges the steps, and layer 2
holds its engine leg to the same judgement: each IT applies the member's
layer 1 table of known differences and outcome counts
(`sail.engine.LayerOne`, which calls the layer 1 test's own assertion), so a
step that does not pass on the server must be the step layer 1 names, for
the cause it names, and the two layers cannot drift apart.

The ITs are in skyve-war's `src/test/java/sail/parity`, one per script:

| IT | Script | What its saves cover |
|---|---|---|
| `ConvertersDatesParitySailIT` | `sail/kitchenSink/pf/pf-converters-dates.xml` | every date converter typed in fields and an inline grid row (PrimeFaces) |
| `KitchenSinkScenarioParitySailIT` | `sail/kitchenSink/scenario/kitchensink-scenario.xml` | an insert in PrimeFaces and a delete in SmartClient, with a document number |
| `AdminContactsParitySailIT` | `sail/admin/pf/02-contacts-communications.xml` | admin documents inserted, updated and deleted, uploads, generated data (PrimeFaces) |
| `AdminContactsScParitySailIT` | `sail/admin/sc/02-contacts-communications.xml` | the same in SmartClient, which shows that SmartClient saves untouched two-state check boxes as null, as the engine does |

Scripts that sign in as a user they make during the run (admin 03 and 11)
are left out: the engine leg signs in with tokens issued before the run.
Admin 08 is left out too: it is mostly uploads and tags, whose bytes and
associations the audit does not show.

### Running it

Each IT is tagged `sail`, so it runs only with `-Psail`, or through surefire
with an explicit `-Dtest`, against a disposable server with the `demo`
customer (it has the audit interceptor; `bizhub` has not). It needs the
server's database, which it reads directly. The engine leg makes more `/mcp`
requests a minute than the default agent rate limit (120 a user), and a
`429` fails the IT, so give the server a high limit in its `skyve.json`
before it starts: `"agent": {"requestsPerMinute": 100000}`.

```bash
mvn -pl skyve-war -am test -Dtest=ConvertersDatesParitySailIT \
	-Dsurefire.failIfNoSpecifiedTests=false -Dsurefire.rerunFailingTestsCount=0 -DforkCount=1 \
	-Dsail.baseUrl=http://localhost:8180/skyve/ \
	"-Dparity.jdbcUrl=jdbc:h2:file:<run>/content/skyve;IFEXISTS=TRUE;IGNORECASE=TRUE;AUTO_SERVER=TRUE"
```

| Setting | Default | |
|---|---|---|
| `parity.jdbcUrl` | none: the IT is skipped, saying why | the server's JDBC URL. The run-skyve server's H2 has `AUTO_SERVER=TRUE`, so the IT can read it while the server runs. |
| `parity.jdbcUser`, `parity.jdbcPassword` | `sa`, `sa` | the database user |
| `parity.customer` | `demo` | the customer the scripts run as; it must have the `RDBMSAuditInterceptor` |

Do not set `sail.failureDir`, `sail.snapshotDir`, `sail.videoDir` or
`sail.evidence` for a parity run: the token's page must never be recorded,
and the IT refuses to start the token's scripts if a setting would keep
evidence. A run takes about three minutes for the converters script, most of
it the backup and the two restores. A SmartClient leg needs the desktop
`skyve-min.js` built in the server's war.

### What a run does

1. Checks that the customer audits its writes.
2. Backs up the data (`parity-backup.xml`, PrimeFaces: Data Maintenance, with
   the content and the audit log, no redaction).
3. **The browser leg**: runs `parity-run-token-<device>.xml` (its call,
   `TakeRunToken`, notes the run token) and then the script, unchanged, as
   one run of the SAIL harness; then reads the audit rows written after the
   newest row before it.
4. Restores the backup (`parity-restore.xml`, SmartClient), so that the
   engine leg starts from the same data and the same document numbers.
5. Issues a one day write token for admin through the UI
   (`parity-issue-token.xml`).
6. **The engine leg**: runs the same script through `SailEngineExecutor` with
   `McpAgentEndpoint`, so that every step is a call of `/mcp` as admin's agent,
   under Verify, so that a step it cannot do does not stop the saves after
   it; then reads its audit rows. The executor reads the metadata as a user
   of the server's customer (`parity.customer`), not the test's H2 customer
   (`bizhub`), whose modules and roles differ, so a per-customer difference
   is the server's. The browser leg's harness builds its views as a user of
   the server's customer too.
7. Revokes the token through the UI (`parity-revoke-token.xml`), whether or
   not the leg failed, and checks that it answers 401.
8. Restores the backup again, whether or not a leg failed, and deletes it
   (`parity-delete-backup.xml`) only once it is restored, so the server's
   data is left as it was found. A restore that fails leaves the backup on
   the server, to restore by hand from Data Maintenance. A failure of a leg
   is the one reported, with any failure of the clean-up after it added as
   suppressed. (A backup that fails midway can leave a partial backup, and
   the completed jobs it deletes first are gone for good.)
9. Normalises both legs' rows, compares them, writes the report to
   `target/sail/parity/<script path>.txt`, such as
   `admin-sc-02-contacts-communications.txt` (with the normalisations and the
   engine's step table), and fails on any difference that the IT's table of
   known differences does not accept, on an engine leg that does not meet
   the member's layer 1 table (a step it does not name, a named step that
   passes, another cause, other outcome counts: so a leg cut short is never
   green), on any engine step that failed for the transport (a `429`, a
   request not answered), on any engine row whose `actedBy` is
   not this run's token (`agent token SAIL parity <time> (<id>)`), and on any
   browser row with an `actedBy`.

A leg that wrote no audit rows fails the run, as does a customer without the
interceptor: a run never passes by comparing nothing.

### What it compares

The rows are aligned by operation, module and document (`I
kitchensink.ConvertersFixture`), as a longest common subsequence, so that one
row only a leg wrote does not shift every row after it. Each aligned pair is
compared column by column (operation, module, document, user) and, in the
detail JSON, bean by bean (the record is `the record`, a grid row
`dateRows[0]`) and value by value. Each difference is one line of the report:

```text
browser #0 engine #0 I kitchensink.ConvertersFixture value dateRows[0].ddMmYyyy: browser "2026-05-06" engine "2026-05-07"
browser only: browser #1 U kitchensink.ConvertersFixture U kitchensink.ConvertersFixture "SAIL dates mxhdbq6f a" by admin
```

An IT accepts a difference with an entry of its table, `KnownDifference(kind,
reason, regex, most)`; the regex is found in the line, and the entry accepts
at most `most` lines, in the order of the rows, so a broad regex cannot hide
more of them: any more are unexpected. The kinds are **executor
gap** (a step the executor cannot do yet, so the engine did not save what the
browser did), **engine difference** (the engine saves something else than the
renderers), **renderer difference** (a renderer saves something else than the
engine and the other renderer) and **normalisation gap** (something that
legitimately differs and is not normalised yet). An entry that accepts
nothing is listed as "no longer met", so that the table can shrink as the
executor improves; it does not fail the run.

**What it cannot see.** The audit detail (`AuditJSONGenerator`) leaves out
relations, so an association's target (a wrong lookup, a wrong contact) is
not compared; and content is audited as its id, a UUID that `RECORD_IDS`
normalises, so the bytes of an upload are not compared. A difference in
either passes layer 2.

### The normalisation table

`AuditNormaliser.Normalisation`, applied in this order:

| Entry | What | Why, and what is done |
|---|---|---|
| `AUDIT_ROW` | the audit row's own `bizId` and `millis` | never the same in two legs; dropped |
| `AGENT_COLUMNS` | `actedBy`, `actionName`, `conversationId`, `taskRun` | filled for an agent's changes only; dropped (the IT checks that every engine row's `actedBy` names this run's token, and that no browser row has one) |
| `RECORD_IDS` | every record id, in the columns and the detail | made afresh for each insert; each becomes `{id}` |
| `RUN_TOKEN` | the leg's run token in any text | each run has its own; the exact token the leg ran with becomes `{run}` (the engine leg's from its `RunState`, the browser leg's from `TakeRunToken`); any other word stays and is compared |
| `NOW_TIMES` | a date-time or timestamp within the leg, a minute either side | stamped when the record is made or saved (a created time, a default of now); becomes `{now}`. A typed date-time is far from the run and stays. The limit: two times within the leg compare equal, so a wrong time of the run's own is not seen. The window cannot be the row's own time, as a default of now is stamped when the record is made, which can be long before its save |
| `ROW_ORDER` | rows written in the same millisecond | one save writes its rows in the flush order; they are sorted by operation, document and values |

Business keys are compared, after the replacements above. Versions and
optimistic locks are not in the audit detail, so there is nothing to
normalise for them.

### Token hygiene

- The token exists only in memory, for the run: `TakeIssuedToken` reads it
  from the Issue message, clears the page's messages and leaves the page at
  once, and returns nothing, so it is never a script variable. The token's
  scripts run in a scenario of their own that keeps no evidence.
  `McpAgentEndpoint` holds it for the user and never logs it; its
  `toString` and its refusals do not include it.
- The token is named `SAIL parity <base-36 time>`, which the audit's `actedBy`
  shows and the revoke finds it by.
- The token is revoked whether or not the leg failed, and the run checks
  that it then answers 401. If the issue failed after the token was issued,
  the revoke still runs. The call's static holder is emptied even when the
  issue script fails.
- After a run, a token found in `target/sail`, the surefire reports or the
  server log is a bug: grep for `skyve_[A-Za-z0-9_-]{43}`.

### The endpoint

`org.skyve.sail.engine.McpAgentEndpoint` is the executor's `AgentEndpoint`
over `/mcp`. It speaks revision 2026-07-28 (`server/discover` at sign in,
`MCP-Protocol-Version`, `Mcp-Method` and `Mcp-Name` headers, the revision in
`_meta`) and declares form elicitation, so that a hold or a question comes
back as `input_required` with an id. A hold is confirmed by retrying the call
with `requestState` and an accepted `confirm` form; a question is answered (or
declined) the same way with the `answer` form. A question's form carries
only the buttons that go on, so the endpoint reads the whole question
(`pendingQuestion`, with its aborts) with `observe`. A refusal becomes an
answer with its code, message and detail; a JSON-RPC error (an unknown tool)
throws. A `429` fails the call at once with the server's reason and its
`Retry-After`: the endpoint never waits to send it again (SAIL has no fixed
waits), so a script over the user's rate limit must make fewer calls.
`signIn` selects the token registered for the user and password, refuses
others with the engine's text ("The user name or password is not correct"),
and answers `HTTP 401: ...` for a token the server refuses.

## Other Executors

The `Executor` visitor (`org.skyve.metadata.sail.execution.Executor`) has
other implementations besides the browser executors: the generators below,
which write test code instead of driving a browser, and the agent engine
executor ([The agent engine executor](#the-agent-engine-executor)), which runs
a script through the agent tools with no browser.

- skyve-ext `WebDriverExecutor`, with its skyve-web PrimeFaces subclass
  `PrimeFacesInlineWebDriverExecutor`, which the Control Panel uses
  ([Java Tests from the Control Panel](#java-tests-from-the-control-panel)).
  The Selenese executors have been removed.
  - They emit a "not supported by this generator" comment for `upload`,
    `testMessage`, `testGridRows`, `testWidget`, `navigateMenu`, `testMenu`,
    `switchMode`, `listGridFilter`, `listGridClearFilter`, `listGridSort`,
    `captureValue`, `captureCell`, `captureTitle`, `dataGridLink`,
    `dataGridMove`, `listMembershipMove`, `navigateBack`, `refresh`,
    `closeWindow`, `listGridTool`, `executeAsync`, `waitFor`, `testScript` and
    `call`, and for `navigateLink window="new"`,
    whose new window the generated code does not follow. `navigateLink
    window="new"` and `closeWindow` still move the contexts as the
    interpreted executors do.
  - The PrimeFaces generator also emits a "not supported" comment, and no
    gesture, for a grid step or `lookupDescriptionPick` with `rowContaining`,
    for a combo or radio `dataEnter` with `match="code"` or `match="label"`,
    for `lookupDescriptionAutoComplete` with `pick`, and for `confirm="false"`.
    The context still follows.
  - `execute` still becomes `execute("...")`. The generated call runs the body
    raw, without the `sail` argument. With `variable`, the generator also emits
    a comment, "the generated code keeps no result", as the variable is not
    kept.
  - They do not substitute `{run}` or `{var:name}`: the generated code has
    them as written.
  - With `confirm` absent or `true`, the generated code answers the action's
    confirmation when the action has confirmation text.
- The SAIL generator (`org.skyve.impl.generate.sail.Generator`) writes menu and
  view scripts, with `GenerateViewVisitor` deciding each view's steps
  ([What generation leaves out](#what-generation-leaves-out)). It adds
  `<switchMode/>` after the generated `<login/>` for desktop automations.

### The agent engine executor

skyve-sail's `org.skyve.sail.engine.SailEngineExecutor` runs a script with no
browser, through the agent engine's tools (`open`, `set`, `get`, `action`,
`save`, `query`, `rows`, `describeSystem` and the rest), as an MCP client would.
It reaches the engine through an `AgentEndpoint`: `InProcessAgentEndpoint` signs
the script's user in as an agent in the test JVM and runs each call in a
transaction of its own; a remote endpoint over `/mcp` can stand in for it. An
operation the engine holds for a person is confirmed with the same tool and
arguments, the executor standing in for the person; a question is answered with
the button the step chooses. `AbstractEngineSail` (skyve-war tests) runs a
script, or a suite member under its suite strategy, on H2.

Each step's result is one of PASSED, FAILED, NOT_SUPPORTED (the executor does not
map it: "not yet supported: ..."), NOT_RUN (an earlier step of its procedure
threw, or the step skipped the test) and VACUOUS. A check of the state the steps
before it left (`testValue`, `testGridRows`, `testWidget`) that holds after a
step that did nothing, with no navigate, login or logout step since, is VACUOUS,
not a pass: it may hold only because that step did nothing. This reaches into an
interaction's `<after>` and the next interaction, whose contexts carry on. Its
reason names the step ("step 5 did nothing", or "step 5 of Interaction did
nothing" in another procedure). A step that only reads (a check, a capture, a
comment, a pause) does not count as doing nothing, and a list filter that did
nothing stops counting once a later filter of the same column of that list, or a
clear of it, leaves the list as a browser's.

What each step does without a browser:

| Step | What the engine executor does |
|---|---|
| `login`, `logout` | Signs the user in as an agent with the roles the database gives them (or the registered view roles), or out. A wrong password fails the step, and `testFailure` after it passes. |
| `switchMode` | Nothing, and passes: the engine has one UX/UI (`agent`). |
| `navigateMenu` | A list or edit item the agent's menu offers (`describeSystem`'s lists and edits) pushes its list or opens a new record. An item the agent's menu does not offer fails, as does an edit item of a module `describeSystem` does not show (one with no document, query or default list the user can read), though `open` would open it. A tree, map, calendar or link item, or a group (which a browser only opens), is not supported. |
| `testMenu` | Checks the agent's menu (`describeSystem`): the module, a list item by its title, groups and query, document or model, an edit item by its title, groups and document, and a group by whether an item in it is shown. As in a browser, a module or item the menu metadata does not have fails the step, even with `present="false"`. A tree, map, calendar or link item is not supported. |
| `tabSelect` | Checks the agent view has the tab, as the automation's renderer finds it, and does nothing else: the engine shows every tab's fields at once. A `desktop` automation reads a `::` path, each title a tab's localised title, as SmartClient does; any other takes the path as one localised title, as PrimeFaces does. It then reads the tab's state from the observation's `tabs`, as the renderer would. A tab is hidden when it, its tab pane, or an enclosing tab, tab pane or box is invisible, and disabled when it, its tab pane or an enclosing tab or tab pane is disabled (a box passes enabled through). SmartClient checks each tab of the path in turn and fails a hidden one ("not shown (hidden)", whatever its disabled state) or a disabled one ("Tab [path] not selected", as SmartClientInterpretedWebDriverExecutor says); for a title shared by tabs at different nesting levels the engine reads the first visible one in view order, where SmartClient's helper takes the first in tab set order. PrimeFaces fails a hidden tab ("Tab not selected") and selects a disabled one, as PrimeFacesSelenide.tab does. A tab inside an outer tab that is not selected counts as shown, as the engine has no selected tab. |
| `testWidget` | A binding must be bound by a widget of the agent view, or the step fails as the browsers fail it ("is not in the view"). It is visible when the observation shows its field, grid or display widget, and enabled when its field is not disabled; a `secret` attribute's widget, or a kind the observation does not list (a zoom in), is not supported. An action is visible when the observation lists it and enabled when its entry is not `disabled` (the engine lists an action the view shows but disables with `disabled: true`, and leaves out one it hides), so `enabled="false"` needs it shown and disabled and `visible="false"` needs it not shown, as in a browser. A download, upload, BizPort, report or print action is never listed (the engine refuses to run one), so its state is not supported. A Remove the view disables is not listed either (the engine lists Remove only when it can run), so `enabled="false"` of it fails as not visible where a browser passes. A tab must be on the agent view (a `desktop` automation names it by the path's last title, as SmartClient's locator does; any other by the whole path as one title), and its state is read from the observation's `tabs`: shown when it is listed, enabled when it is not `disabled`. SmartClient reads the first visible tab of the title in view order and takes a tab disabled by its tab pane or an enclosing tab or tab pane as disabled; PrimeFaces is enabled when any tab of the title is, and disables a tab only by its own condition, so `enabled` of a tab disabled only by its pane or an outer tab can differ from a PrimeFaces browser (decision 53 follows SmartClient). The engine has no selected tab, so a tab inside an outer tab that is not selected is shown when its conditions show it: `<testWidget tab="Inner" visible="false" />` fails there, where both browsers pass it while the outer tab is not selected. Under the None strategy the step does nothing, a tab's included, as in a browser; so does `testGridRows`. |
| `testMessage` | Checks the messages of the step before it (an error message matches `type="error"` or a fatal one, a `warn` one `type="warning"`), or the view's when that step made no call. |
| `captureTitle`, `captureCell` | Keep the view's title, or a data grid's or a list's cell as the engine shows it (a list's as its filter and sort leave it; see the Engine executor details under list grids), through the step's pattern. A blank value fails, as in the browsers. |
| `remove` | Removes the zoomed-in row. With `confirm="false"` it calls nothing and passes: both browsers ask before every Remove, so the step is the person declining. |
| `call` | Runs a `SailCall` that does not need a browser with this executor. A call that extends `AbstractSailCall`, which refuses any executor but a browser's, is not supported, and is not run (its parameters are not checked either); an `AssertionError` from a call is a failed check, a `TestAbortedException` skips the test as in the browser, and anything else fails the step. |
| `testDataEnter` | Fills the agent view with generated data (`TestDataEnterViewVisitor`, `DataBuilder`), as `dataEnter` steps. The values are random. |
| `upload` | With `binding`, attaches the file (`attach`). With `action`, not supported. |

Not supported, out of scope for the engine executor: `navigateTree`,
`navigateMap`, `navigateCalendar`, `execute`, `executeAsync`, `waitFor`,
`testScript`, the browser calls, `dataGridMove`, `dataGridLink`,
`listMembershipMove`, `navigateLink` to a URL, `navigateBack`, `refresh`,
`closeWindow`, `pause` and `<upload action>`.

The engine runs the agent UX/UI, so its run differs from a browser's where the
UX/UIs differ: a menu item with a `<uxui>` list without `agent` is not in the
agent's menu, and agents never see or set a `secret` attribute. The
kitchen-sink and admin suite tests in `skyve-war/src/test/java/sail/engine`
(`KitchenSinkEngineH2Test`, `AdminSuiteEngineH2Test`) name every step that does
not pass, with its kind and reason (`KnownDifferences`).

Admin's member 08 (tags and communications) deletes the rows it makes in its
clean-up interactions. When those do not run, as under the engine, where the Tags
list is not in the agent's menu, its rows stay: a later run of 08 in the same
database (the SmartClient member after the PrimeFaces one) fails its guard that
no earlier run left contacts. The engine tests empty H2 between members, so their
tables hold; an engine run of the admin suite against a server needs the suite's
backup and restore bracket around it (see
[Admin: application suite](#admin-application-suite)), or it leaves rows that
fail the next run.

### Converting a script to a task

skyve-sail's `org.skyve.sail.engine.SailTaskConverter` converts a parsed script
to task drafts without running it:
`SailTaskConverter.convert(customer, automation)`, on a thread whose user is of
the customer (it reads the customer's metadata, as the engine executor does),
returns a `SailConversion` for each part of the automation: its before steps,
each interaction (its before steps, steps and after steps) and its after steps.
Each part has the draft steps the task draft builder takes (`DraftCall`s that
are not answered, and a `DraftUnresolved` for each step that cannot cross) and
a report of one line per step, at its place as the engine executor names it
(`Interaction name #3`), in script order: `converted` with its calls,
`carried nothing (reason)`, or `cannot cross (reason)`, with notes.
`SailConversion.text()` is the plain report; the records are for tests and
callers. Each part with a call that names a module also has its task draft
(`SailConversion.draft()`), which the task draft builder (`TaskDraftBuilder`,
the one `draftTask` uses, with no saver) makes of the part's steps and names
after the part (`Lookup values: zoom and delete` is
`LookupValuesZoomAndDelete`): its XML is a task document, with a decision for
everything the builder cannot know (each typed value a candidate input, the
confirmation, the name) and an `<unresolved>` step for each step that cannot
cross, which the validator refuses until it is written or removed. The builder
finds a list's row found by its text with no filter by the document's
business key: a `find` whose key contains the text, an input, with a
`keyFinder` decision, as the find can pick another record. A key made by code,
one that is not one text attribute, or one the list has in no filterable column
leaves the step unresolved, saying why; so does the remove of a zoomed row from
inside its zoom. A record opened by a bizId a capture took is opened by the
variable of the capture's `get`. To convert scripts to files from a shell or a
build, see [Converting from the command line](#converting-from-the-command-line).

A step converts to exactly the calls the engine executor makes for it, with what
the metadata tells in place of what an observation would (a field's widget, a
grid's inline flag, a constant domain's options, an action's class); values
typed as display text go through `DisplayText` as the executor types them, and a
value stored differently from how it was typed is said ("typed '1.234' is stored
as shown, '1.23'"). The converter writes only task statements' calls
(decision 44); a SAIL step name reaches a draft only as the name of an
`<unresolved>` step.

| Step | Conversion |
|---|---|
| `login`, `logout`, `switchMode`, the context steps, `navigateList`, a menu's list item, `tabSelect`, the checks (`testValue`, `testGridRows`, `testWidget`, `testMessage`, `testMenu`, `testScript`), `testSuccess`, `comment`, `pause`, `waitFor` | Carry nothing. A list view's `listGridFilter`, `listGridClearFilter` and `listGridSort` carry nothing too, and are folded into the `query` of the next finder of the list ("folded into the finder of ..."); `listGridSelect` and `listGridTool` on a list view change nothing a task reads. |
| `navigateEdit`, a menu's edit item, a list view's `listGridNew` | `open` of a new record, or of the record a `bizId` names: a literal bizId is kept in the call, and the draft takes the record's bizId as an input (the builder's `openedRecord` decision), never a constant of the task. |
| `dataEnter` | `set`, the value typed as the executor types it (a combo or radio's option from its constant domain, by label, code or position); into a lookup, a `find` with the text and a `set` of the record it answers; into an inline row's cell, a `set` of the cell (an option by label or code, as the engine's grid columns show a combo's options; not by position). |
| `lookupDescriptionAutoComplete`, `lookupDescriptionPick rowContaining` | `find` and `set` of the record it answers. |
| `lookupDescriptionNew`, `lookupDescriptionEdit`, `zoomIn`, `dataGridNew`, `dataGridZoom`, `dataGridEdit`, `dataGridRemove`, `dataGridSelect` | `add`, `zoomIn`, `remove` or `select` as the executor calls them; an inline grid's row edit makes no call for a row the task added, and a `rows` read for a row, found by its text, of a record the task did not make. |
| `action`, `save`, `ok`, `cancel`, `delete`, `zoomOut`, `remove` | The same tool; where the engine asks for a confirmation (`action`, `save`, `ok`, `delete`), it is confirmed. |
| `upload` with a `binding` | `attach`, naming the classpath file by its name, type, size and SHA-256, never its bytes. |
| a list view's `listGridZoom rowContaining` | `query` (the list's filter and sort, first page) and `open` of the record it answers. |
| `captureValue` with no pattern, of a field that shows its value | `get`; a later value that is exactly its `{var:x}` (a text field's value, a `navigateEdit` bizId) is the `get`'s answer. |

A list's filter and sort are folded by a finder in the same part only: the list
view stays for the next interaction, and a finder there takes the filter, but
the filter step's line in its own part's report still says no finder follows it.

A value only a run would know is `DraftCall.answerOf(n)`, the answer of the
part's call `n`, with the text that chose it in the call's `shown` (under the
binding: a lookup's, or a grid's for its row; a list's row under `bizId`, the
argument of the `open` it chose): the record
a `find` or a list's `query` answers, the row an `add` made, the row a `rows`
call answers (a row of a record the task did not make, found by its text), the
value a `get` read. In a record the converter's own call made, a grid's rows are
exactly the rows its `add`s made, so row `n` and a `rowContaining` are found
among them with no call. Every row found by text is said ("the first row that
contains it in any column"): a parsed script keeps no recorded comment that
would say a text matched several rows. `{run}` and a `{var:x}` the script is
given from outside stay as written, and the report says each becomes an input.

A `testValue` after a save with no change since is listed as an output
candidate.

Cannot cross, each with its reason: the browser-only steps (`navigateTree`,
`navigateMap`, `navigateCalendar`, `navigateLink`, `navigateBack`, `refresh`,
`closeWindow`, a menu's tree, map, calendar, link or group, `execute`,
`executeAsync`, `call`), which also leave a view the converter cannot follow, so
the steps in it cannot cross either; `testFailure`, the step it checks, a step
with `testSuccess="false"`, and a declined confirmation (`confirm="false"`): a
task of a failing or declined path is not a task; `dataGridMove`,
`dataGridLink`, `listMembershipMove` (no tool); `captureCell`, `captureTitle`, a
capture with a pattern or of what a combo, lookup or membership shows, and any
later use of their variable; a captured value used inside other text; a
membership's `dataEnter`; `testDataEnter` (a fixture's generated values); a
list grid's New, zoom or selection on an edit view (whether it continues the
conversation is known only to a run); a row by position in a record the task did
not make, or of a list; a list whose filter cannot be typed without running (a
variant domain, a model's list); a step in a record another part opened.

`SailConversionOracleH2Test` (skyve-war) converts every member of the
kitchen-sink and converters suites, runs each through the engine executor on H2
with an endpoint that records its calls, and asserts that the converter's calls
for each step it converts equal the executor's where the executor's step passed,
with each `answerOf(n)` a value the executor's call answered (of a `find`,
`query` or `rows`, the bizId of one of its rows, and where the converter shows
the text that chose the row, the first row with that text, as the executor
picks it), and that a step that carries nothing makes only reads in the run.
The oracle matches the shown text against the answer's raw values, where the
executor matches a list's display text: they agree on both suites, and a member
that picks a row by a formatted value (a display date, say) would fail the
oracle, never pass it wrongly. The differences it allows are
named, each with its reason, in its `Difference` table, and each must be met: so
far one, the executor's confirmation or answer as the person who stands in for
the run, which a task's confirm policy gives. Each step the converter refuses
where the executor's step passed is named in its `Refusal` table, and each
suite's counts are held to floors kept in the test. Every part's draft is a
task document whose unresolved steps are the steps that cannot cross and the
builder's named gaps (`DraftGap`, each named by its reason and the shape of the
call it leaves, and held to a ceiling of both suites' steps), which the
validator refuses; a fully
converted part's draft validates as a saved task; and no draft holds a bizId the
run saw. `SailTaskConverterH2Test` pins each rule on a short script, including
the rules the suites do not reach (a row of a record the task did not make,
read with `rows`).

#### Converting from the command line

The Maven goal `convertSail` converts a project's scripts against its metadata,
with no server (it compiles the project first):

```
mvn skyve:convertSail -DsailScripts=src/test/sail/kitchensink.suite.xml -Dcustomer=acme
```

`sailScripts` takes suites, scripts or folders of scripts, separated by commas;
`customer` is the project's only customer when not set (asked for when it has
several, and the goal refuses to run when none is named or found); `taskDrafts`
is the output folder (default `target/task-drafts`). Outside Maven, the main
`org.skyve.sail.engine.ConvertSail <customer> <output folder> <suite, script or
folder>...` does the same, on a classpath that holds the project's metadata,
its generated domain and skyve-sail; it exits 0 when it converted, 1 when it
refused what it was given, 2 on a usage error and 3 on any other failure (a
file or folder that cannot be read or written, Skyve's boot), naming it and its
causes. Both boot what the converter needs: CDI, and a super user of the
customer over an empty in-memory H2 database, and refuse to run on a thread
that already has a Skyve persistence bound or in a JVM where a Skyve session
factory is already built (an earlier goal of the same build, such as
`systemDocumentation`, leaves both), rather than convert against its database.
Once the conversion ends, however it ends, they close and unbind the thread's
persistence, close the session factory they built and put back the persistence
settings they changed, so nothing of the conversion is left in the JVM and it
can convert again.

Each script gets a folder of its own under the output folder: a suite's member
`sc/find.xml` of `kitchensink.suite.xml` goes to `kitchensink/sc/find`, a
script in a named folder `scripts` to `scripts/<its path in it>` (suites in the
folder are skipped, as their members are already there), and a named script to
its file name without `.xml`. The folder holds a draft per part with a call that
names a module, `NN-<TaskName>.xml` numbered from `01` in the script's order,
and `report.txt`: each part's report, then its draft's decisions, and whether
the draft validates as a saved task of the module of its first call (one with an
unresolved step is not validated until the step is written or removed). A draft
that does not validate is reported, never failed. Files the conversion writes
replace those of the same name; nothing else is removed. A script or folder that
does not exist, a script that does not parse (named with its line), a suite's
member that is not a normalised path inside the suite's folder (the suite's own
rule), a script whose folder would not be inside the output folder (a file
named `...xml`, whose folder would be `..`), or two scripts that would write to
the same folder fail the run before anything is written; a draft or report that
cannot be written fails it then, leaving the files written before it. A folder
is read with the folders linked from it. The run ends with a summary such as `Converted 18 SAIL script(s) to
161 part(s): 102 task draft(s), 20 of them validating as saved tasks, and 270
step(s) that cannot cross, written to target/task-drafts`.

## Adding an Op-code

An op-code touches the language, every executor, the harness, the recorder,
the conformance suites and this document. Work in that order, and land each
layer with its tests. The window steps are a worked example: commits
`08afbed6e0` (language), `8782d4d550` (harness) and `68ac09e728` (recorder).

**1. Language (skyve-core).**

| File | Change |
|---|---|
| `org/skyve/metadata/sail/language/step/...` | The step class, in the package for its kind. Annotate it with `@XmlType` and `@XmlRootElement`, both with `namespace = XMLMetaData.SAIL_NAMESPACE`. It implements `Step`: `execute(Executor)` calls `executor.executeYourStep(this)`, and `getIdentifier` labels it in traces. A row step implements `GridRowStep`, and a capture `CaptureStep`. Its Javadoc is its specification, including how it fails. List it in the package's `package-info.java`. |
| `Procedure.java`, `Interaction.java` | `@XmlElementRef(type = YourStep.class)` in the step lists. Otherwise the step does not unmarshal. |
| `org/skyve/metadata/sail/execution/Executor.java` | `executeYourStep(YourStep)`. This breaks executors outside Skyve: add it to [Upgrading](#upgrading). |
| `org/skyve/impl/sail/execution/ContextualExecutor.java` | The context changes, and any rule that is the same for every renderer |
| `sail.xsd` | Edit it by hand, in both copies: `skyve-war/src/main/java/schemas/sail.xsd` and `skyve-core/src/test/resources/schemas/sail.xsd`, which must be identical. The schema is hand-maintained: `XMLMetaData.main` (schemagen) writes the schemas from the JAXB classes, but cannot emit the `block="#all"` on the suite member types or the `xs:documentation` the schema carries, so regenerate only to compare, and merge the difference by hand. `SuiteXmlTest` checks that `block` still stops `xsi:type` substitution. |

Rules the XSD cannot express, such as "exactly one of `row` and
`rowContaining`", are checked when the step runs, and fail with a
`MetaDataException`. Test the step class, the XML round trip
(`SailLanguageXmlTest`) and any context change (`ContextualExecutorTest`).

**2. Generators (skyve-ext).** `WebDriverExecutor` implements the method. Unless
they generate code for it, they emit the "not supported by this generator"
comment and move the contexts; see [Other Executors](#other-executors). Update
`SailExecutorTest`, and `PrimeFacesInlineWebDriverExecutorTest` for PrimeFaces
code.

**2b. The agent engine executor (skyve-sail).** `SailEngineExecutor`
implements the method through the engine's tools, or throws
`NotYetSupportedException` ("not yet supported: ...") when the step has no
meaning without a browser; see
[The agent engine executor](#the-agent-engine-executor). Test each way it passes
and fails in `SailEngineStepsH2Test` (skyve-war), and update the known
differences of `KitchenSinkEngineH2Test` and `AdminSuiteEngineH2Test`, which fail
when a step they name starts to pass. Then teach `SailStepMapper`
(skyve-sail) the step: the calls the executor makes for it, or why it carries
nothing or cannot cross. Its visitor has no default, so a new step does not
compile until it does.

**3. Harness (skyve-war tests).** `InterpretedWebDriverExecutor` does what is
the same for both renderers: `substituteTokens` on values, checking columns
against the query, and the strategy. It leaves the gesture to a
[renderer hook](#renderer-hooks) that throws "is not implemented yet" until a
renderer overrides it. The PF gesture goes in
`PrimeFacesInterpretedWebDriverExecutor` and `PrimeFacesSelenide`, and the SC
gesture in `SmartClientInterpretedWebDriverExecutor`, `SmartClientSelenide`
and, for a new locator kind, `smartclient-sail.js`. A renderer with no UI for
the step overrides the hook to fail with the reason. Gestures and waits follow
the [Synchronisation Rules](#synchronisation-rules). Unit-test the shared part
in `InterpretedWebDriverExecutorTest`.

**4. Conformance.** Add the step to both kitchen sinks, with a `kitchensink`
fixture if none fits; `SailLanguageCoverageTest` fails until a shipped script
uses the element and each of its attributes, or its allow-list says why one
cannot. Add an inline failure test to each kitchen sink IT,
run under Verify, for each way the step should fail. Write each case as a
`@Test` with `assertAll`, not a `@TestFactory`: with reruns on, surefire
reports a failing dynamic test as a flake and the build passes. Run both
kitchen sinks headless and headed against a disposable server (the kitchen
sink suite, `KitchenSinkSuiteSailIT`), and the admin suite if the change could
affect it.

**5. Recorder (skyve-web).** If users make the gesture, record it:

| File | Change |
|---|---|
| `src/js/sail/recorder-sc.js`, `recorder-pf.js` | Detect the gesture and send its entry. Shared parts go in `recorder-core.js`. |
| `org/skyve/impl/sail/recording/SailRecordingBuilder.java` | Turn the entry into the step |
| `SailRecordingChecks.java` | Check the step against the metadata on Stop |
| `PrimeFacesRecordingMap.java` | PF: name any new element in the page's map |
| The two recorder round-trip ITs and their scripts | Record the gesture, then replay the recording unedited |

Rebuild the bundles with `ant compress` in `skyve-web`, and commit
`recorder-sc-min.js`, `recorder-pf-min.js` and their source maps. Browsers
cache Skyve's scripts, so hard-reload when testing by hand.

**6. Documentation.** In this document:

- the op-code reference row, with its PF and SC support;
- the list of attributes where `{run}` is substituted, if the step takes text;
- the recorder's gesture table;
- [Known Limitations](#known-limitations);
- [Upgrading](#upgrading).

Report any runtime bug the suites find as a Skyve issue. Finally, run
`SailScriptsUnmarshalTest` and `SailLanguageCoverageTest`.

## Upgrading

The SAIL language changes are additive for script authors. Code that
implements `Executor` directly is affected.

- `<description>` is new and optional on `<suite>`, `<scenario>`,
  `<automation>` and `<interaction>` ([Descriptions](#descriptions)). A
  script that uses it needs this version's `sail.xsd`: an older Skyve rejects
  it when the script loads.

- **Breaking:** `Executor` has 20 new abstract methods: `executeUpload`,
  `executeTestMessage`, `executeTestGridRows`, `executeTestWidget`,
  `executeNavigateMenu`, `executeTestMenu`, `executeSwitchMode`,
  `executeListGridFilter`, `executeListGridClearFilter`, `executeListGridSort`,
  `executeCaptureValue`, `executeCaptureCell`, `executeCaptureTitle`,
  `executeDataGridLink`, `executeDataGridMove`, `executeListMembershipMove`,
  `executeNavigateBack`, `executeRefresh`, `executeCloseWindow` and
  `executeListGridTool`. An executor outside Skyve must implement them,
  even if only to fail or to emit a comment. Executors that extend skyve-ext
  `WebDriverExecutor` inherit comment-emitting implementations.
- `CaptureValue` implements the new `CaptureStep` (variable and `pattern`);
  `CaptureValue.VARIABLE_NAME_PATTERN` is now declared there and still reachable
  through `CaptureValue`.
- `ContextualExecutor` keeps `{run}` and the variables in a `RunState`.
  `shareRun(RunState)` makes an executor use another's run for every
  automation, which is how a scenario shares them; without it, each automation
  starts its own run, as before.
- `upload`'s new `testSuccess`, the capture steps' `pattern` and
  `navigateLink`'s `exact` and `window` are optional, so existing scripts are
  unchanged. `ContextualExecutor` implements `executeNavigateBack`,
  `executeRefresh` and `executeCloseWindow` for the contexts, and
  `executeNavigateLink` with `window="new"` sets the contexts aside instead of
  needing one (`openWindowContexts()`, `closeWindowContexts()`).
- The six row steps (`dataGridZoom`, `dataGridEdit`, `dataGridRemove`,
  `dataGridSelect`, `listGridZoom` and `listGridSelect`) implement
  `GridRowStep`. Their `row` is no longer required in the XSD, and `getRow()`
  returns `null` when the step uses `rowContaining`. Code that unboxes
  `getRow()` must handle that case. `lookupDescriptionPick` is now a
  `GridRowStep` too, with the same change.
- `confirm` is now also an attribute of `ok`, `save`, `delete`, `remove` and
  `zoomOut`. On `action`, an absent `confirm` now means "answer positively if
  asked". Before, nothing was answered.
- Executors that extend `ContextualExecutor` must pass value attributes
  through `substituteTokens(String)`, which replaces `{run}` and `{var:name}`;
  see [The run token and variables](#the-run-token-and-variables).
- `dataEnter` without `match` still takes an option's position, so existing
  scripts are unchanged.
- `<login/>` does not switch renderers. Scripts for SmartClient follow it with
  `<switchMode/>`.
- An app that runs the PrimeFaces SAIL harness needs Mojarra on its test
  classpath. `skyve-sail` brings it ([Dependencies](#dependencies)); an app's
  own older pin of `org.glassfish:jakarta.faces` still wins, so it must be new enough.
- The harness is the `skyve-sail` jar, so assembling copies only the bases in
  `util`. It deletes an app's own files under `src/test/java/util` and
  `src/test/resources/util` first, so the copies of the harness an app has from
  an older Skyve go.

**The harness, suites and settings.** These changes keep existing ITs
compiling and running:

- New in the language: the `<suite>` root ([Suites](#suites)) and the
  `<scenario>`'s `testStrategy` default. Existing scripts are unchanged.
- Settings come from `org.skyve.sail.SailSettings` ([Settings](#settings)). The old
  property constants (`BrowserConfiguration.BASE_URL_PROPERTY` and
  `HEADLESS_PROPERTY`, `InterpretedWebDriverExecutor.FAILURE_DIRECTORY_PROPERTY`
  and `TEST_STRATEGY_PROPERTY`, `SailMedia`'s `*_PROPERTY` constants,
  `Selenide.TIMEOUT_PROPERTY` and `SailSuite.ONLY_PROPERTY`) are deprecated
  aliases of its keys. `Selenide.TIMEOUT` is deprecated; each browser waits
  with its own resolved timeout.
- Booleans are strict: `-Dsail.headless=yes` now fails instead of meaning
  headed.
- `BrowserConfiguration`'s getters return the resolved values, and its own
  browser, base URL and headless mode rank below `-D`, the environment, the
  test's code and the properties file.
- `variable(name, value)` on the test bases is now a code-level setting, so
  `-Dsail.var.name` beats it. The executor's `useVariables` is deprecated.
- The `SailSuite` builder (`new SailSuite(folder)...run(Consumer)`) is
  deprecated: write a `<suite>` file. `SailSuite.refuseTestStrategyOverride(what)`
  checks the settings outside code; `refuseTestStrategyOverride(what, settings)`
  also refuses an override in the test's code.
- The Selenese executors (`SeleneseExecutor`, `PrimeFacesSeleneseExecutor`)
  are removed; the Control Panel generates Java only, and its Download gives
  `Sail.java` instead of compiling a jar on the server, so the SAIL client kit
  in `skyve-tools/tools/sail` is gone too
  ([Java Tests from the Control Panel](#java-tests-from-the-control-panel)).
  `org.skyve.sail.PrimeFacesSelenium` asserts with JUnit 5, waits for elements up to
  `sail.timeoutSeconds`, and fails a gesture on a missing, hidden or disabled
  element.
- `util.JUnitMultiThreadedRunner` and its two companion classes are removed;
  `AbstractH2TestForJUnit4` is kept.
- `SailLoad` is new ([Load Testing](#load-testing)), with the `sail.load.*`
  settings. The `sail` profile leaves out ITs tagged `performance`.

**Script and call steps.** `executeAsync`, `waitFor`, `testScript` and `call`
are new, and `execute` takes `variable` ([Scripts and calls](#scripts-and-calls)).
Existing scripts are unchanged, but code outside the language is affected:

- **Breaking:** `Executor` has 4 new abstract methods: `executeExecuteAsync`,
  `executeWaitFor`, `executeTestScript` and `executeCall`. An executor outside
  Skyve must implement them, even if only to fail or to emit a comment.
  Executors that extend skyve-ext `WebDriverExecutor` inherit comment-emitting
  implementations.
- `execute` bodies now run inside a function wrapper with one argument, `sail`.
  This is transparent for existing scripts.
- An empty `<execute/>` now fails with a `MetaDataException`.
- `RunState.variables()` is now public.
- `InterpretedWebDriverExecutor.getDriver()` is new. It gives a `SailCall` the
  `WebDriver`. `getSelenide()` gives it the leg's Selenide.
- The `<call/>` example is `org.skyve.sail.EchoCall` (it was
  `sail.kitchenSink.EchoCall`), so an app that has `skyve-sail` has it.
- `PrimeFacesSelenide.runScript(String)` is now `runScript(Runnable)`: it runs
  the step (an `execute`, `executeAsync` or `call`), then waits for any
  request or page load the step started.
- An app's own `Executor` implementation fails to compile against the new
  `Executor` until it implements these changes.
- The XSD's `execute` is now a complex type with simple content, to carry
  `variable`. Documents that validated before still validate.

**Remember me and signed out.** `<login>` has a new optional `remember`
([Remember me and signed out](#remember-me-and-signed-out)). Scripts that do not
use it are unchanged, with one behaviour change: a script that passed while the
browser was signed out now fails. The navigate steps fail on the sign in page,
and `<testSuccess/>` fails on it unless it follows a `<logout/>` or a `<login/>`.
Skyve's own scripts do not rely on it. The harness has
`Selenide.login(customer, user, password, remember)` and `isLoginPage()`,
`PrimeFacesSelenium.login(customer, user, password, remember)` and the
executors' checks. `SmartClientSelenide` overrides the four-argument
`login`, not the three-argument one that calls it, so a subclass that overrode
the three-argument `login` must override the four-argument one.

**Fixes found by load runs and generation.** These change behaviour outside
SAIL:

- `StateUtil.getSessions(userId)` now returns a read-only view, a snapshot
  that later sign-ins and sign-outs do not change. Copy it before changing it.
  Simultaneous sign-ins of one user now each keep their session.
- On first use, a document number sequence now starts after the highest value
  the numbered field already holds (for a text field, the highest numeric
  suffix after the prefix, so `INV10` beats `INV9`), not at 1. Deleting a
  `DocumentNumber` row restarts its sequence after that maximum. Increments
  use `BigInteger`, so sequences past 2,147,483,647 work. Concurrent first
  uses of a sequence no longer create duplicate numbers, at READ COMMITTED.
- Skyve's unique constraints and document numbers need the READ COMMITTED
  isolation level. Startup now logs a WARN when the datasource's connections
  use another level, and `SQLServer2016HibernateContentPersistence` (the
  `persistenceClass` setting), which switches to SQL Server's SNAPSHOT level,
  warns when it is first used. See the datasource step in the
  [README](../README.md).
- The Control Panel's SAIL generation leaves out steps the user cannot have
  and comments out steps conditions may hide
  ([What generation leaves out](#what-generation-leaves-out)), so the menu
  SAIL of module admin no longer names hidden actions.
- Skyve's own SAIL tests were reorganised. The PF and SC admin suites are one
  suite, `sail/admin/admin.suite.xml`, whose members moved from
  `sail/admin/pf/suite/` and `sail/admin/sc/suite/` to `sail/admin/pf/` and
  `sail/admin/sc/`, with the bracket files in `sail/admin/`;
  `admin-phone-smoke.xml` is `pf/10-phone-smoke.xml`. `pf-admin-sail.xml`,
  `sc-admin-sail.xml`, `PrimeFacesAdminSailIT`, `SmartClientAdminSailIT`,
  `PrimeFacesAdminSuiteSailIT`, `SmartClientAdminSuiteSailIT`,
  `PrimeFacesAdminPhoneSailIT` and the legacy classes and scripts in
  `sail/admin/pf` (the generated admin menu test, the test preparation, the
  consolidated test and the two performance ITs) are gone. The kitchen sink
  conformance scripts no longer state a `testStrategy`: the kitchen sink suite's
  default applies.

**Browser control and standard calls.** `org.skyve.sail.browser` and `org.skyve.sail.call` are new
([Browser control and standard calls](#browser-control-and-standard-calls)); the
SAIL XML is unchanged. Four behaviours change for existing tests:

- A `<call>` that throws a `TestAbortedException` is now **skipped**, not failed. Before,
  `InterpretedWebDriverExecutor` wrapped it into an `IllegalStateException` and a `SailFailure`, and
  `SailScenario` into an `AssertionError`. Now `executeCall` and `runSteps` rethrow it as it is, under every
  strategy, so no later step runs; `SailScenario.run` throws a `TestAbortedException`
  (`SAIL scenario: <automation> skipped: ...`); and `SailSuite` counts the member as skipped, and throws one from
  `run()` when no member failed. Under Verify, failures recorded before the skip win: the test fails with them and
  its message names the skip. A call that threw `TestAbortedException` to stop a test must now expect a skip where it
  reported a failure.
- Device profiles go in `<sail.profiles>/<run token>-<pid>/<profile>` (the pid is the JVM's), and each run folder holds
  a marker file, `.sail-run`. A passed run's folder is deleted when the run ends, and marked run folders older than
  `sail.profiles.keepHours` (12) are swept; nothing without the marker is ever swept. Set `sail.profiles.keep=all` to
  keep them. A failed (or skipped) run's folders are kept and named in the output.
- Chrome and Edge start with `--disable-component-update` and
  `--disable-features=OptimizationGuideModelDownloading,...`, so Chrome downloads no components or models: measured on
  Chrome 158 (W0), a profile fell from 151 MB to 12 MB. Edge gets the same flags but wasn't measured. Tests don't
  depend on those downloads. A configuration's own `--disable-features` argument is merged with the built-in one.
- `SailScenario` has a plain `close()` (it is not `AutoCloseable`). A test that builds its own scenario and calls
  `shareRunAcrossCalls()` must close it (in a `finally`), or its profile folders wait for the sweep. Calling
  `shareRunAcrossCalls()` again ends the run shared so far. Tests that extend `AbstractInterpretedSailScenario` change
  nothing: its `@AfterAll`, now `closeScenariosAndReleaseServer()` (it was `releaseServer()`), closes their scenarios.
- New `SailSettings` keys: `sail.profiles`, `sail.profiles.keep` and `sail.profiles.keepHours`.

## Troubleshooting

| Symptom | Cause and fix |
|---|---|
| `No SAIL base URL: set -Dsail.baseUrl=...` | Name the disposable server, with `-Dsail.baseUrl`, `SAIL_BASE_URL`, the test's code or the properties file; there is no default |
| `Invalid SAIL setting: sail.<key>=<value> (<source>): ...` | Fix the value where the source says; the message lists the valid values ([Settings](#settings)) |
| `The SAIL properties file ... has keys that are not SAIL settings` | A misspelt key in the file |
| An option seems to have no effect | Check the `SAIL settings:` line: a misspelt `-D` or `SAIL_*` name is listed as ignored; a higher level may set the value; and a blank value cannot clear one set lower down |
| SAIL tests run against an unexpected server | `~/.skyve/sail.properties` names one; `sail.properties`/`SAIL_PROPERTIES` may name another file |
| `... chooses no member of SAIL suite ...` | `sail.suite.only` matches no member's file or file name; the message lists the members |
| A suite member is `skipped: requires ..., which failed` | Fix the member it names; the suite summary lists every skip |
| `... runs with its scripts' own test strategies: unset sail.testStrategy` | `PrimeFacesSailTestStrategyIT`, or a suite on the deprecated builder, refuses an override: unset it where the message says |
| `SailRunIT` is skipped | Set `-Dsail.run` (or `SAIL_RUN`) to the suites and scripts to run |
| `... is neither a file nor a resource on the test classpath` | A `sail.run` entry was not found: give a file's full path (a relative one is taken from `skyve-war`) |
| The test prints a lock file's name and waits | Another SAIL test is using the server ([One test per server](#one-test-per-server)) |
| `ClassNotFoundException: com.sun.faces.util.Util` | Add `skyve-sail` at test scope, and check any Mojarra pin is not older ([Dependencies](#dependencies)) |
| `org/skyve/sail/smartclient-sail.js` is not on the test classpath | Add `skyve-sail` at test scope ([The harness](#the-harness)) |
| Every sign in fails on a new server | The content add-in is missing from `<content directory>/addins/` |
| `admin`'s first sign in goes to the setup page | Set `environment.showSetup` to `false` |
| A PF step finds the wrong or no button | The views were built for another user, or the script's `uxui` is not what the server renders: [The test user](#the-test-user), [UX/UI and user agent](#uxui-and-user-agent) |
| `rowContaining` misses a row you can see | The row is past the first page, or the case differs: filter or sort first |
| A step fails only headed | The window lost the OS focus; the message says so |
| A failing test passes as a flake | Surefire reran it: `-Dsurefire.rerunFailingTestsCount=0` |
| A step "is not implemented yet" | The renderer has no gesture for it; see the op-code's PF and SC columns |

For any failure, `-Dsail.failureDir` saves a screenshot and the page source,
and `-Dsail.snapshotDir` and `-Dsail.videoDir` show the whole run;
`-Dsail.evidence=all` turns on all three in `target/sail`.
