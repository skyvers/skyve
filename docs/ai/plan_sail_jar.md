# Plan: ship the SAIL harness as a jar

Status: implemented on branch `sail-jar`, 2026-12-08. Every decision (D1–D9) is settled.

## Goal

Put the SAIL harness engine in a new Maven module, `skyve-sail`, under the package `org.skyve.sail`. Skyve and
downstream apps take it as one test-scope dependency, and it brings every other test dependency the harness and the
test bases need. The engine stops being source that `skyve:assemble` copies into every app. The test bases in
`util` stay as assembled source, so a project can still customise them.

## Why

- **Fixes arrive with the Skyve version.** Today an app runs whatever harness it was last assembled with, which
  can be older than the Skyve it tests.
- **One dependency instead of a hand-kept list.** Selenide, Mojarra, Weld and the rest come in transitively,
  instead of each app keeping the list in `docs/sail.md` ("Dependencies") by hand. That also removes the
  `ClassNotFoundException: com.sun.faces.util.Util` trap.
- **Apps stop carrying ~31k lines that are not theirs.** That code currently counts in each app's Sonar results,
  coverage, Eclipse warnings and diffs.
- **"Do not edit the harness in an app" becomes impossible to break** rather than a rule in the docs.

## How it works today

- The SAIL language, the executors and the recorder are already main code in `skyve-core`, `skyve-ext` and
  `skyve-web`. They do not move.
- The harness is test source in `skyve-war/src/test/java/util/**` and `skyve-war/src/test/resources/util/**`.
  `MavenSkyveProject.copySkyveTestFiles` and `copySkyveTestResourceFiles` (skyve-ext) copy everything under
  `util` into an app. `clearBeforeAssemble` first deletes every file under the app's own `util` folders.
- After copying, assemble replaces `bizhub` with the app's customer in `util/InternalBaseH2Test.java`.
- Skyve's own tests of the harness are in `skyve-war/src/utilTest/**`, which assemble does not copy
  (commit a878efc8e0).
- `skyve-war/src/test/java/sail/HarnessSelfContainedTest` fails if the harness refers to anything that assemble
  does not copy.

What `util.sail` depends on, as checked on 2026-12-08:

- Skyve: 143 imports from `skyve-core`, 15 from `skyve-web`, 1 from `skyve-ext`, and none from skyve-war's main
  code or `modules.*`.
- Others: Selenium, Selenide, JUnit Jupiter, opentest4j, PrimeFaces components, `jakarta.faces.component`, and
  commons.
- Nothing in `util.sail` refers to a class directly in `util`. The one hit is an error message string in
  `SailLoad` that names `AbstractH2Test`.
- Its resources (`smartclient-sail.js`, `media/*`) are loaded from the classpath, never from a `src/` path, so
  they work unchanged from inside a jar.
- The customer is never needed at compile time. `SailUsers` reads it from the test user at runtime.

## Target shape

| What | Where after the change |
|---|---|
| `util/sail/**` (engine) | `skyve-sail/src/main/java/org/skyve/sail/**` (`org.skyve.sail`, `.browser`, `.call`) |
| `util/sail/**` resources (`smartclient-sail.js`, `media/`) | `skyve-sail/src/main/resources/org/skyve/sail/**` |
| `util/*.java`: `InternalBaseH2Test`, `AbstractH2Test*`, `AbstractDomainTest`, `AbstractActionTest`, `TestDialogs`, and the three SAIL bases | Stay in `skyve-war/src/test/java/util`, assembled as now, with imports changed to `org.skyve.sail` |
| Customer rewrite of `InternalBaseH2Test` | Unchanged |
| Harness unit tests that need no metadata, H2 or server | `skyve-sail/src/test/java/org/skyve/sail/**` |
| Harness tests that need skyve-war's metadata, H2 or a server (ITs) | `skyve-war/src/test/java/org/skyve/sail/**` |
| `AbstractInterpretedSailWorkflowTest` (tests a `util` base) | `skyve-war/src/test/java/sail/` |
| `skyve-war/src/utilTest` | Removed |

The dependency arrows: `skyve-sail` depends on `skyve-web` and `skyve-ext` and never on `skyve-war`.
`skyve-war` and each app depend on `skyve-sail` at test scope.

The harness tests that stay in skyve-war use package-private hooks. They keep working because they are in the
same package as the jar (`org.skyve.sail…`). On the plain classpath, the same package name loaded by the same
class loader is one runtime package, even when it is split between a jar and test classes.

## Decisions

All decisions are Mike's, 2026-12-08.

- **D1.** The SAIL bases stay as assembled source next to the H2 bases. Projects customise these files (they have
  in the past). The SAIL bases sit on `AbstractH2Test` and decide how the browser user is built, and several of
  their methods are `final`, so a project's changes have to be made in the copy itself.
- **D2.** The customer rewrite stays as it is. The jar never needs to know the customer.
- **D3.** The module and artifact are `skyve-sail` (groupId `org.skyve`, same version as Skyve).
- **D4.** The harness package is `org.skyve.sail`, with `org.skyve.sail.browser` and `org.skyve.sail.call`. It
  is API that apps call, so it does not go under `org.skyve.impl`. The `util` bases keep their `util` package.
  Old `util.sail.…` class names in scripts get no special handling: a `<call>` naming one fails like any call
  whose class cannot be loaded. Few scripts use them, because Skyve 10 is not yet released.
- **D5.** Assemble does not touch an app's pom; Foundry looks after app poms. `skyve-sail` brings, transitively,
  every test dependency that the harness and the `util` bases need (S1), so an app adds `skyve-sail` alone.
- **D6.** No special handling for a template project (`copyFromProject`) that still holds `util/sail`. Only a few
  projects are affected, and they are migrated by hand.
- **D7.** The harness tests are split as in the table above. `skyve-war/src/utilTest` is removed.
  `AbstractInterpretedSailWorkflowTest` moves to the `sail` package. The members it uses,
  `AbstractInterpretedSailWorkflow.WORKFLOWS` and `closeWorkflowsAndReleaseServer()`, become `protected` so that
  it can reach them through a small nested subclass.
- **D8.** Sonar analyses the harness as main code. Fix what that turns up, or suppress it with a reason.
- **D9.** The Javadoc standards (`docs/ai/javadoc-standards.md`) apply to the public types and methods that apps
  call. Gaps in the rest are filled as each class is touched.

## Steps

### S1. Create the module

- Add `skyve-sail` to the root `pom.xml` `<modules>` after `skyve-web` and before `skyve-war`. Also add it to the
  dependencies of `skyve-coverage`.
- Its pom declares at compile scope (the same pattern as `spring-boot-starter-test`), so that each reaches
  consumers at test scope:
  - `skyve-web` and `skyve-ext`;
  - Selenide;
  - `org.glassfish:jakarta.faces` (Mojarra);
  - `junit-jupiter-engine`;
  - `weld-se-core`;
  - `org.eclipse.angus:jakarta.mail`;
  - `org.glassfish.expressly:expressly`;
  - `spring-test`.

  This is the full list in `docs/sail.md` "Dependencies" today. Recheck it against what skyve-war's SAIL ITs
  actually load, and add anything missing (an H2 driver, for example) rather than leaving it for apps to find.
- Versions come from the root `dependencyManagement`. Move Selenide's version (7.12.1, pinned in
  `skyve-war/pom.xml` today) there. Check that the published `skyve-sail` pom resolves every version through its
  parent, so that an app with no Skyve `dependencyManagement` still gets them.
- Copy the ECJ settings (`.settings/org.eclipse.jdt.core.prefs`) from `skyve-web`, so null analysis and the
  other Eclipse checks match the rest of Skyve. Check that VS Code picks up the new module.

### S2. Move and rename the engine

- `git mv` `skyve-war/src/test/java/util/sail/**` to `skyve-sail/src/main/java/org/skyve/sail/**`, and change
  `package` and the imports to `org.skyve.sail…`.
- `git mv` `skyve-war/src/test/resources/util/sail/**` to `skyve-sail/src/main/resources/org/skyve/sail/**`, and
  change the resource paths that load them (`SmartClientSelenide`, `SailMediaHtml` and any others).
  `skyve-war/src/test/resources/util` is then empty and is removed.
- Change everything else that names `util.sail`:
  - every `className="util.sail.…"` in Skyve's SAIL scripts and docs (157 to `util.sail.call`, 7 to `util.sail`);
  - the stack-frame filter in `InterpretedWebDriverExecutor` (`startsWith("util.sail.")`, line 703 before the
    move);
  - the Java that the Control Panel's `DownloadSAIL` generates (`import util.sail.…`), and its javadoc;
  - the javadoc in `SailCall`, `Workflow` and `Suite` (skyve-core);
  - the `SailLoad` message that names `AbstractH2Test`, if its wording mentions the package;
  - the imports in the `util` bases, and in Skyve's own SAIL test classes under `sail`.

  A final `grep -rn 'util\.sail' --include=*.java --include=*.xml --include=*.md --include=*.js` over the repo
  finds nothing outside generated or minified files.
- Make `skyve-sail` build, fixing anything that relied on test-only dependencies that skyve-war happened to have.

### S3. Split the harness tests and remove `utilTest`

- Move into `skyve-sail/src/test/java/org/skyve/sail/**` the tests that use no metadata, H2 or server. The
  candidates by a quick search are:
  - in the top package: CrossBrowserSelenium, DeviceProfile, PasswordPromptPreferences, PrimeFacesSelenium,
    PrimeFacesVueListGrid, RememberMe, SailLoadReport, SailMediaDescription, SailMediaScreencast, SailProfiles,
    SailRunNav, SailSettings, SailSuite, SailTestFiles, SailWorkflow, SelenideServerErrorPage, SelenideWindows
    and SmartClientInterpretedWebDriverExecutor;
  - in `browser`: ChromiumBrowserControl, RequestRule, SailBrowserControl and WebDriverBrowserControl;
  - in `call`: AbstractSailCall, BrowserCalls, DeviceCalls, RequestCalls, SailCallParameters, TabCalls and
    VueListGridCalls.

  Move the fixtures that only they use (from `src/utilTest/resources`) into `skyve-sail/src/test/resources`. Any
  test that turns out to need skyve-war goes to skyve-war instead. Do not add a metadata stub to `skyve-sail` just
  to keep it there.
- Move the rest into `skyve-war/src/test/java/org/skyve/sail/**`, with the fixtures they use. That covers
  InterpretedWebDriverExecutorTest, SailHarnessTest, SailMediaTest, SailViewRolesTest, SailLoadTest, and every
  `*SailIT` / `*IT`.
- Move `AbstractInterpretedSailWorkflowTest` to `skyve-war/src/test/java/sail/`. Make
  `AbstractInterpretedSailWorkflow.WORKFLOWS` and `closeWorkflowsAndReleaseServer()` `protected`, and have the
  test reach them through a nested subclass that is never instantiated.
- Remove `skyve-war/src/utilTest`, its source-root and resource configuration in `skyve-war/pom.xml`, and the
  `utilTest` rules in `HarnessSelfContainedTest`.

### S4. Rewire skyve-war

- Add `skyve-sail` as a test-scope dependency. Remove the test dependencies that now arrive through it, unless
  skyve-war's own tests need a different version or scope.
- Change `HarnessSelfContainedTest` (assembled `util` = only the bases):
  - the bases may use `org.skyve.sail` (from the jar) and Skyve's main code, but nothing else outside `util`, as
    now;
  - nothing in `skyve-sail` may refer to `util` or `modules.*`. A test in `skyve-sail` that scans its own source
    can check this, so that a customised base in an app can never be broken by the jar.

  Check that each rule fails when a forbidden reference is added on purpose.
- Run the unit tests and the `-Psail` ITs to check that skyve-war's SAIL suites still find their scripts, the
  helper JS and the media files on the classpath.

### S5. Assemble

- The main flow needs no change. The template's `util` holds only the bases, so only they are copied.
  `clearBeforeAssemble` lists the app's own `util` folders, so it deletes an app's old `util/sail/**` copies on
  the next assemble. Add a test in `MavenSkyveProject`'s tests for that migration.
- `copySkyveTestResourceFiles` already copes with a template that has no `util` resources folder. Check that it
  does, and that `clearBeforeAssemble` still removes an app's old `src/test/resources/util/sail/**`.

### S6. Build, release and quality

- `mvn deploy` publishes every reactor module, so `skyve-sail` is released with the rest of Skyve. Add a line to
  `release skyve to nexus.txt` so the release checklist confirms it appears in Nexus.
- Point local Sonar at the new module (D8), and run the full Eclipse analysis on it.
- Update `skyve-coverage` so the aggregate JaCoCo report includes `skyve-sail`.
- Fill Javadoc gaps on the public API (D9).

### S7. Documentation

- `docs/sail.md`:
  - rewrite "Adding SAIL to an Application", "The harness" and "Dependencies" to say: add `skyve-sail`, and the
    bases are assembled source you may customise;
  - change every `util.sail` class name to `org.skyve.sail`;
  - update the section on where tests of the harness go (no more `utilTest`);
  - update the notes near the standard calls and app calls about what assemble copies.
- `docs/ai/test-patterns.md` and `docs/ai/personas.md`: where harness code and its tests live now.
- `README.md` and `docs/server-side-action-availability.md`: check their mentions of `util/sail` or assemble.
- Release note: apps add `skyve-sail`, assemble again, change `util.sail` to `org.skyve.sail` in their own SAIL
  test classes and scripts, and can remove their own pins of the dependencies that `skyve-sail` now brings. Their
  `util/sail` copies are removed automatically. Any changes they made to the bases need to be merged back as usual.

### S8. Downstream migration and gate

- Apps (the release-gate suite): add the dependency, assemble, rename `util.sail` in its tests and scripts, then
  run the full Apps SAIL suite. It must be as green as it was before the change.
- basix: the same, and update the "test basix against uncommitted Skyve" recipe. Uncommitted harness changes now
  arrive as the `skyve-sail` jar, with the other Skyve jars, rather than as copied source.
- The few template projects (D6): migrate by hand. Remove `util/sail` and rename the imports in their bases.

## Verification

- `mvn -pl skyve-sail -am verify` builds, and its moved unit tests pass.
- skyve-war: unit tests and `-Psail` against a local server pass, and the evidence pages still render (`media/`
  loaded from the jar).
- `HarnessSelfContainedTest` and the `skyve-sail` self-scan pass, and fail when a forbidden reference is added on
  purpose.
- `grep` finds no `util.sail` outside generated or minified files.
- Assembling a sample app:
  - `src/test/java/util` has only the bases;
  - `src/test/java/util/sail` and `src/test/resources/util/sail` hold no files (assemble deletes files, not folders; Mike accepted the empty folders, 2026-12-08);
  - `InternalBaseH2Test` names the app's customer;
  - the app's SAIL tests run with only `skyve-sail` added to its pom, and none of the test dependencies listed
    in S1.
- The Apps SAIL suite is green.

## Risks

- **Main-code rules on old test code.** Sonar and ECJ will raise issues that test-code rules did not (D8). Budget
  a triage pass.
- **Version skew on the app's test classpath.** If an app keeps its own pin of a dependency that `skyve-sail`
  brings, Maven picks the app's version (the nearest one wins). That is usually fine, but a stale Mojarra or Selenium
  pin can break the harness, so the release note tells apps to remove those pins.
- **Compile-scope test libraries.** JUnit, Weld and Selenide sit in `skyve-sail`'s compile scope. That is harmless
  in a test-only artifact, but anyone who wrongly adds `skyve-sail` at compile scope puts them in the war. The
  docs give the dependency with `<scope>test</scope>`.
