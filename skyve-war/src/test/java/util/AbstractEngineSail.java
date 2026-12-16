package util;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.impl.content.AbstractContentManager;
import org.skyve.impl.content.FileSystemContentManager;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.sail.execution.RunState;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.WebContainer;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Scenario;
import org.skyve.metadata.sail.language.Suite;
import org.skyve.metadata.sail.language.SuiteMember;
import org.skyve.metadata.sail.language.ViewRoles;
import org.skyve.metadata.user.Role;
import org.skyve.persistence.Persistence;
import org.skyve.sail.SailViewRoles;
import org.skyve.sail.engine.AgentEndpoint;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.SailEngineExecutor;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.Group.GroupExtension;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.UserRole;

/**
 * Base test class for running SAIL scripts through the agent engine on H2, with no browser and no server
 * ({@link SailEngineExecutor}). Each step becomes a call of the agent service's tools in this JVM, as the test's users;
 * {@link #engineResource(String)} answers what each step did (passed, failed, or not yet supported) and
 * {@link #sailResource(String)} fails the test as a browser run would.
 *
 * <p>The engine commits its own transactions, so the tables are truncated after each test. The scripts sign in as
 * users that the test makes first with {@link #user(String, String, String...)}. A run asks server-side questions as
 * the agent service asks them over MCP, on a request (a mock one here) with the request-based dialogs, so that a step's
 * {@code confirm} answers them; the tests' own dialogs, which answer every question with its positive button, are put
 * back after the run. A run stores the files its uploads attach in the file system content manager, under the test's
 * content directory, as a deployment stores them (the tests' own content manager stores nothing), and puts the tests'
 * one back after it.
 */
public abstract class AbstractEngineSail extends AbstractH2TestTruncate {
	private static final Logger LOGGER = LoggerFactory.getLogger(AbstractEngineSail.class);

	/** The roles the users sign in with, for the users registered. */
	private final SailViewRoles viewRoles = new SailViewRoles();
	/** The test strategy that replaces the scripts' own, or {@code null} for theirs. */
	private @Nullable TestStrategy testStrategy;

	/**
	 * What a run of a script through the engine did.
	 *
	 * @param steps what each step did, in the order the steps ran; never {@code null}
	 * @param failure the failure that ended the run, or {@code null} if every step passed
	 */
	public record EngineRun(@Nonnull List<EngineStepResult> steps, @Nullable AssertionError failure) {
		/**
		 * Returns the steps that had an outcome.
		 *
		 * @param outcome the outcome; never {@code null}
		 * @return the steps; never {@code null}
		 */
		public @Nonnull List<EngineStepResult> steps(@Nonnull EngineStepResult.Outcome outcome) {
			return steps.stream().filter(step -> step.outcome() == outcome).toList();
		}

		/**
		 * Returns each step's outcome, in the order the steps ran.
		 *
		 * @return the outcomes; never {@code null}
		 */
		public @Nonnull List<EngineStepResult.Outcome> outcomes() {
			return steps.stream().map(EngineStepResult::outcome).toList();
		}

		/**
		 * Returns the run as a table, one line per step.
		 *
		 * @return the table; never {@code null}
		 */
		public @Nonnull String table() {
			return EngineStepResult.table(steps);
		}
	}

	/**
	 * Wraps steps in a desktop automation of one interaction.
	 *
	 * @param strategy the automation's test strategy; never {@code null}
	 * @param steps the steps; never {@code null}
	 * @return the SAIL; never {@code null}
	 */
	protected static @Nonnull String automation(@Nonnull TestStrategy strategy, @Nonnull String... steps) {
		return "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"" + strategy +
				"\" xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Test\"><method>" +
				String.join("", steps) + "</method></interaction></automation>";
	}

	/**
	 * Wraps steps in an automation run under Verify, each in its own interaction, so a step that ends its interaction
	 * does not end the others.
	 *
	 * @param uxui the UX/UI the automation is for; never {@code null}
	 * @param each each interaction's steps; never {@code null}
	 * @return the SAIL; never {@code null}
	 */
	protected static @Nonnull String interactions(@Nonnull String uxui, @Nonnull String... each) {
		StringBuilder result = new StringBuilder("<automation uxui=\"").append(uxui).append("\" userAgentType=\"desktop\" testStrategy=\"").append(TestStrategy.Verify).append("\" xmlns=\"http://www.skyve.org/xml/sail\">");
		for (int i = 0; i < each.length; i++) {
			result.append("<interaction name=\"Test ").append(i).append("\"><method>").append(each[i]).append("</method></interaction>");
		}
		return result.append("</automation>").toString();
	}

	/**
	 * Signs a user in with exactly some roles, instead of the roles the database gives it.
	 *
	 * @param userName the user name as a script signs in with it; may contain {@code {run}}
	 * @param roleNames the roles: {@code module.Role}, or a customer role's name
	 */
	protected final void viewRoles(@Nonnull String userName, @Nonnull String... roleNames) {
		viewRoles.register(userName, roleNames);
	}

	/**
	 * Runs the scripts under a test strategy other than their own.
	 *
	 * @param strategy the strategy, or {@code null} for the scripts' own
	 */
	protected final void testStrategy(@Nullable TestStrategy strategy) {
		testStrategy = strategy;
	}

	/**
	 * Makes and commits an active user of the test's customer that signs in with a password, with some roles, or every
	 * role of every module (as Skyve's bootstrap user has) if none are given.
	 *
	 * @param userName the user name; never {@code null}
	 * @param password the password; never {@code null}
	 * @param roleNames the roles as {@code module.Role}; none for every role
	 * @return the committed user; never {@code null}
	 */
	protected static @Nonnull UserExtension user(@Nonnull String userName, @Nonnull String password, @Nonnull String... roleNames) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName(userName);
		user.setPassword(EXT.hashPassword(password));
		user.setPasswordHistory(null);
		user.setInactive(Boolean.FALSE);
		user.setDataGroup(null);
		// DataBuilder names groups with lorem text, and group names are unique: drop them
		List<GroupExtension> groups = user.getGroups();
		groups.clear();
		List<UserRole> roles = user.getRoles();
		roles.clear();
		for (String roleName : (roleNames.length == 0) ? everyRole() : List.of(roleNames)) {
			UserRole role = UserRole.newInstance();
			role.setRoleName(roleName);
			user.addRolesElement(role);
		}
		Persistence p = CORE.getPersistence();
		UserExtension result = p.save(user);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	/**
	 * Returns every role of every module of the test user's customer.
	 *
	 * @return the role names as {@code module.Role}; never {@code null}
	 */
	private static @Nonnull List<String> everyRole() {
		Customer customer = CORE.getUser().getCustomer();
		List<String> result = new ArrayList<>();
		for (Module module : customer.getModules()) {
			String moduleName = module.getName();
			for (Role role : module.getRoles()) {
				result.add(moduleName + '.' + role.getName());
			}
		}
		return result;
	}

	/**
	 * Runs the automation or scenario at a test classpath resource through the engine, and fails as a browser run would.
	 *
	 * @param resourceName the resource, such as {@code sail/kitchenSink/pf/pf-kitchensink-sail.xml}; never {@code null}
	 * @return what each step did; never {@code null}
	 * @throws AssertionError if a step failed
	 */
	protected final @Nonnull EngineRun sailResource(@Nonnull String resourceName) {
		EngineRun result = engineResource(resourceName);
		AssertionError failure = result.failure();
		if (failure != null) {
			throw failure;
		}
		return result;
	}

	/**
	 * Runs the automation or scenario at a test classpath resource through the engine, and answers what each step did.
	 *
	 * @param resourceName the resource; never {@code null}
	 * @return what each step did, and the failure if any; never {@code null}
	 * @throws IllegalArgumentException if the resource is missing or unreadable
	 */
	protected final @Nonnull EngineRun engineResource(@Nonnull String resourceName) {
		return engineString(resourceName, resource(resourceName));
	}

	/**
	 * Runs a member of a suite at a test classpath resource through the engine, as the suite runs it: with the roles the
	 * suite registers for its users, each automation under the test strategy the suite gives it
	 * ({@link Suite#getEffectiveTestStrategy}, Assert where it gives none, as the browser runner does) unless the test
	 * sets one and the member is not locked to its own, and the run's variables set first, as {@code -Dsail.var.*} sets
	 * them. The suite's set-ups and restore do not run.
	 *
	 * @param suiteResource the suite, such as {@code sail/kitchenSink/kitchensink.suite.xml}; never {@code null}
	 * @param memberFile the member's file, as the suite names it; never {@code null}
	 * @param variables the run's variables, by name; never {@code null}
	 * @return what each step did, and the failure if any; never {@code null}
	 * @throws IllegalArgumentException if the suite has no such member
	 */
	protected final @Nonnull EngineRun engineMember(@Nonnull String suiteResource, @Nonnull String memberFile, @Nonnull Map<String, String> variables) {
		RunState run = new RunState();
		for (Map.Entry<String, String> variable : variables.entrySet()) {
			run.putVariable(variable.getKey(), variable.getValue());
		}
		return engineMember(suiteResource, memberFile, new SailEngineExecutor(), run);
	}

	/**
	 * Runs a member of a suite through the engine as {@link #engineMember(String, String, Map)} does, with an executor
	 * and a run state of the test's own: an executor that reaches the engine through an endpoint the test records, and
	 * the run state whose token and variables the test reads afterwards.
	 *
	 * @param suiteResource the suite, such as {@code sail/kitchenSink/kitchensink.suite.xml}; never {@code null}
	 * @param memberFile the member's file, as the suite names it; never {@code null}
	 * @param executor the executor; never {@code null}
	 * @param run the run's state, its variables set; never {@code null}
	 * @return what each step did, and the failure if any; never {@code null}
	 * @throws IllegalArgumentException if the suite has no such member
	 */
	protected final @Nonnull EngineRun engineMember(@Nonnull String suiteResource,
													@Nonnull String memberFile,
													@Nonnull SailEngineExecutor executor,
													@Nonnull RunState run) {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString(resource(suiteResource), suiteResource);
		SuiteMember member = suite.getMember(memberFile);
		if (member == null) {
			throw new IllegalArgumentException("SAIL suite " + suiteResource + " has no member " + memberFile);
		}
		for (ViewRoles user : suite.getViewRoles()) {
			viewRoles.register(user.getUser(), user.getRoles().toArray(String[]::new));
		}
		String memberResource = suiteResource.substring(0, suiteResource.lastIndexOf('/') + 1) + memberFile;
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(resource(memberResource));
		return run(memberResource, scenario, executor, run, new SuiteRun(suite, member));
	}

	/**
	 * The suite a member runs in, which gives its automations' test strategies.
	 *
	 * @param suite the suite; never {@code null}
	 * @param member the member; never {@code null}
	 */
	private record SuiteRun(@Nonnull Suite suite, @Nonnull SuiteMember member) {}

	/**
	 * Returns the test strategy an automation runs under: the test's, unless the automation is of a suite member locked
	 * to its own; else the suite's for a member ({@link Suite#getEffectiveTestStrategy}), or the scenario's.
	 *
	 * @param scenario the scenario; never {@code null}
	 * @param automation the automation; never {@code null}
	 * @param suiteRun the suite and member, or {@code null} for a script run on its own
	 * @return the strategy, or {@code null} for the automation's own (Assert if it states none)
	 */
	private @Nullable TestStrategy strategyOf(@Nonnull Scenario scenario, @Nonnull Automation automation, @Nullable SuiteRun suiteRun) {
		if (suiteRun == null) {
			TestStrategy result = testStrategy;
			return (result == null) ? scenario.getEffectiveTestStrategy(automation) : result;
		}
		Suite suite = suiteRun.suite();
		SuiteMember member = suiteRun.member();
		TestStrategy result = suite.isTestStrategyLocked(member) ? null : testStrategy;
		return (result == null) ? suite.getEffectiveTestStrategy(member, scenario, automation) : result;
	}

	/**
	 * Reads a test classpath resource as UTF-8.
	 *
	 * @param resourceName the resource; never {@code null}
	 * @return its text; never {@code null}
	 * @throws IllegalArgumentException if the resource is missing or unreadable
	 */
	private static @Nonnull String resource(@Nonnull String resourceName) {
		try (InputStream stream = Thread.currentThread().getContextClassLoader().getResourceAsStream(resourceName)) {
			if (stream == null) {
				throw new IllegalArgumentException("SAIL resource " + resourceName + " is not on the test classpath");
			}
			return new String(stream.readAllBytes(), StandardCharsets.UTF_8);
		}
		catch (IOException e) {
			throw new IllegalArgumentException("Could not read resource " + resourceName, e);
		}
	}

	/**
	 * Runs an automation or scenario through the engine, and answers what each step did. The automations of a scenario
	 * share their {@code {run}} token and variables; the first that fails ends the run. The files their uploads attach
	 * are stored in the file system content manager for the run.
	 *
	 * @param name names the script in the log; never {@code null}
	 * @param sail the XML; never {@code null}
	 * @return what each step did, and the failure if any; never {@code null}
	 */
	protected final @Nonnull EngineRun engineString(@Nonnull String name, @Nonnull String sail) {
		return run(name, sail, new SailEngineExecutor());
	}

	/**
	 * Runs an automation or scenario through the engine reached through an endpoint, as
	 * {@link #engineString(String, String)} runs it in this JVM, and answers what each step did.
	 *
	 * @param name names the script in the log; never {@code null}
	 * @param sail the XML; never {@code null}
	 * @param endpoint how the executor reaches the engine; never {@code null}
	 * @return what each step did, and the failure if any; never {@code null}
	 */
	protected final @Nonnull EngineRun engineString(@Nonnull String name, @Nonnull String sail, @Nonnull AgentEndpoint endpoint) {
		return run(name, sail, new SailEngineExecutor(endpoint));
	}

	/**
	 * Runs an automation or scenario with an executor (see {@link #engineString(String, String)}).
	 *
	 * @param name names the script in the log; never {@code null}
	 * @param sail the XML; never {@code null}
	 * @param executor the executor; never {@code null}
	 * @return what each step did, and the failure if any; never {@code null}
	 */
	private @Nonnull EngineRun run(@Nonnull String name, @Nonnull String sail, @Nonnull SailEngineExecutor executor) {
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(sail);
		return run(name, scenario, executor, new RunState(), null);
	}

	/**
	 * Runs a scenario's automations with an executor, each under its strategy ({@link #strategyOf}); the first that
	 * fails ends the run. The files their uploads attach are stored in the file system content manager for the run.
	 *
	 * @param name names the script in the log; never {@code null}
	 * @param scenario the scenario; never {@code null}
	 * @param executor the executor; never {@code null}
	 * @param run the run's token and variables, which the automations share; never {@code null}
	 * @param suiteRun the suite and member the scenario is, or {@code null} for a script run on its own
	 * @return what each step did, and the failure if any; never {@code null}
	 */
	private @Nonnull EngineRun run(@Nonnull String name,
									@Nonnull Scenario scenario,
									@Nonnull SailEngineExecutor executor,
									@Nonnull RunState run,
									@Nullable SuiteRun suiteRun) {
		executor.useViewRoles(viewRoles);
		executor.shareRun(run);
		AssertionError failure = null;
		Class<? extends AbstractContentManager> contentManager = AbstractContentManager.IMPLEMENTATION_CLASS;
		boolean fileStorage = UtilImpl.CONTENT_FILE_STORAGE;
		AbstractContentManager.IMPLEMENTATION_CLASS = FileSystemContentManager.class;
		UtilImpl.CONTENT_FILE_STORAGE = true;
		DialogsStaticSingleton.setDefault();
		WebContainer.setHttpServletRequestResponse(new MockHttpServletRequest("POST", "/mcp"), new MockHttpServletResponse());
		try {
			for (Automation automation : scenario.getAutomations()) {
				executor.useTestStrategy(strategyOf(scenario, automation, suiteRun));
				try {
					automation.execute(executor);
				}
				catch (AssertionError e) {
					failure = e;
					break;
				}
			}
		}
		finally {
			WebContainer.clear();
			DialogsStaticSingleton.set(new TestDialogs());
			AbstractContentManager.IMPLEMENTATION_CLASS = contentManager;
			UtilImpl.CONTENT_FILE_STORAGE = fileStorage;
		}
		EngineRun result = new EngineRun(executor.getResults(), failure);
		LOGGER.info("SAIL engine run of {}:\n{}", name, result.table());
		return result;
	}

	/**
	 * Returns the steps of a run that had an outcome, described as the table describes them, for assertions.
	 *
	 * @param run the run; never {@code null}
	 * @param outcome the outcome; never {@code null}
	 * @return the steps' op-codes, in order; never {@code null}
	 */
	protected static @Nonnull List<String> opCodes(@Nonnull EngineRun run, @Nonnull EngineStepResult.Outcome outcome) {
		return run.steps(Objects.requireNonNull(outcome)).stream().map(EngineStepResult::opCode).toList();
	}
}
