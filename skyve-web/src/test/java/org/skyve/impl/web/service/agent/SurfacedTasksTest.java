package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentTool;
import org.skyve.agent.AgentToolAnnotations;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskSurface;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;

/**
 * Tests what {@link SurfacedTasks} decides without a database: which names are a surfaced task's, the annotations of
 * each declared effect, that a surfaced task whose tool name is not valid fails the listing and the lookup loudly, and
 * that a tool whose task is gone is not found.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class SurfacedTasksTest {
	private ProvidedRepository originalRepository;

	@BeforeEach
	void keepTheRepository() {
		originalRepository = ProvidedRepositoryFactory.get();
	}

	@AfterEach
	void restoreTheRepository() {
		ProvidedRepositoryFactory.set(originalRepository);
	}

	/**
	 * A name is a surfaced task's exactly when it has {@value AgentToolNames#SURFACED_SEPARATOR}.
	 */
	@Test
	void aSurfacedNameHasTheSeparator() {
		assertAll(() -> assertTrue(SurfacedTasks.isSurfaced("kitchensink_SurfacedClaim")),
					() -> assertTrue(SurfacedTasks.isSurfaced("a_b_C")),
					() -> assertFalse(SurfacedTasks.isSurfaced("runTask")),
					() -> assertFalse(SurfacedTasks.isSurfaced("kitchensink.SurfacedClaim")));
	}

	/**
	 * Each declared effect has its annotations: {@code reads} is read-only and closed, stating no destructive or
	 * idempotent hint; {@code creates} destroys nothing; {@code updates} and {@code deletes} may destroy; and
	 * {@code external} may destroy and is open world. None is idempotent.
	 */
	@Test
	void eachEffectHasItsAnnotations() {
		assertAll(() -> assertEquals(new AgentToolAnnotations(Boolean.TRUE, null, null, Boolean.FALSE), SurfacedTasks.annotations(TaskEffect.reads)),
					() -> assertEquals(new AgentToolAnnotations(Boolean.FALSE, Boolean.FALSE, Boolean.FALSE, Boolean.FALSE),
										SurfacedTasks.annotations(TaskEffect.creates)),
					() -> assertEquals(new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE),
										SurfacedTasks.annotations(TaskEffect.updates)),
					() -> assertEquals(new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE),
										SurfacedTasks.annotations(TaskEffect.deletes)),
					() -> assertEquals(new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.TRUE),
										SurfacedTasks.annotations(TaskEffect.external)));
	}

	/**
	 * A surfaced task past the validator's name check whose tool name is not valid fails the listing and the lookup of
	 * every surfaced name loudly, naming the task and its tool: {@code b_C} of module {@code a}, whose underscore would
	 * make the name of {@code C} of module {@code a_b}, and {@code Bad$}, whose dollar MCP does not allow.
	 */
	@Test
	void aSurfacedTaskWhoseToolNameIsNotValidFailsLoudly() {
		ProvidedRepository repository = mock(ProvidedRepository.class);
		Customer customer = mock(Customer.class);
		Module ab = module(repository, customer, "a_b", "C");
		Module a = module(repository, customer, "a", "b_C");
		when(customer.getModules()).thenReturn(List.of(ab, a));
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		ProvidedRepositoryFactory.set(repository);

		IllegalStateException listing = assertThrows(IllegalStateException.class, () -> SurfacedTasks.tools(user));
		IllegalStateException lookup = assertThrows(IllegalStateException.class, () -> SurfacedTasks.tool(user, "a_b_C"));
		String message = listing.getMessage();

		Module bad = module(repository, customer, "kitchensink", "Bad$");
		when(customer.getModules()).thenReturn(List.of(bad));
		String dollar = assertThrows(IllegalStateException.class, () -> SurfacedTasks.tools(user)).getMessage();

		assertAll(() -> assertEquals("The surfaced task a.b_C makes the tool name a_b_C, which is not a valid MCP tool name: " +
										"its validation (surfaceName) was skipped", message),
					() -> assertEquals(message, lookup.getMessage()),
					() -> assertTrue(dollar.contains("kitchensink.Bad$ makes the tool name kitchensink_Bad$"), dollar));
	}

	/**
	 * The service's lookup of one name ({@link DefaultAgentService#tool}, what MCP's {@code tools/call} asks) reads no
	 * task file for a fixed tool's name, so a surfaced task whose tool name is not valid fails only the listing and the
	 * lookup of a surfaced name, not a fixed tool's call.
	 */
	@Test
	void aSurfacedTaskWhoseToolNameIsNotValidFailsOnlyTheSurfacedNames() {
		ProvidedRepository repository = mock(ProvidedRepository.class);
		Customer customer = mock(Customer.class);
		Module a = module(repository, customer, "a", "b_C");
		when(customer.getModules()).thenReturn(List.of(a));
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		ProvidedRepositoryFactory.set(repository);
		AgentPrincipal principal = new AgentPrincipal(user, "key", "agent test", Set.of(AgentScope.read, AgentScope.write));
		DefaultAgentService service = new DefaultAgentService();

		String observe = Optional.ofNullable(service.tool(principal, AgentToolNames.OBSERVE)).map(AgentTool::name).orElse(null);

		assertAll(() -> assertEquals(AgentToolNames.OBSERVE, observe),
					() -> assertThrows(IllegalStateException.class, () -> service.tool(principal, "a_b_C")),
					() -> assertThrows(IllegalStateException.class, () -> service.tools(principal)));
	}

	/**
	 * A surfaced tool whose task file is gone by the time it runs (a reload between the gate's lookup and the run) is
	 * refused {@value AgentRefusal#NOT_FOUND}, as a name no task makes, and nothing runs.
	 */
	@Test
	void aSurfacedToolWhoseTaskIsGoneIsNotFound() {
		Customer customer = mock(Customer.class);
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
		AgentPrincipal principal = new AgentPrincipal(user, "key", "agent test", Set.of(AgentScope.read, AgentScope.write));
		AgentTool tool = new AgentTool("kitchensink_Gone", "Gone", "Gone.", Map.of(), Map.of(), AgentScope.write, null);

		AgentRefusal refusal = assertThrows(AgentRefusal.class, () -> SurfacedTasks.run(principal, tool, Map.of()));

		assertAll(() -> assertEquals(AgentRefusal.NOT_FOUND, refusal.getCode()),
					() -> assertEquals("There is no tool kitchensink_Gone", refusal.getMessage()));
	}

	/**
	 * Makes a mock module with one surfaced task, known to the mock repository.
	 *
	 * @param repository the mock repository
	 * @param customer the mock customer
	 * @param moduleName the module's name
	 * @param taskName the task's name
	 * @return the module
	 */
	private static Module module(ProvidedRepository repository, Customer customer, String moduleName, String taskName) {
		Module result = mock(Module.class);
		when(result.getName()).thenReturn(moduleName);
		TaskMetaData task = new TaskMetaData();
		task.setName(taskName);
		task.setEffect(TaskEffect.creates);
		task.setSurface(TaskSurface.tool);
		task.setDescription("A surfaced task.");
		when(repository.getTaskNames(customer, result)).thenReturn(List.of(taskName));
		when(repository.getTask(customer, result, taskName)).thenReturn(task);
		return result;
	}
}
