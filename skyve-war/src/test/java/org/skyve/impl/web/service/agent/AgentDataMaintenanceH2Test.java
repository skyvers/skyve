package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doCallRealMethod;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.action;
import static org.skyve.impl.web.service.agent.AgentConversationClient.actions;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.io.File;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.persistence.Persistence;
import org.skyve.util.Util;

import modules.admin.DataMaintenance.actions.Restore;
import modules.admin.domain.DataMaintenance;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;

/**
 * Drives admin's Data Maintenance view as an agent of a DevOps user with a {@code write} token: the actions tagged
 * {@code never} that the view declares (Truncate, Truncate Audit Log) are refused as not for agents and
 * do not run, and Restore, tagged {@code human}, reached once a backup is selected in the Backups list grid, is held
 * for the person and does not run unless they confirm it (no test confirms it). The Backups list grid's model has no
 * filter: a filtered page is refused, and a selected row is searched for in its first rows only.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDataMaintenanceH2Test extends AbstractSkyveTest {
	private static final String ADMIN = "admin";
	private static final String BACKUPS = "BackupsModel";
	private static final String RESTORE = "Restore";
	/** How many rows of a list with no filter are searched for a row (ConversationEngine.MAX_SCAN_ROWS). */
	private static final int SCAN_CAP = 10_000;

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;
	private File backup;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the view, makes a client for an agent of a DevOps user, and puts an empty backup file in the customer's
	 * backup directory for the Backups list grid to list.
	 */
	@BeforeEach
	void agentSession() throws Exception {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, AgentFixtures.agentUser(AGENT_USER, "admin.DevOps"));
		File directory = new File(Util.getBackupDirectory() + "backup_" + c.getName());
		Files.createDirectories(directory.toPath());
		backup = new File(directory, "agent" + System.nanoTime() + ".zip");
		Files.write(backup.toPath(), new byte[0]);
	}

	/**
	 * Removes the backup file, and restores access control, the customer's agent roles and the test user on the
	 * persistence.
	 */
	@AfterEach
	void endAgentSession() throws Exception {
		Files.deleteIfExists(backup.toPath());
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Truncate and Truncate Audit Log, which the view declares but shows on no button of the generic view, are refused
	 * as not for agents rather than as not offered, and the data they would truncate is still there; neither is listed
	 * in the observation.
	 */
	@Test
	void theNeverActionsAreRefusedAndDoNotRun() {
		String kept = category("Kept " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		Map<String, Object> observed = ok(client.open(open(ADMIN, DataMaintenance.DOCUMENT_NAME, null)));
		String conversation = c(observed);
		AgentAnswer truncate = client.call(AgentToolNames.ACTION, args(conversation, AgentToolNames.NAME_KEY, "Truncate", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		AgentAnswer truncateAuditLog = client.call(AgentToolNames.ACTION,
													args(conversation, AgentToolNames.NAME_KEY, "TruncateAuditLog", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));

		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		AgentFixtureCategory stored = persistence.retrieve(AgentFixtureCategory.MODULE_NAME, AgentFixtureCategory.DOCUMENT_NAME, kept);
		assertAll(() -> assertRefused(truncate, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(truncateAuditLog, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertTrue(Objects.requireNonNull(truncate.message()).contains("Truncate"), truncate.message()),
					() -> assertFalse(actions(observed).contains("Truncate"), actions(observed).toString()),
					() -> assertNotNull(stored, "not truncated"));
	}

	/**
	 * Restore is listed disabled, and refused {@code disabled}, until a backup is selected in the Backups list grid, which
	 * lists the backup file and refuses to select one it does not list (its model has no filter, so its pages are
	 * searched); once selected, Restore is listed enabled with its policy and, confirmed by the agent, is held for the
	 * person: the agent is refused with the person's question, titled with the view, and Restore (a Mockito mock here,
	 * with Restore's own policy) never runs.
	 */
	@Test
	void restoreIsHeldForThePersonOnceABackupIsSelected() {
		String backupName = backup.getName();
		ProvidedRepository repository = AgentFixtures.spyRepository();
		try {
			Restore restore = mock(Restore.class);
			doCallRealMethod().when(restore).getAgentPolicy(); // its policy as Restore declares it
			AgentFixtures.substituteAction(DataMaintenance.DOCUMENT_NAME, RESTORE, restore);
			Map<String, Object> opened = ok(client.open(open(ADMIN, DataMaintenance.DOCUMENT_NAME, null)));
			String conversation = c(opened);
			Map<String, Object> restoreArgs = args(conversation, AgentToolNames.NAME_KEY, RESTORE, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
			AgentAnswer unselected = client.call(AgentToolNames.ACTION, restoreArgs);
			AgentAnswer unlisted = client.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, BACKUPS,
																		AgentToolNames.ROW_KEY, "unlisted" + System.nanoTime() + ".zip"));
			Map<String, Object> selected = ok(client.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, BACKUPS, AgentToolNames.ROW_KEY, backupName)));
			AgentAnswer held = client.call(AgentToolNames.ACTION, restoreArgs);

			List<Map<String, Object>> rows = list(grid(opened, BACKUPS), AgentToolNames.ROWS_KEY);
			AgentConfirmation asked = Objects.requireNonNull(held.confirmation(), "the person is asked");
			assertAll(() -> assertTrue(rows.stream().anyMatch(row -> backupName.equals(row.get(Bean.DOCUMENT_ID))), rows.toString()),
						() -> assertRefused(unselected, Refusal.DISABLED.getCode()),
						() -> assertRefused(unlisted, AgentRefusal.NOT_FOUND),
						() -> assertEquals(Boolean.TRUE, action(opened, RESTORE).get(AgentToolNames.DISABLED_KEY), actions(opened).toString()),
						() -> assertEquals("human", action(selected, RESTORE).get(AgentToolNames.POLICY_KEY)),
						() -> assertFalse(action(selected, RESTORE).containsKey(AgentToolNames.DISABLED_KEY), "enabled once selected"),
						() -> assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED),
						() -> assertTrue(asked.message().startsWith("Run Restore? Are you sure you want to restore"), asked.message()),
						() -> verify(restore, never()).execute(any(), any()));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	/**
	 * The Backups list grid's model has no filter, so a rows call with a filter is refused as a bad request.
	 */
	@Test
	void aListWithNoFilterRefusesAFilteredPage() {
		String conversation = c(ok(client.open(open(ADMIN, DataMaintenance.DOCUMENT_NAME, null))));
		Map<String, Object> term = new LinkedHashMap<>();
		term.put(AgentToolNames.BINDING_KEY, "name");
		term.put(AgentToolNames.OP_KEY, "equals");
		term.put(AgentToolNames.VALUE_KEY, backup.getName());
		AgentAnswer filtered = client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, BACKUPS, AgentToolNames.FILTER_KEY, List.of(term)));

		assertAll(() -> assertRefused(filtered, AgentRefusal.BAD_REQUEST),
					() -> assertEquals("This list lists what it has and cannot be filtered", filtered.message()));
	}

	/**
	 * A list whose model has no filter is searched for a selected row a page at a time, up to its first
	 * {@value #SCAN_CAP} rows: with more backups than that, the newest is selected, and one listed after the cap (the
	 * oldest) is refused as not found, as the list is too long to search further.
	 */
	@Test
	void aSelectedRowIsSearchedForOnlyInTheFirstRowsOfAListWithNoFilter() throws Exception {
		File directory = backup.getParentFile();
		// older than any other backup, so these list last, by name descending
		long old = backup.lastModified() - 365L * 24L * 60L * 60L * 1000L;
		List<File> many = new ArrayList<>(SCAN_CAP + 1);
		try {
			for (int i = 0; i <= SCAN_CAP; i++) {
				File file = new File(directory, String.format("agent-cap-%05d.zip", Integer.valueOf(i)));
				Files.write(file.toPath(), new byte[0]);
				assertTrue(file.setLastModified(old), file.getName());
				many.add(file);
			}
			String conversation = c(ok(client.open(open(ADMIN, DataMaintenance.DOCUMENT_NAME, null))));
			Map<String, Object> newest = ok(client.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, BACKUPS, AgentToolNames.ROW_KEY, backup.getName())));
			AgentAnswer oldest = client.call(AgentToolNames.SELECT, args(c(newest), AgentToolNames.BINDING_KEY, BACKUPS, AgentToolNames.ROW_KEY, many.get(0).getName()));

			assertAll(() -> assertRefused(oldest, AgentRefusal.NOT_FOUND),
						() -> assertTrue(Objects.requireNonNull(oldest.message()).contains("too long to search further"), oldest.message()));
		}
		finally {
			for (File file : many) {
				Files.deleteIfExists(file.toPath());
			}
		}
	}

	/** Returns an observation's grid by name, which it must show. */
	private static Map<String, Object> grid(Map<String, Object> observation, String name) {
		for (Map<String, Object> grid : list(observation, AgentToolNames.GRIDS_KEY)) {
			if (name.equals(grid.get(AgentToolNames.NAME_KEY))) {
				return grid;
			}
		}
		throw new AssertionError(name + " is not in " + observation);
	}
}
