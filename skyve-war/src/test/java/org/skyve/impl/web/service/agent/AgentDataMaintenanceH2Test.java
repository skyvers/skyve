package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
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
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.persistence.Persistence;
import org.skyve.util.Util;

import modules.admin.domain.DataMaintenance;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;

/**
 * Drives admin's Data Maintenance view as an agent of a DevOps user with a {@code write} token: the actions tagged
 * {@code @AgentPolicy(never)} that the view declares (Truncate, Truncate Audit Log) are refused as not for agents and
 * do not run, and Restore, tagged {@code human}, reached once a backup is selected in the Backups list grid, is held
 * for the person and does not run unless they confirm it (no test confirms it).
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDataMaintenanceH2Test extends AbstractSkyveTest {
	private static final String ADMIN = "admin";
	private static final String BACKUPS = "BackupsModel";
	private static final String RESTORE = "Restore";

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
	void restore() throws Exception {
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
		AgentAnswer truncate = client.call(AgentTools.ACTION, args(conversation, AgentTools.NAME_KEY, "Truncate", AgentTools.CONFIRMED_KEY, Boolean.TRUE));
		AgentAnswer truncateAuditLog = client.call(AgentTools.ACTION,
													args(conversation, AgentTools.NAME_KEY, "TruncateAuditLog", AgentTools.CONFIRMED_KEY, Boolean.TRUE));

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
	 * Restore is not offered until a backup is selected in the Backups list grid, which lists the backup file and
	 * refuses to select one it does not list (its model has no filter, so its pages are searched); once selected,
	 * Restore is listed with its policy and, confirmed by the agent, is held for the person: the agent is refused with
	 * the person's question, titled with the view, and nothing is restored or kept.
	 */
	@Test
	void restoreIsHeldForThePersonOnceABackupIsSelected() {
		Map<String, Object> opened = ok(client.open(open(ADMIN, DataMaintenance.DOCUMENT_NAME, null)));
		String conversation = c(opened);
		Map<String, Object> restoreArgs = args(conversation, AgentTools.NAME_KEY, RESTORE, AgentTools.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer unselected = client.call(AgentTools.ACTION, restoreArgs);
		AgentAnswer unlisted = client.call(AgentTools.SELECT, args(conversation, AgentTools.BINDING_KEY, BACKUPS,
																	AgentTools.ROW_KEY, "unlisted" + System.nanoTime() + ".zip"));
		Map<String, Object> selected = ok(client.call(AgentTools.SELECT, args(conversation, AgentTools.BINDING_KEY, BACKUPS, AgentTools.ROW_KEY, backup.getName())));
		AgentAnswer held = client.call(AgentTools.ACTION, restoreArgs);
		Map<String, Object> after = ok(client.observe(conversation));

		List<Map<String, Object>> rows = list(grid(opened, BACKUPS), AgentTools.ROWS_KEY);
		AgentConfirmation asked = Objects.requireNonNull(held.confirmation(), "the person is asked");
		assertAll(() -> assertTrue(rows.stream().anyMatch(row -> backup.getName().equals(row.get(Bean.DOCUMENT_ID))), rows.toString()),
					() -> assertRefused(unselected, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertRefused(unlisted, AgentRefusal.NOT_FOUND),
					() -> assertFalse(actions(opened).contains(RESTORE), actions(opened).toString()),
					() -> assertEquals("human", action(selected, RESTORE).get(AgentTools.POLICY_KEY)),
					() -> assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED),
					() -> assertTrue(asked.message().startsWith("Run Restore? Are you sure you want to restore"), asked.message()),
					() -> assertEquals(List.of(), list(after, AgentTools.MESSAGES_KEY), "no restore job commenced"));
	}

	/** Returns an observation's grid by name, which it must show. */
	private static Map<String, Object> grid(Map<String, Object> observation, String name) {
		for (Map<String, Object> grid : list(observation, AgentTools.GRIDS_KEY)) {
			if (name.equals(grid.get(AgentTools.NAME_KEY))) {
				return grid;
			}
		}
		throw new AssertionError(name + " is not in " + observation);
	}
}
