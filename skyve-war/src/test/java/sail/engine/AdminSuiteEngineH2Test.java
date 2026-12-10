package sail.engine;

import static sail.engine.KnownDifferences.assertKnown;
import static sail.engine.KnownDifferences.AFTER_AGENT_MENU;
import static sail.engine.KnownDifferences.AFTER_OUT_OF_SCOPE;
import static sail.engine.KnownDifferences.AFTER_SECRET;
import static sail.engine.KnownDifferences.AGENT_MENU;
import static sail.engine.KnownDifferences.NO_JOBS;
import static sail.engine.KnownDifferences.NO_OVERRIDE_CONFIGURATION;
import static sail.engine.KnownDifferences.OUT_UPLOAD_ACTION;
import static sail.engine.KnownDifferences.OUT_UPLOAD_ACTION_BY_ACTION;
import static sail.engine.KnownDifferences.SECRET;
import static sail.engine.KnownDifferences.TAB_SELECT_STATE;
import static sail.engine.KnownDifferences.TAB_STATE;

import java.util.Map;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.metadata.sail.language.Automation.TestStrategy;

import jakarta.annotation.Nonnull;
import sail.engine.KnownDifferences.Table;
import util.AbstractEngineSail;

/**
 * Runs admin suite members 02, 03, 08 and 11, PrimeFaces and SmartClient, through the agent engine on H2, under
 * Verify, and asserts what happens to every step against the member's table of known differences
 * (plan_agent_mcp_2.md, layer 1, P14; see {@link KnownDifferences} for the rules).
 * <p>
 * The members run under Verify, not their own Assert: they are unlocked, and the suite applies
 * {@code -Dsail.testStrategy=Verify} to them, so every difference is seen rather than the first.
 * <p>
 * How each gets its data: each member makes what it needs with names unique to the run and cleans up after itself, as
 * the suite was written; the H2 database starts from the bootstrap admin with every role and is thrown away after the
 * test, so the suite's backup, marker and restore bracket is not needed. The suite's view roles (the user 03 makes)
 * are registered from the suite. What H2 cannot give is named in the tables: no jobs run (11's Create Users and
 * Invite Users), there is no override configuration (11's Configuration save), and a sign in through the endpoint
 * writes no Sign In History.
 */
class AdminSuiteEngineH2Test extends AbstractEngineSail {
	/** The suite. */
	private static final String SUITE = "sail/admin/admin.suite.xml";
	/** The variables the suite's run gives its members. */
	private static final Map<String, String> VARIABLES = Map.of("password", "admin");

	/** The PrimeFaces 02 member's known differences. */
	private static final Table PF_02 = new Table()
			.opCode("tabSelect", TAB_SELECT_STATE)
			.opCode("testWidget", TAB_STATE)
			.opCode("upload", OUT_UPLOAD_ACTION)
			.after("action", AFTER_OUT_OF_SCOPE)
			.step(OUT_UPLOAD_ACTION_BY_ACTION,
					"Communications: create, every tab, safe actions, delete #22");

	/** The SmartClient 02 member's known differences. */
	private static final Table SC_02 = new Table()
			.opCode("tabSelect", TAB_SELECT_STATE)
			.opCode("testWidget", TAB_STATE);

	/** The PrimeFaces 03 member's known differences. */
	private static final Table PF_03 = new Table()
			.step(SECRET,
					"Users: make a user with the wizard #15")
			.step(AFTER_SECRET,
					"The new user signs in and changes their password #2",
					"Sign In History and Security Log show the sign ins #1",
					"Delete the user and the group #1",
					"Configuration: every tab (saved only in 98-destructive) #1",
					"Mail Log #1",
					"Data Groups: generated data, saved twice #2")
			.end("Configuration: every tab (saved only in 98-destructive) #1", 4)
			.end("Data Groups: generated data, saved twice #2", 5)
			.end("Delete the user and the group #1", 9)
			.end("Mail Log #1", 1)
			.end("Sign In History and Security Log show the sign ins #1", 6)
			.end("The new user signs in and changes their password #2", 24)
			.end("Users: make a user with the wizard #15", 16);

	/** The SmartClient 03 member's known differences. */
	private static final Table SC_03 = new Table()
			.step(SECRET,
					"Users: make a user with the wizard #15")
			.step(AFTER_SECRET,
					"The new user signs in and changes their password #2",
					"Sign In History and Security Log show the sign ins #1",
					"Delete the user and the group #1",
					"Configuration: every tab (saved only in 98-destructive) #1",
					"Mail Log #1",
					"Groups: generated data, with a role, saved twice #2",
					"Data Groups: generated data, saved twice #2")
			.end("Configuration: every tab (saved only in 98-destructive) #1", 4)
			.end("Data Groups: generated data, saved twice #2", 5)
			.end("Delete the user and the group #1", 9)
			.end("Groups: generated data, with a role, saved twice #2", 14)
			.end("Mail Log #1", 1)
			.end("Sign In History and Security Log show the sign ins #1", 5)
			.end("The new user signs in and changes their password #2", 27)
			.end("Users: make a user with the wizard #15", 16);

	/** The PrimeFaces 08 member's known differences. */
	private static final Table PF_08 = new Table()
			.step(AGENT_MENU,
					"Tags: tag A and tag B, loaded from a spreadsheet #2",
					"Tags: combine tag A with tag B (intersect, except, union), untag, clear #2",
					"Tags: TagAll tags every record of a document, Clear removes them #2",
					"Tags: copy tag B to a user, then delete the original (the copy keeps its records) #2",
					"Tags: a bulk document action deletes the tagged contacts #2",
					"Clean up: delete tags A and B and the last contact #2")
			.step(AFTER_AGENT_MENU,
					"Communications: a communication to tag B, count, results, batch files, zip and delete the batch #11")
			.end("Clean up: delete tags A and B and the last contact #2", 10)
			.end("Communications: a communication to tag B, count, results, batch files, zip and delete the batch #11", 37)
			.end("Tags: TagAll tags every record of a document, Clear removes them #2", 16)
			.end("Tags: a bulk document action deletes the tagged contacts #2", 13)
			.end("Tags: combine tag A with tag B (intersect, except, union), untag, clear #2", 55)
			.end("Tags: copy tag B to a user, then delete the original (the copy keeps its records) #2", 33)
			.end("Tags: tag A and tag B, loaded from a spreadsheet #2", 36);

	/** The SmartClient 08 member's known differences. */
	private static final Table SC_08 = new Table()
			.step(AGENT_MENU,
					"Tags: tag A and tag B, loaded from a spreadsheet #1",
					"Tags: combine tag A with tag B (intersect, except, union), untag, clear #1",
					"Tags: TagAll tags every record of a document, Clear removes them #1",
					"Tags: copy tag B to a user, then delete the original (the copy keeps its records) #1",
					"Tags: a bulk document action deletes the tagged contacts #1",
					"Clean up: delete tags A and B and the last contact #1",
					"Snapshots: two snapshots, reorder them, copy one to a user, delete them #2")
			.step(AFTER_AGENT_MENU,
					"Communications: a communication to tag B, count, results, batch files, zip and delete the batch #11")
			.end("Clean up: delete tags A and B and the last contact #1", 11)
			.end("Communications: a communication to tag B, count, results, batch files, zip and delete the batch #11", 37)
			.end("Snapshots: two snapshots, reorder them, copy one to a user, delete them #2", 53)
			.end("Tags: TagAll tags every record of a document, Clear removes them #1", 17)
			.end("Tags: a bulk document action deletes the tagged contacts #1", 14)
			.end("Tags: combine tag A with tag B (intersect, except, union), untag, clear #1", 56)
			.end("Tags: copy tag B to a user, then delete the original (the copy keeps its records) #1", 34)
			.end("Tags: tag A and tag B, loaded from a spreadsheet #1", 37);

	/** The PrimeFaces 11 member's known differences. */
	private static final Table PF_11 = new Table()
			.step(NO_JOBS,
					"Create Users: two users from two addresses, as a job #11",
					"Create Users: two users from two addresses, as a job #12",
					"The created users are in the Users list, with the group, home module and an expired password #3",
					"The created users are in the Users list, with the group, home module and an expired password #4",
					"The created users are in the Users list, with the group, home module and an expired password #5",
					"Invite Users: two users from two addresses, and the invitations are logged, not sent #13",
					"Invite Users: two users from two addresses, and the invitations are logged, not sent #14")
			.step(NO_OVERRIDE_CONFIGURATION,
					"Mail is only logged: turn on bogus send #6")
			.step(SECRET,
					"User wizard: Back, refusals, a generated user name and a generated password #16")
			.step(AFTER_SECRET,
					"GenerateUniqueUserName and GeneratePassword on the new user, who signs in with them #1",
					"Clean up: the users, their contacts and the group #4")
			.end("Clean up: the users, their contacts and the group #4", 29)
			.end("Create Users: two users from two addresses, as a job #12", 5)
			.end("GenerateUniqueUserName and GeneratePassword on the new user, who signs in with them #1", 24)
			.end("Invite Users: two users from two addresses, and the invitations are logged, not sent #14", 18)
			.end("Mail is only logged: turn on bogus send #6", 2)
			.end("The created users are in the Users list, with the group, home module and an expired password #5", 22)
			.end("User wizard: Back, refusals, a generated user name and a generated password #16", 13);

	/** The SmartClient 11 member's known differences. */
	private static final Table SC_11 = new Table()
			.step(NO_JOBS,
					"Create Users: two users from two addresses, as a job #11",
					"Create Users: two users from two addresses, as a job #12",
					"The created users are in the Users list, with the group, home module and an expired password #3",
					"The created users are in the Users list, with the group, home module and an expired password #4",
					"The created users are in the Users list, with the group, home module and an expired password #5",
					"Invite Users: two users from two addresses, and the invitations are logged, not sent #13",
					"Invite Users: two users from two addresses, and the invitations are logged, not sent #14")
			.step(NO_OVERRIDE_CONFIGURATION,
					"Mail is only logged: turn on bogus send #6")
			.step(SECRET,
					"User wizard: Back, refusals, a generated user name and a generated password #16")
			.step(AFTER_SECRET,
					"GenerateUniqueUserName and GeneratePassword on the new user, who signs in with them #1",
					"Clean up: the users, their contacts and the group #4")
			.end("Clean up: the users, their contacts and the group #4", 29)
			.end("Create Users: two users from two addresses, as a job #12", 5)
			.end("GenerateUniqueUserName and GeneratePassword on the new user, who signs in with them #1", 25)
			.end("Invite Users: two users from two addresses, and the invitations are logged, not sent #14", 18)
			.end("Mail is only logged: turn on bogus send #6", 2)
			.end("The created users are in the Users list, with the group, home module and an expired password #5", 24)
			.end("User wizard: Back, refusals, a generated user name and a generated password #16", 13);

	@BeforeEach
	void admin() {
		// the members sign in as admin, with every role, as the bootstrap user the browser suites use has
		user("admin", "admin");
		testStrategy(TestStrategy.Verify);
	}

	/**
	 * Asserts that a run of the PrimeFaces 02 member meets its known differences and counts: here, and through a
	 * deployed server's {@code /mcp} in parity layer 2 ({@link LayerOne}).
	 *
	 * @param run the run
	 */
	static void assertPrimeFacesContactsAndCommunications(@Nonnull EngineRun run) {
		assertKnown(run, PF_02, 75, 0, 5, 0, 2);
	}

	/**
	 * Asserts that a run of the SmartClient 02 member meets its known differences and counts: here, and through a
	 * deployed server's {@code /mcp} in parity layer 2 ({@link LayerOne}).
	 *
	 * @param run the run
	 */
	static void assertSmartClientContactsAndCommunications(@Nonnull EngineRun run) {
		assertKnown(run, SC_02, 77, 0, 3, 0, 0);
	}

	@Test
	void thePrimeFacesContactsAndCommunicationsMemberMeetsItsKnownDifferences() {
		assertPrimeFacesContactsAndCommunications(engineMember(SUITE, "pf/02-contacts-communications.xml", VARIABLES));
	}

	@Test
	void theSmartClientContactsAndCommunicationsMemberMeetsItsKnownDifferences() {
		assertSmartClientContactsAndCommunications(engineMember(SUITE, "sc/02-contacts-communications.xml", VARIABLES));
	}

	@Test
	void thePrimeFacesSecurityAdminMemberMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "pf/03-security-admin.xml", VARIABLES), PF_03, 43, 7, 0, 65, 0);
	}

	@Test
	void theSmartClientSecurityAdminMemberMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "sc/03-security-admin.xml", VARIABLES), SC_03, 45, 8, 0, 81, 0);
	}

	@Test
	void thePrimeFacesTagsAndCommunicationsMemberMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "pf/08-tags-communications.xml", VARIABLES), PF_08, 44, 7, 0, 200, 0);
	}

	@Test
	void theSmartClientTagsAndCommunicationsMemberMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "sc/08-tags-communications.xml", VARIABLES), SC_08, 43, 8, 0, 259, 0);
	}

	@Test
	void thePrimeFacesUserListMemberMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "pf/11-user-list.xml", VARIABLES), PF_11, 76, 11, 0, 113, 0);
	}

	@Test
	void theSmartClientUserListMemberMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "sc/11-user-list.xml", VARIABLES), SC_11, 77, 11, 0, 116, 0);
	}
}
