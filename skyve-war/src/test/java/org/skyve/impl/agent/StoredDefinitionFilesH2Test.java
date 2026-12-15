package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.Enumeration;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipInputStream;
import java.util.zip.ZipOutputStream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.admin.DataMaintenance.DataSensitivity;
import org.skyve.impl.agent.StoredDefinitionFiles.Definition;
import org.skyve.impl.agent.StoredDefinitionStore.StoredRow;
import org.skyve.impl.backup.BackupJob;
import org.skyve.impl.backup.RestoreJob;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataMaintenance;
import modules.admin.domain.DataMaintenance.ContentRestoreOption;
import modules.admin.domain.DataMaintenance.RestorePreProcess;
import modules.admin.domain.Task;
import modules.admin.domain.UserRole;
import util.AbstractH2TestDispose;

/**
 * Tests the stored definitions as files ({@link StoredDefinitionFiles}), which admin's export writes and the Maven goal
 * {@code validateStoredDefinitions} reads, against rows committed to H2: a backup keeps a task's XML exactly, with its
 * new lines, quotes, commas and other scripts, whether redacted or not, and its restore puts it back (fact 7); a backup
 * taken before {@code ADM_Task} existed restores with no tasks; an export reads back from its zip and from the folder
 * it was unzipped into and validates; a task broken by a change of metadata fails the goal naming its file (checklist
 * item 13); and what the goal cannot validate is refused. The backups and restores commit, so each test disposes of
 * the database.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class StoredDefinitionFilesH2Test extends AbstractH2TestDispose {
	private static final String AGENT_USER = "admin.AgentUser";
	private static final String AGENT_ADMINISTRATOR = "admin.AgentAdministrator";
	private static final String DEV = "kitchensink.dev";
	private static final String KITCHEN_SINK = "kitchensink";
	private static final String NAME = "StoredClaim";
	private static final String FILE_TASK = "NewAgentFixture";
	private static final String TASK_TABLE = "ADM_Task";
	/** Steps that make, name and save a claim. */
	private static final String STEPS = "<new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"R-1\" /><save />";
	/**
	 * A description that a CSV file must quote: new lines, a tab, double and single quotes, commas, a back slash and
	 * other scripts.
	 */
	private static final String AWKWARD = "Makes a \"quoted\", claim,\n\tits 'reference' set; C:\\claims\\\nZoë — 東京 ✓, done.";

	private final List<File> backups = new ArrayList<>();
	private final List<Path> temporaries = new ArrayList<>();
	private User superUser;
	/** Alice's bizId, once she is made. */
	private String aliceId;

	/** Remembers the harness's super user. */
	@BeforeEach
	void rememberSuperUser() {
		superUser = CORE.getPersistence().getUser();
	}

	/** Deletes the backups and temporary files, and makes the super user the persistence user again. */
	@AfterEach
	void deleteFiles() throws IOException {
		for (File backup : backups) {
			Files.deleteIfExists(backup.toPath());
		}
		for (Path temporary : temporaries) {
			if (Files.exists(temporary)) {
				try (Stream<Path> paths = Files.walk(temporary)) {
					for (Path path : paths.sorted(Comparator.reverseOrder()).toList()) {
						Files.delete(path);
					}
				}
			}
		}
		AbstractPersistence.get().setUser(superUser);
	}

	/**
	 * A task whose XML has new lines, quotes, commas and other scripts, and an override whose XML is its file's, are
	 * read from a backup exactly as saved and validate; a redacted backup keeps them, as the XML is not sensitive; the
	 * restore puts them back exactly (fact 7).
	 */
	@Test
	void aBackupKeepsATasksXmlExactlyAndItsRestorePutsItBack() throws Exception {
		Task saved = savedTask(xml(AWKWARD, STEPS));
		String savedXml = saved.getXml();
		String savedId = saved.getBizId();
		Task overridden = override();
		String overriddenXml = overridden.getXml();
		Customer customer = superUser.getCustomer();

		File plain = backup(DataSensitivity.none);
		List<Definition> fromPlain = StoredDefinitionFiles.read(plain.toPath(), customer);
		List<Definition> fromRedacted = StoredDefinitionFiles.read(backup(DataSensitivity.personal).toPath(), customer);
		List<String> problems = StoredDefinitionFiles.validate(customer, fromPlain);
		List<String> redactedProblems = StoredDefinitionFiles.validate(customer, fromRedacted);
		restore(plain);
		Persistence p = CORE.getPersistence();
		p.begin(); // the restore's reindex commits
		p.evictAllCached();
		Task restored = p.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, savedId);
		Task restoredOverride = p.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, overridden.getBizId());
		assertNotNull(restored);
		assertNotNull(restoredOverride);

		assertAll(() -> assertTrue(savedXml.contains(AWKWARD), savedXml),
					() -> assertTrue(overriddenXml.contains("\n"), "the file's text has new lines"),
					() -> assertEquals(2, fromPlain.size()),
					() -> assertEquals(savedXml, xmlOf(fromPlain, NAME)),
					() -> assertEquals(overriddenXml, xmlOf(fromPlain, FILE_TASK)),
					() -> assertEquals("ADM_Task.csv row " + savedId, definition(fromPlain, NAME).source()),
					() -> assertEquals(new Definition("ADM_Task.csv row " + savedId, "Task", CUSTOMER, "saved", KITCHEN_SINK, NAME, savedXml, true),
										definition(fromPlain, NAME)),
					() -> assertEquals(List.of(), problems),
					() -> assertEquals(savedXml, xmlOf(fromRedacted, NAME)),
					() -> assertEquals(List.of(), redactedProblems),
					() -> assertEquals(savedXml, restored.getXml()),
					() -> assertEquals(overriddenXml, restoredOverride.getXml()));
	}

	/**
	 * A backup taken before {@code ADM_Task} existed has no stored definitions to read, and its restore leaves no
	 * tasks: it passes over the table, as it does any table the metadata has and the backup has not.
	 */
	@Test
	void aBackupFromBeforeStoredTasksRestoresWithNoTasks() throws Exception {
		savedTask(xml("Old.", STEPS));
		File old = withoutTaskTable(backup(DataSensitivity.none));
		Customer customer = superUser.getCustomer();

		List<Definition> definitions = StoredDefinitionFiles.read(old.toPath(), customer);
		RestoreJob job = restore(old);
		Persistence p = CORE.getPersistence();
		p.begin(); // the restore's reindex commits
		p.evictAllCached();
		int tasks = count();
		UserExtension alice = p.retrieve(AdminDocument.USER, aliceId);
		List<String> log = job.getLog();

		assertAll(() -> assertEquals(List.of(), definitions),
					() -> assertEquals(0, tasks),
					() -> assertNotNull(alice, "the rest is restored"),
					() -> assertTrue(log.stream().anyMatch(line -> line.endsWith("/ADM_Task.csv does not exist")),
										"the restore reads every table of the metadata, and passes over one the backup has not: " + log));
	}

	/**
	 * An export reads back from its zip and from the folder it was unzipped into, each definition where the export put
	 * it, and validates.
	 */
	@Test
	void anExportReadsBackFromItsZipAndItsFolderAndValidates() throws Exception {
		savedTask(xml(AWKWARD, STEPS));
		override();
		Customer customer = superUser.getCustomer();
		Path zip = exported();
		Path folder = unzip(zip);

		List<Definition> fromZip = StoredDefinitionFiles.read(zip, customer);
		List<Definition> fromFolder = StoredDefinitionFiles.read(folder, customer);

		String savedPath = CUSTOMER + "/saved/" + aliceId + "/modules/kitchensink/tasks/StoredClaim.xml";
		assertAll(() -> assertEquals(2, fromZip.size()),
					() -> assertEquals(savedPath, definition(fromZip, NAME).source()),
					() -> assertEquals("saved", definition(fromZip, NAME).namespace()),
					() -> assertEquals(CUSTOMER + "/system/modules/kitchensink/tasks/NewAgentFixture.xml", definition(fromZip, FILE_TASK).source()),
					() -> assertEquals("system", definition(fromZip, FILE_TASK).namespace()),
					() -> assertEquals(fromZip.stream().sorted(Comparator.comparing(Definition::source)).toList(), fromFolder),
					() -> assertEquals(List.of(), StoredDefinitionFiles.validate(customer, fromZip)),
					() -> assertEquals(List.of(), StoredDefinitionFiles.validate(customer, fromFolder)),
					() -> assertEquals(Map.of("ADM_Task.csv", "Task"), StoredDefinitionFiles.tables(customer)));
	}

	/**
	 * A task whose step sets a field its document no longer has fails the goal, its problem naming the file
	 * (checklist item 13); so does it read from a backup.
	 */
	@Test
	void aTaskBrokenByAMetadataChangeFailsTheGoalNamingItsFile() throws Exception {
		String savedId = savedTask(xml("Broken.", STEPS)).getBizId();
		CORE.getPersistence().newSQL("update ADM_Task set xml = :xml where bizId = :bizId")
								.putParameter("xml", xml("Broken.", STEPS.replace("\"reference\"", "\"removedField\"")), true)
								.putParameter("bizId", savedId, false)
								.execute();
		commitAndBegin();
		Customer customer = superUser.getCustomer();

		List<String> fromExport = StoredDefinitionFiles.validate(customer, StoredDefinitionFiles.read(exported(), customer));
		List<String> fromBackup = StoredDefinitionFiles.validate(customer, StoredDefinitionFiles.read(backup(DataSensitivity.none).toPath(), customer));

		String prefix = ": steps[1].set@binding (binding): ";
		assertAll(() -> assertEquals(1, fromExport.size(), fromExport.toString()),
					() -> assertTrue(fromExport.get(0).startsWith(CUSTOMER + "/saved/" + aliceId + "/modules/kitchensink/tasks/StoredClaim.xml" + prefix),
										fromExport.get(0)),
					() -> assertEquals(1, fromBackup.size(), fromBackup.toString()),
					() -> assertTrue(fromBackup.get(0).startsWith("ADM_Task.csv row " + savedId + prefix), fromBackup.get(0)));
	}

	/**
	 * The goal refuses what it cannot validate: a definition exported from another customer, one a backup redacted, one
	 * of neither namespace, a file not where an export puts one, a table without a stored definition's columns, a
	 * definition of a kind it has no rules for; and an export refuses a row whose name cannot be a file's.
	 */
	@Test
	void whatTheGoalCannotValidateIsRefused() throws Exception {
		Customer customer = superUser.getCustomer();
		String valid = xml("Valid.", STEPS);
		Path otherCustomer = folder(Map.of("demo/system/modules/kitchensink/tasks/StoredClaim.xml", valid));
		Path badLayout = folder(Map.of(CUSTOMER + "/kitchensink/tasks/StoredClaim.xml", valid));
		Path notTasks = folder(Map.of(CUSTOMER + "/system/modules/kitchensink/actions/StoredClaim.xml", valid));
		String header = "bizId,bizCustomer,namespace,module,name,xml\n";
		Path backup = zip(Map.of("tables.txt", "{}\n",
									"ADM_Task.csv", header +
										"r1," + CUSTOMER + ",saved,kitchensink,StoredClaim,ab*****cd\n" +
										"r2," + CUSTOMER + ",other,kitchensink,StoredClaim,\"" + valid.replace("\"", "\"\"") + "\"\n"));
		Path noColumn = zip(Map.of("tables.txt", "{}\n", "ADM_Task.csv", "bizId,bizCustomer,namespace,module,name\n"));
		StoredRow unsafe = new StoredRow("r3", 0, KITCHEN_SINK, "../Claim", valid, "u1", "system", true, "none", null, "valid", null, null, null, null);

		List<String> otherProblems = StoredDefinitionFiles.validate(customer, StoredDefinitionFiles.read(otherCustomer, customer));
		List<String> backupProblems = StoredDefinitionFiles.validate(customer, StoredDefinitionFiles.read(backup, customer));
		List<Definition> reports = List.of(new Definition("x", "Report", CUSTOMER, "saved", KITCHEN_SINK, NAME, valid, false));

		assertAll(() -> assertEquals(List.of("demo/system/modules/kitchensink/tasks/StoredClaim.xml: is of customer demo, not " + CUSTOMER), otherProblems),
					() -> assertEquals(List.of("ADM_Task.csv row r1: the backup redacted the definition, so it cannot be validated; " +
													"take a backup without redaction, or export the definitions from admin's Tasks",
												"ADM_Task.csv row r2: the namespace other is neither saved nor system"),
										backupProblems),
					() -> assertEquals(CUSTOMER + "/kitchensink/tasks/StoredClaim.xml is not where an export puts a definition: " +
											"<customer>/system/modules/<module>/tasks/<Name>.xml or <customer>/saved/<owner>/modules/<module>/tasks/<Name>.xml",
										assertThrows(IllegalArgumentException.class, () -> StoredDefinitionFiles.read(badLayout, customer)).getMessage()),
					() -> assertEquals(CUSTOMER + "/system/modules/kitchensink/actions/StoredClaim.xml is not in a module's tasks folder of an export",
										assertThrows(IllegalArgumentException.class, () -> StoredDefinitionFiles.read(notTasks, customer)).getMessage()),
					() -> assertEquals("ADM_Task.csv has no column xml, so it is not a table of admin.Task",
										assertThrows(IllegalArgumentException.class, () -> StoredDefinitionFiles.read(noColumn, customer)).getMessage()),
					() -> assertEquals("x is of admin.Report, which validateStoredDefinitions cannot validate",
										assertThrows(IllegalStateException.class, () -> StoredDefinitionFiles.validate(customer, reports)).getMessage()),
					() -> assertEquals("The stored definition r3 cannot be exported, as ../Claim cannot be a folder or file name; correct its module or name",
										assertThrows(IllegalStateException.class, () -> StoredDefinitionFiles.path(CUSTOMER, unsafe)).getMessage()));
	}

	/**
	 * A backup holds every customer's rows, so each is validated against its own customer's metadata: a valid row of
	 * another customer the project has passes, one of a module only this customer has is that customer's problem, and
	 * one of a customer the project does not have is refused (S2).
	 */
	@Test
	void eachBackupRowIsValidatedAgainstItsOwnCustomer() throws Exception {
		Customer customer = superUser.getCustomer();
		String valid = xml("Valid.", STEPS).replace("\"", "\"\"");
		String header = "bizId,bizCustomer,namespace,module,name,xml\n";
		Path backup = zip(Map.of("tables.txt", "{}\n",
									"ADM_Task.csv", header +
										"r1," + CUSTOMER + ",saved,kitchensink,StoredClaim,\"" + valid + "\"\n" +
										"r2,demo,saved,kitchensink,StoredClaim,\"" + valid + "\"\n" +
										"r3,demo,saved,test,StoredClaim,\"" + valid + "\"\n" +
										"r4,nowhere,saved,kitchensink,StoredClaim,\"" + valid + "\"\n"));

		List<String> problems = StoredDefinitionFiles.validate(customer, StoredDefinitionFiles.read(backup, customer));

		assertEquals(List.of("ADM_Task.csv row r3: task (module): Customer demo has no module test",
								"ADM_Task.csv row r4: is of customer nowhere, which the project does not have"),
						problems);
	}

	// rows

	/** Makes alice, an agent user and developer, signs her in and saves her task. */
	private Task savedTask(String xml) {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		aliceId = alice.getBizId();
		signIn(alice);
		Task task = Task.newInstance();
		task.setModule(KITCHEN_SINK);
		task.setName(NAME);
		task.setXml(xml);
		Task result = commit(task);
		AbstractPersistence.get().setUser(superUser);
		return result;
	}

	/** Makes an agent administrator, signs them in and overrides the kitchen sink's NewAgentFixture file task. */
	private Task override() throws Exception {
		signIn(commit(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV)));
		Task task = Task.newInstance();
		task.setModule(KITCHEN_SINK);
		task.setName(FILE_TASK);
		Task result = new modules.admin.Task.actions.Override().execute(task, null).getBean();
		commitAndBegin();
		AbstractPersistence.get().setUser(superUser);
		return result;
	}

	/** The XML of a task of the kitchen sink. */
	private static String xml(String description, String steps) {
		return "<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + NAME + "\" effect=\"creates\">" +
				"<description>" + description + "</description><roles><role name=\"dev\" /></roles><steps>" + steps + "</steps></task>";
	}

	/** Returns the definition of a name. */
	private static Definition definition(List<Definition> definitions, String name) {
		for (Definition definition : definitions) {
			if (name.equals(definition.name())) {
				return definition;
			}
		}
		throw new AssertionError("No definition " + name + " in " + definitions);
	}

	/** Returns the XML of the definition of a name. */
	private static String xmlOf(List<Definition> definitions, String name) {
		return definition(definitions, name).xml();
	}

	/** Returns the number of task rows. */
	private static int count() {
		Number result = CORE.getPersistence().newSQL("select count(*) from ADM_Task").scalarResult(Number.class);
		assertNotNull(result);
		return result.intValue();
	}

	// files

	/** Backs up the data store at a data sensitivity. */
	private File backup(DataSensitivity sensitivity) throws Exception {
		BackupJob job = new BackupJob();
		DataMaintenance bean = DataMaintenance.newInstance();
		bean.setDataSensitivity(sensitivity);
		job.setBean(bean);
		job.execute();
		File result = job.getBackupZip();
		assertNotNull(result);
		backups.add(result);
		return result;
	}

	/** Restores a backup over the data store. */
	private static RestoreJob restore(File backup) throws Exception {
		RestoreJob job = new RestoreJob();
		DataMaintenance bean = DataMaintenance.newInstance();
		bean.setSelectedBackupName(backup.getName());
		bean.setContentRestoreOption(ContentRestoreOption.error);
		bean.setRestorePreProcess(RestorePreProcess.deleteExistingTableDataUsingMetadata);
		job.setBean(bean);
		job.execute();
		return job;
	}

	/**
	 * Copies a backup beside it as one taken before {@code ADM_Task} existed: without its file or its line in
	 * {@code tables.txt}.
	 */
	private File withoutTaskTable(File backup) throws IOException {
		File result = new File(backup.getParentFile(), "old_" + backup.getName());
		backups.add(result);
		try (ZipFile in = new ZipFile(backup, StandardCharsets.UTF_8);
				OutputStream file = Files.newOutputStream(result.toPath());
				ZipOutputStream out = new ZipOutputStream(file, StandardCharsets.UTF_8)) {
			Enumeration<? extends ZipEntry> entries = in.entries();
			boolean listed = false;
			while (entries.hasMoreElements()) {
				ZipEntry entry = entries.nextElement();
				String name = entry.getName();
				if (! name.endsWith(TASK_TABLE + ".csv")) {
					byte[] bytes;
					try (InputStream stream = in.getInputStream(entry)) {
						bytes = stream.readAllBytes();
					}
					if (name.endsWith("tables.txt")) {
						String tables = new String(bytes, StandardCharsets.UTF_8);
						List<String> all = tables.lines().toList();
						List<String> lines = all.stream().filter(line -> ! line.contains('"' + TASK_TABLE + '"')).toList();
						listed = (lines.size() < all.size());
						bytes = (String.join("\n", lines) + '\n').getBytes(StandardCharsets.UTF_8);
					}
					out.putNextEntry(new ZipEntry(name));
					out.write(bytes);
					out.closeEntry();
				}
			}
			assertTrue(listed, "the backup listed ADM_Task");
		}
		return result;
	}

	/** Writes the stored tasks' export to a temporary zip. */
	private Path exported() throws IOException {
		Path result = Files.createTempFile("tasks", ".zip");
		temporaries.add(result);
		Files.write(result, StoredDefinitionFiles.export(CUSTOMER, StoredDefinitionStore.all(StoredTasks.TASK_DOCUMENT_NAME)));
		return result;
	}

	/** Unzips a zip into a temporary folder. */
	private Path unzip(Path zip) throws IOException {
		Path result = Files.createTempDirectory("tasks");
		temporaries.add(result);
		try (InputStream file = Files.newInputStream(zip); ZipInputStream in = new ZipInputStream(file, StandardCharsets.UTF_8)) {
			for (ZipEntry entry = in.getNextEntry(); entry != null; entry = in.getNextEntry()) {
				Path path = result.resolve(entry.getName());
				Files.createDirectories(path.getParent());
				Files.write(path, in.readAllBytes());
			}
		}
		return result;
	}

	/** Writes files to a temporary folder by their paths. */
	private Path folder(Map<String, String> files) throws IOException {
		Path result = Files.createTempDirectory("tasks");
		temporaries.add(result);
		for (Map.Entry<String, String> file : files.entrySet()) {
			Path path = result.resolve(file.getKey());
			Files.createDirectories(path.getParent());
			Files.writeString(path, file.getValue(), StandardCharsets.UTF_8);
		}
		return result;
	}

	/** Writes files to a temporary zip by their paths. */
	private Path zip(Map<String, String> files) throws IOException {
		Path result = Files.createTempFile("backup", ".zip");
		temporaries.add(result);
		try (OutputStream file = Files.newOutputStream(result); ZipOutputStream out = new ZipOutputStream(file, StandardCharsets.UTF_8)) {
			for (Map.Entry<String, String> entry : files.entrySet()) {
				out.putNextEntry(new ZipEntry(entry.getKey()));
				out.write(entry.getValue().getBytes(StandardCharsets.UTF_8));
				out.closeEntry();
			}
		}
		return result;
	}

	// users

	/** Builds a security user with roles, unsaved. */
	private static UserExtension user(String userName, String... roleNames) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		for (String roleName : roleNames) {
			UserRole role = UserRole.newInstance();
			role.setRoleName(roleName);
			result.addRolesElement(role);
		}
		return result;
	}

	/** Makes a committed user the thread's persistence user, resolved as a sign in does. */
	private static User signIn(UserExtension user) {
		User result = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + user.getUserName());
		assertNotNull(result);
		AbstractPersistence.get().setUser(result);
		return result;
	}

	/** Saves and commits a bean, and begins again. */
	private static <T extends PersistentBean> T commit(T bean) {
		T result = CORE.getPersistence().save(bean);
		commitAndBegin();
		return result;
	}

	/** Commits and begins again. */
	private static void commitAndBegin() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}
}
