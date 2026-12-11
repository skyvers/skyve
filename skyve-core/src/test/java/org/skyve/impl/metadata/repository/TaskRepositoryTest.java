package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.File;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.view.container.form.FormLabelLayout;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;

/**
 * Tests the repository's agent task path: task files in {@code modules/<module>/tasks/}, a customer's overrides and
 * additions in {@code customers/<customer>/modules/<module>/tasks/}, the reserved {@code tasks} folder, the name check,
 * dev-mode reload, eviction by module and customer, and tasks put programmatically into a dynamic repository.
 */
@SuppressWarnings("static-method")
class TaskRepositoryTest {
	private static final String MODULE = "test";
	private static final String OTHER_MODULE = "other";
	private static final String CUSTOMER = "acme";

	@TempDir
	Path tempDir;

	private String basePath;
	private boolean previousDevMode;

	@BeforeEach
	void setUp() throws Exception {
		basePath = tempDir.toAbsolutePath().toString();
		previousDevMode = UtilImpl.DEV_MODE;
		createModule(MODULE);
	}

	@AfterEach
	void tearDown() {
		UtilImpl.DEV_MODE = previousDevMode;
	}

	@Test
	void theModulesTaskFilesAreNamedAndLoaded() throws Exception {
		writeTask("modules/test/tasks", "Claim", "Claims.");
		writeTask("modules/test/tasks", "Approve", "Approves.");
		Path tasks = tempDir.resolve("modules/test/tasks");
		Files.writeString(tasks.resolve("README.txt"), "not a task");
		Files.writeString(tasks.resolve("Claim.java"), "class Claim {}");
		Files.createDirectories(tasks.resolve("Folder.xml"));
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		TaskMetaData claim = repo.getTask(null, module, "Claim");

		assertAll(() -> assertEquals(List.of("Approve", "Claim"), repo.getTaskNames(null, module)),
					() -> assertNotNull(claim),
					() -> assertEquals("Claims.", (claim == null) ? null : claim.getDescription()),
					() -> assertSame(claim, repo.getTask(null, module, "Claim"), "cached"),
					() -> assertNull(repo.getTask(null, module, "Missing")),
					() -> assertNull(repo.getTask(null, module, "README")),
					() -> assertNull(repo.getTask(null, module, "Folder")));
	}

	@Test
	void aModuleWithoutTasksHasNone() {
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		assertAll(() -> assertEquals(List.of(), repo.getTaskNames(null, module)),
					() -> assertEquals(List.of(), repo.getTaskNames(customer(CUSTOMER), module)),
					() -> assertNull(repo.getTask(customer(CUSTOMER), module, "Claim")));
	}

	@Test
	void theTasksFolderIsReservedAndNeverADocument() throws Exception {
		// A task called tasks is the file tasks/tasks.xml, which a document folder scan would take as a document
		writeTask("modules/test/tasks", "tasks", "Named as its folder.");
		writeTask("modules/test/tasks", "tasksBizlet", "Named as a bizlet would be.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		assertAll(() -> assertNull(repo.vtable(null, "modules/test/tasks"), "no document key"),
					() -> assertNull(repo.vtable(null, "modules/test/tasks/tasksBizletMetaData"), "no bizlet key"),
					() -> assertEquals(List.of("tasks", "tasksBizlet"), repo.getTaskNames(null, module)),
					() -> assertNotNull(repo.getTask(null, module, "tasks")));
	}

	@Test
	void aDocumentCalledTasksFailsWithAMessageNamingTheReservation() throws Exception {
		Path tasks = Files.createDirectories(tempDir.resolve("modules/test/tasks"));
		Files.writeString(tasks.resolve("tasks.xml"), "<document xmlns='http://www.skyve.org/xml/document' name='tasks'/>");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repo.getTask(null, module, "tasks"));

		String message = e.getMessage();
		assertTrue(message.contains("the tasks folder of module test is reserved for agent task files, " +
										"so a document called tasks must be renamed"), message);
	}

	@Test
	void anInvalidTaskFileNotCalledTasksDoesNotNameTheReservation() throws Exception {
		Path tasks = Files.createDirectories(tempDir.resolve("modules/test/tasks"));
		Files.writeString(tasks.resolve("Claim.xml"), "<document xmlns='http://www.skyve.org/xml/document' name='Claim'/>");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repo.getTask(null, module, "Claim"));

		String message = e.getMessage();
		assertFalse(message.contains("reserved"), message);
	}

	@Test
	void aPlainFileCalledTasksIsIgnored() throws Exception {
		Files.writeString(tempDir.resolve("modules/test/tasks"), "not a folder");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);

		assertAll(() -> assertEquals(List.of(), repo.getTaskNames(null, module(MODULE))),
					() -> assertNull(repo.vtable(null, "modules/test/tasks")));
	}

	@Test
	void aTaskWhoseNameIsNotItsFileNameFailsLoudly() throws Exception {
		writeTask("modules/test/tasks", "Claim", "Other", "Named otherwise.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repo.getTask(null, module, "Claim"));

		String message = e.getMessage();
		assertAll(() -> assertTrue(message.contains("Claim.xml"), message),
					() -> assertTrue(message.contains("name attribute is Other"), message));
	}

	@Test
	void aTaskThatIsNotValidAgainstTheSchemaFailsLoudly() throws Exception {
		Path tasks = Files.createDirectories(tempDir.resolve("modules/test/tasks"));
		Files.writeString(tasks.resolve("Claim.xml"), "<task xmlns='http://www.skyve.org/xml/task' name='Claim'/>");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		assertThrows(MetaDataException.class, () -> repo.getTask(null, module, "Claim"));
	}

	@Test
	void aCustomersTaskFileOverridesTheModulesForThatCustomerOnly() throws Exception {
		writeTask("modules/test/tasks", "Claim", "The module's claim.");
		writeCustomer(CUSTOMER);
		writeTask("customers/acme/modules/test/tasks", "Claim", "Acme's claim.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		assertAll(() -> assertEquals("Acme's claim.", description(repo.getTask(customer(CUSTOMER), module, "Claim"))),
					() -> assertEquals("The module's claim.", description(repo.getTask(customer("other"), module, "Claim"))),
					() -> assertEquals("The module's claim.", description(repo.getTask(null, module, "Claim"))),
					() -> assertEquals(List.of("Claim"), repo.getTaskNames(customer(CUSTOMER), module), "named once"));
	}

	@Test
	void aCustomersAddedTaskIsTheirsAlone() throws Exception {
		writeTask("modules/test/tasks", "Claim", "The module's claim.");
		writeCustomer(CUSTOMER);
		writeTask("customers/acme/modules/test/tasks", "Extra", "Acme's extra.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);

		assertAll(() -> assertEquals(List.of("Claim", "Extra"), repo.getTaskNames(customer(CUSTOMER), module)),
					() -> assertEquals(List.of("Claim"), repo.getTaskNames(customer("other"), module)),
					() -> assertEquals(List.of("Claim"), repo.getTaskNames(null, module)),
					() -> assertEquals("Acme's extra.", description(repo.getTask(customer(CUSTOMER), module, "Extra"))),
					() -> assertNull(repo.getTask(customer("other"), module, "Extra")),
					() -> assertNull(repo.getTask(null, module, "Extra")));
	}

	@Test
	void aCustomersTaskWhoseNameIsNotItsFileNameFailsLoudly() throws Exception {
		writeCustomer(CUSTOMER);
		writeTask("customers/acme/modules/test/tasks", "Extra", "Other", "Named otherwise.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);
		Customer acme = customer(CUSTOMER);

		assertThrows(MetaDataException.class, () -> repo.getTask(acme, module, "Extra"));
	}

	@Test
	void devModeReloadsAChangedTaskFile() throws Exception {
		Path file = writeTask("modules/test/tasks", "Claim", "Before.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);
		UtilImpl.DEV_MODE = true;
		TaskMetaData before = repo.getTask(null, module, "Claim");
		assertNotNull(before);

		changeTask(file, "After.");
		TaskMetaData throttled = repo.getTask(null, module, "Claim");
		before.setLastCheckedMillis(0L); // the throttle has elapsed
		TaskMetaData after = repo.getTask(null, module, "Claim");

		assertAll(() -> assertSame(before, throttled, "checked within the throttle"),
					() -> assertEquals("After.", description(after)),
					() -> assertNotSame(before, after));
	}

	@Test
	void devModeKeepsAnUnchangedTask() throws Exception {
		writeTask("modules/test/tasks", "Claim", "Before.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);
		UtilImpl.DEV_MODE = true;
		TaskMetaData before = repo.getTask(null, module, "Claim");
		assertNotNull(before);

		before.setLastCheckedMillis(0L);
		TaskMetaData again = repo.getTask(null, module, "Claim");

		assertSame(before, again);
	}

	@Test
	void outsideDevModeAChangedTaskFileIsNotReloaded() throws Exception {
		Path file = writeTask("modules/test/tasks", "Claim", "Before.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);
		UtilImpl.DEV_MODE = false;
		TaskMetaData before = repo.getTask(null, module, "Claim");
		assertNotNull(before);

		changeTask(file, "After.");
		before.setLastCheckedMillis(0L);

		assertSame(before, repo.getTask(null, module, "Claim"));
	}

	@Test
	void evictingEverythingReloadsTasksAndFindsNewOnes() throws Exception {
		Path file = writeTask("modules/test/tasks", "Claim", "Before.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);
		TaskMetaData before = repo.getTask(null, module, "Claim");
		assertNotNull(before);
		changeTask(file, "After.");
		writeTask("modules/test/tasks", "Added", "Added after the keys.");
		assertEquals(List.of("Claim"), repo.getTaskNames(null, module), "not seen before eviction");

		withThreadPersistence(mock(AbstractPersistence.class), () -> repo.evictCachedMetaData(null));

		assertAll(() -> assertEquals("After.", description(repo.getTask(null, module, "Claim"))),
					() -> assertEquals(List.of("Added", "Claim"), repo.getTaskNames(null, module)));
	}

	@Test
	void evictingACustomerEvictsTheirModulesTasksAndTheirOwnButNoOtherModules() throws Exception {
		createModule(OTHER_MODULE);
		Path vanilla = writeTask("modules/test/tasks", "Claim", "Before.");
		Path other = writeTask("modules/other/tasks", "Other", "Other before.");
		writeCustomer(CUSTOMER);
		Path acme = writeTask("customers/acme/modules/test/tasks", "Extra", "Acme before.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		Module module = module(MODULE);
		Module otherModule = module(OTHER_MODULE);
		CustomerImpl customer = customerImpl(CUSTOMER, MODULE);
		assertNotNull(repo.getTask(null, module, "Claim"));
		TaskMetaData otherBefore = repo.getTask(null, otherModule, "Other");
		assertNotNull(otherBefore);
		assertNotNull(repo.getTask(customer, module, "Extra"));
		changeTask(vanilla, "After.");
		changeTask(other, "Other after.");
		changeTask(acme, "Acme after.");

		withThreadPersistence(mock(AbstractPersistence.class), () -> repo.evictCachedMetaData(customer));

		assertAll(() -> assertEquals("After.", description(repo.getTask(null, module, "Claim"))),
					() -> assertEquals("Acme after.", description(repo.getTask(customer, module, "Extra"))),
					() -> assertSame(otherBefore, repo.getTask(null, otherModule, "Other"), "another module's is kept"));
	}

	@Test
	void taskLastModifiedMillisIsTheFilesOrMinValue() throws Exception {
		Path file = writeTask("modules/test/tasks", "Claim", "Claims.");
		writeCustomer(CUSTOMER);
		Path acme = writeTask("customers/acme/modules/test/tasks", "Claim", "Acme's.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);
		long fileModified = Files.getLastModifiedTime(file).toMillis();
		long acmeModified = Files.getLastModifiedTime(acme).toMillis();

		assertAll(() -> assertEquals(fileModified, repo.taskLastModifiedMillis(null, MODULE, "Claim")),
					() -> assertEquals(acmeModified, repo.taskLastModifiedMillis(CUSTOMER, MODULE, "Claim")),
					() -> assertEquals(Long.MIN_VALUE, repo.taskLastModifiedMillis(null, MODULE, "Missing")),
					() -> assertEquals(Long.MIN_VALUE, repo.taskLastModifiedMillis("other", MODULE, "Claim")));
	}

	@Test
	void loadTaskReadsTheCustomersFileOrTheModules() throws Exception {
		writeTask("modules/test/tasks", "Claim", "Claims.");
		writeCustomer(CUSTOMER);
		writeTask("customers/acme/modules/test/tasks", "Claim", "Acme's.");
		LocalDesignRepository repo = new LocalDesignRepository(basePath);

		TaskMetaData vanilla = repo.loadTask(null, MODULE, "Claim");
		TaskMetaData acme = repo.loadTask(CUSTOMER, MODULE, "Claim");

		assertAll(() -> assertEquals("Claims.", vanilla.getDescription()),
					() -> assertEquals("Acme's.", acme.getDescription()),
					() -> assertThrows(MetaDataException.class, () -> repo.loadTask(null, MODULE, "Missing")));
	}

	@Test
	void aDynamicRepositoryServesTheTasksPutIntoIt() {
		TaskKeyRepository repo = new TaskKeyRepository();
		Module module = module(MODULE);
		Customer acme = customer(CUSTOMER);
		TaskMetaData vanilla = repo.putTask(module, task("Claim", "The module's."));
		TaskMetaData acmes = repo.putTask(acme, module, task("Claim", "Acme's."));
		TaskMetaData added = repo.putTask(acme, module, task("Extra", "Acme's extra."));

		assertAll(() -> assertSame(vanilla, repo.getTask(null, module, "Claim")),
					() -> assertSame(acmes, repo.getTask(acme, module, "Claim")),
					() -> assertSame(vanilla, repo.getTask(customer("other"), module, "Claim")),
					() -> assertSame(added, repo.getTask(acme, module, "Extra")),
					() -> assertEquals(List.of("Claim", "Extra"), repo.getTaskNames(acme, module)),
					() -> assertEquals(List.of("Claim"), repo.getTaskNames(null, module)),
					() -> assertEquals(List.of(), repo.getTaskNames(null, module(OTHER_MODULE))));
	}

	@Test
	void aDynamicRepositoryLoadsNoTaskForAKey() {
		TaskKeyRepository repo = new TaskKeyRepository();
		repo.addTaskKey("modules/test/tasks/Claim");
		Module module = module(MODULE);

		assertAll(() -> assertNull(repo.getTask(null, module, "Claim")),
					() -> assertNull(repo.loadTask(null, MODULE, "Claim")),
					() -> assertEquals(Long.MIN_VALUE, repo.taskLastModifiedMillis(null, MODULE, "Claim")),
					() -> assertEquals(List.of("Claim"), repo.getTaskNames(null, module)));
	}

	@Test
	void devModeDoesNotReloadAPutTask() {
		TaskKeyRepository repo = new TaskKeyRepository();
		Module module = module(MODULE);
		TaskMetaData put = repo.putTask(module, task("Claim", "Put."));
		UtilImpl.DEV_MODE = true;
		put.setLastCheckedMillis(0L);

		assertSame(put, repo.getTask(null, module, "Claim"));
	}

	@Test
	void aPutTaskWithoutADescriptionFailsLoudly() {
		TaskKeyRepository repo = new TaskKeyRepository();
		Module module = module(MODULE);
		TaskMetaData task = task("Claim", null);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repo.putTask(module, task));

		String message = e.getMessage();
		assertTrue(message.contains("test.Claim"), message);
	}

	@Test
	void aCustomersPutTaskIsNamedForTheCustomerWhenItFails() {
		TaskKeyRepository repo = new TaskKeyRepository();
		Module module = module(MODULE);
		Customer acme = customer(CUSTOMER);
		TaskMetaData task = task("Claim", null);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repo.putTask(acme, module, task));

		String message = e.getMessage();
		assertTrue(message.contains("test.Claim (acme)"), message);
	}

	@Test
	void aLockableDynamicRepositoryServesTheTasksPutIntoIt() {
		LockableDynamicRepository repo = new LockableDynamicRepository();
		Module module = module(MODULE);
		Function<LockableDynamicRepository, TaskMetaData> putting = r -> r.putTask(module, task("Claim", "Put."));
		TaskMetaData put = repo.withLock(putting);

		assertAll(() -> assertSame(put, repo.getTask(null, module, "Claim")),
					() -> assertEquals(List.of("Claim"), repo.getTaskNames(null, module)));
	}

	/** A dynamic repository that can add a key with no metadata loaded for it. */
	private static final class TaskKeyRepository extends UnsynchronisedDynamicRepository {
		private void addTaskKey(String key) {
			addKey(key);
		}
	}

	private static TaskMetaData task(String name, String description) {
		TaskMetaData result = new TaskMetaData();
		result.setName(name);
		result.setEffect(TaskEffect.reads);
		if (description != null) {
			result.setDescription(description);
		}
		return result;
	}

	private static String description(TaskMetaData task) {
		return (task == null) ? null : task.getDescription();
	}

	private static Module module(String name) {
		Module result = mock(Module.class);
		when(result.getName()).thenReturn(name);
		return result;
	}

	private static Customer customer(String name) {
		Customer result = mock(Customer.class);
		when(result.getName()).thenReturn(name);
		return result;
	}

	private static CustomerImpl customerImpl(String name, String moduleName) {
		CustomerImpl result = mock(CustomerImpl.class);
		when(result.getName()).thenReturn(name);
		Map<String, FormLabelLayout> moduleEntries = new LinkedHashMap<>();
		moduleEntries.put(moduleName, null);
		when(result.getModuleEntries()).thenReturn(moduleEntries);
		return result;
	}

	private void createModule(String moduleName) throws Exception {
		Path moduleDir = Files.createDirectories(tempDir.resolve("modules/" + moduleName));
		Files.createFile(moduleDir.resolve(moduleName + ".xml"));
	}

	private void writeCustomer(String customerName) throws Exception {
		Path customerDir = Files.createDirectories(tempDir.resolve("customers/" + customerName));
		Files.writeString(customerDir.resolve(customerName + ".xml"),
				"<customer xmlns='http://www.skyve.org/xml/customer' name='" + customerName + "'>"
				+ "<defaultDateConverter>DD_MMM_YYYY</defaultDateConverter>"
				+ "<defaultTimeConverter>HH24_MI</defaultTimeConverter>"
				+ "<defaultDateTimeConverter>DD_MMM_YYYY_HH24_MI</defaultDateTimeConverter>"
				+ "<defaultTimestampConverter>DD_MMM_YYYY_HH24_MI_SS</defaultTimestampConverter>"
				+ "<modules homeModule='test'><module name='test'/></modules>"
				+ "</customer>");
	}

	private Path writeTask(String folder, String name, String description) throws Exception {
		return writeTask(folder, name, name, description);
	}

	private Path writeTask(String folder, String fileName, String name, String description) throws Exception {
		Path dir = Files.createDirectories(tempDir.resolve(folder));
		Path result = dir.resolve(fileName + ".xml");
		Files.writeString(result, taskXml(name, description));
		return result;
	}

	private static String taskXml(String name, String description) {
		return "<task xmlns='http://www.skyve.org/xml/task' name='" + name + "' effect='reads'>"
				+ "<description>" + description + "</description></task>";
	}

	/** Rewrites a task file with a new description and moves its timestamp on, as an edit would. */
	private static void changeTask(Path file, String description) throws Exception {
		File f = file.toFile();
		long modified = f.lastModified();
		String name = f.getName().replace(".xml", "");
		Files.writeString(file, taskXml(name, description));
		assertTrue(f.setLastModified(modified + 10_000L), "timestamp moved on");
	}

	@FunctionalInterface
	private interface Doing {
		void run() throws Exception;
	}

	/** Runs work with a persistence bound to the thread, and puts back the one there was. */
	@SuppressWarnings("unchecked")
	private static void withThreadPersistence(AbstractPersistence persistence, Doing work) throws Exception {
		Field threadLocalField = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		threadLocalField.setAccessible(true);
		ThreadLocal<Object> threadLocal = (ThreadLocal<Object>) threadLocalField.get(null);
		Object previous = threadLocal.get();
		threadLocal.set(persistence);
		try {
			work.run();
		}
		finally {
			if (previous == null) {
				threadLocal.remove();
			}
			else {
				threadLocal.set(previous);
			}
		}
	}
}
