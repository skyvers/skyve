package org.skyve.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.io.File;
import java.sql.Connection;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerMetaData;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.repository.module.ModuleMetaData;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.job.UserJobSchedule;
import org.skyve.metadata.controller.BizExportAction;
import org.skyve.metadata.controller.BizImportAction;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.UploadAction;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DynamicImage;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.model.chart.ChartModel;
import org.skyve.metadata.view.model.comparison.ComparisonModel;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.map.MapModel;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Tests that a repository written before agent tasks still compiles and serves no tasks: the task methods of
 * {@link ProvidedRepository}, {@link OnDemandRepository} and {@link MutableRepository} are default methods, and
 * {@link TasklessRepository} implements all three interfaces without overriding any of them.
 */
@SuppressWarnings("static-method")
class TaskDefaultMethodsTest {
	/** The task put in the refusal tests. */
	private static final String TASK_NAME = "PlaceOrder";

	/**
	 * The default task listing names no tasks.
	 */
	@Test
	void getTaskNamesNamesNone() {
		assertEquals(List.of(), new TasklessRepository().getTaskNames(null, mock(Module.class)));
	}

	/**
	 * The default task getter has no task.
	 */
	@Test
	void getTaskHasNone() {
		assertNull(new TasklessRepository().getTask(null, mock(Module.class), TASK_NAME));
	}

	/**
	 * The default task loader loads no task.
	 */
	@Test
	void loadTaskLoadsNone() {
		assertNull(new TasklessRepository().loadTask(null, "admin", TASK_NAME));
	}

	/**
	 * The default last modified time is the earliest there is, so that a task is never reloaded.
	 */
	@Test
	void taskLastModifiedMillisIsTheEarliest() {
		assertEquals(Long.MIN_VALUE, new TasklessRepository().taskLastModifiedMillis(null, "admin", TASK_NAME));
	}

	/**
	 * Putting a customer's task fails loudly, naming the repository class and the task, rather than losing it.
	 */
	@Test
	void putCustomerTaskRefuses() {
		TasklessRepository repository = new TasklessRepository();
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		TaskMetaData task = task();

		UnsupportedOperationException e = assertThrows(UnsupportedOperationException.class,
														() -> repository.putTask(customer, module, task));
		assertRefusal(e);
	}

	/**
	 * Putting a module's task fails loudly, naming the repository class and the task, rather than losing it.
	 */
	@Test
	void putModuleTaskRefuses() {
		TasklessRepository repository = new TasklessRepository();
		Module module = mock(Module.class);
		TaskMetaData task = task();

		UnsupportedOperationException e = assertThrows(UnsupportedOperationException.class,
														() -> repository.putTask(module, task));
		assertRefusal(e);
	}

	/**
	 * Makes a task named {@link #TASK_NAME}.
	 *
	 * @return the task
	 */
	private static @Nonnull TaskMetaData task() {
		TaskMetaData result = new TaskMetaData();
		result.setName(TASK_NAME);
		return result;
	}

	/**
	 * Asserts that a refusal names the repository class and the task.
	 *
	 * @param e the refusal
	 */
	private static void assertRefusal(@Nonnull UnsupportedOperationException e) {
		String message = String.valueOf(e.getMessage());
		assertAll(() -> assertTrue(message.contains(TasklessRepository.class.getName()), message),
					() -> assertTrue(message.contains(TASK_NAME), message));
	}

	/**
	 * A minimal repository written as if before agent tasks: it implements every abstract method of the three
	 * interfaces, and none of the task methods. Every method here only exists to compile, so each refuses.
	 */
	@SuppressWarnings("java:S1448") // a repository has this many methods
	private static final class TasklessRepository implements ProvidedRepository, OnDemandRepository, MutableRepository {
		/**
		 * Refuses a method the tests never call.
		 *
		 * @return the refusal to throw
		 */
		private static @Nonnull UnsupportedOperationException unused() {
			return new UnsupportedOperationException("Not called by these tests");
		}

		@Override
		public @Nullable File findResourceFile(@Nonnull String resourcePath, @Nullable String customerName, @Nullable String moduleName) {
			throw unused();
		}

		@Override
		public @Nullable Router getRouter() {
			throw unused();
		}

		@Override
		public @Nullable Customer getCustomer(@Nonnull String customerName) {
			throw unused();
		}

		@Override
		public @Nullable Object getDataFactory(@Nullable Customer customer, @Nonnull Document document) {
			throw unused();
		}

		@Override
		public @Nullable UserImpl retrieveUser(@Nonnull String userPrincipal) {
			throw unused();
		}

		@Override
		public void evictCachedMetaData(@Nullable Customer customer) {
			throw unused();
		}

		@Override
		public @Nonnull List<String> getAllCustomerNames() {
			throw unused();
		}

		@Override
		public @Nonnull List<String> getAllVanillaModuleNames() {
			throw unused();
		}

		@Override
		public @Nullable Module getModule(@Nullable Customer customer, @Nonnull String moduleName) {
			throw unused();
		}

		@Override
		public @Nullable Document getDocument(@Nullable Customer customer, @Nonnull Module module, @Nonnull String documentName) {
			throw unused();
		}

		@Override
		public @Nullable View getView(@Nullable String uxui, @Nullable Customer customer, @Nonnull Document document, @Nonnull String name) {
			throw unused();
		}

		@Override
		public boolean getUseScaffoldedViews() {
			throw unused();
		}

		@Override
		public @Nullable ActionMetaData getMetaDataAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String actionName) {
			throw unused();
		}

		@Override
		public @Nullable String vtable(@Nullable String customerName, @Nonnull String key) {
			throw unused();
		}

		@Override
		public @Nullable <T extends Bean> Bizlet<T> getBizlet(@Nullable Customer customer, @Nonnull Document document, boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable BizletMetaData getMetaDataBizlet(@Nullable Customer customer, @Nonnull Document document) {
			throw unused();
		}

		@Override
		public @Nullable <T extends Bean> DynamicImage<T> getDynamicImage(@Nullable Customer customer,
																			@Nonnull Document document,
																			@Nonnull String imageName,
																			boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable <T extends Bean, C extends Bean> ComparisonModel<T, C> getComparisonModel(@Nullable Customer customer,
																									@Nonnull Document document,
																									@Nonnull String modelName,
																									boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable <T extends Bean> MapModel<T> getMapModel(@Nullable Customer customer,
																	@Nonnull Document document,
																	@Nonnull String modelName,
																	boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable <T extends Bean> ChartModel<T> getChartModel(@Nullable Customer customer,
																		@Nonnull Document document,
																		@Nonnull String modelName,
																		boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable <T extends Bean> ListModel<T> getListModel(@Nullable Customer customer,
																	@Nonnull Document document,
																	@Nonnull String modelName,
																	boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable ServerSideAction<Bean> getServerSideAction(@Nullable Customer customer,
																	@Nonnull Document document,
																	@Nonnull String className,
																	boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable BizExportAction getBizExportAction(@Nullable Customer customer,
																@Nonnull Document document,
																@Nonnull String className,
																boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable BizImportAction getBizImportAction(@Nullable Customer customer,
																@Nonnull Document document,
																@Nonnull String className,
																boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable DownloadAction<Bean> getDownloadAction(@Nullable Customer customer,
																	@Nonnull Document document,
																	@Nonnull String className,
																	boolean runtime) {
			throw unused();
		}

		@Override
		public @Nullable UploadAction<Bean> getUploadAction(@Nullable Customer customer,
																@Nonnull Document document,
																@Nonnull String className,
																boolean runtime) {
			throw unused();
		}

		@Override
		public void validateCustomerForGenerateDomain(@Nonnull Customer customer) {
			throw unused();
		}

		@Override
		public void validateModuleForGenerateDomain(@Nonnull Customer customer, @Nonnull Module module) {
			throw unused();
		}

		@Override
		public void validateDocumentForGenerateDomain(@Nonnull Customer customer, @Nonnull Document document) {
			throw unused();
		}

		@Override
		public void validateViewForGenerateDomain(@Nonnull Customer customer, @Nonnull Document document, @Nonnull View view, @Nonnull String uxui) {
			throw unused();
		}

		@Override
		public @Nullable Router getGlobalRouter() {
			throw unused();
		}

		@Override
		public @Nonnull List<Router> getModuleRouters() {
			throw unused();
		}

		@Override
		public @Nullable String getReportFileName(@Nullable Customer customer, @Nonnull Document document, @Nonnull String reportName) {
			throw unused();
		}

		@Override
		public @Nullable Class<?> getJavaClass(@Nullable Customer customer, @Nonnull String fullyQualifiedJavaCodeName) {
			throw unused();
		}

		@Override
		public void resetMenus(@Nonnull User user) {
			throw unused();
		}

		@Override
		public boolean populatePermissions(@Nonnull User user) {
			throw unused();
		}

		@Override
		public void resetUserPermissions(@Nonnull User user) {
			throw unused();
		}

		@Override
		public boolean populateUser(@Nonnull User user, @Nonnull Connection connection) {
			throw unused();
		}

		@Override
		public @Nonnull List<UserJobSchedule> retrieveAllScheduledJobsForAllCustomers() {
			throw unused();
		}

		@Override
		public @Nonnull List<UserJobSchedule> retrieveAllScheduledReportsForAllCustomers() {
			throw unused();
		}

		@Override
		public @Nullable String retrievePublicUserName(@Nonnull String customerName) {
			throw unused();
		}

		@Override
		public void populateKeys() {
			throw unused();
		}

		@Override
		public @Nullable Router loadRouter() {
			throw unused();
		}

		@Override
		public @Nullable CustomerMetaData loadCustomer(@Nonnull String customerName) {
			throw unused();
		}

		@Override
		public @Nullable ModuleMetaData loadModule(@Nullable String customerName, @Nonnull String moduleName) {
			throw unused();
		}

		@Override
		public @Nullable DocumentMetaData loadDocument(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName) {
			throw unused();
		}

		@Override
		public @Nullable ViewMetaData loadView(@Nullable String customerName,
												@Nonnull String moduleName,
												@Nonnull String documentName,
												@Nullable String uxui,
												@Nonnull String viewName) {
			throw unused();
		}

		@Override
		public @Nullable ActionMetaData loadMetaDataAction(@Nullable String customerName,
															@Nonnull String moduleName,
															@Nonnull String documentName,
															@Nonnull String actionName) {
			throw unused();
		}

		@Override
		public @Nullable BizletMetaData loadMetaDataBizlet(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName) {
			throw unused();
		}

		@Override
		public long routerLastModifiedMillis() {
			throw unused();
		}

		@Override
		public long customerLastModifiedMillis(@Nonnull String customerName) {
			throw unused();
		}

		@Override
		public long moduleLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName) {
			throw unused();
		}

		@Override
		public long documentLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName) {
			throw unused();
		}

		@Override
		public long viewLastModifiedMillis(@Nullable String customerName,
											@Nonnull String moduleName,
											@Nonnull String documentName,
											@Nullable String uxui,
											@Nonnull String viewName) {
			throw unused();
		}

		@Override
		public long metaDataActionLastModifiedMillis(@Nullable String customerName,
														@Nonnull String moduleName,
														@Nonnull String documentName,
														@Nonnull String actionName) {
			throw unused();
		}

		@Override
		public long metaDataBizletLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName) {
			throw unused();
		}

		@Override
		public @Nonnull Router setRouter(@Nonnull Router router) {
			throw unused();
		}

		@Override
		public @Nonnull Customer putCustomer(@Nonnull CustomerMetaData customer) {
			throw unused();
		}

		@Override
		public @Nonnull Module putModule(@Nonnull Customer customer, @Nonnull ModuleMetaData module) {
			throw unused();
		}

		@Override
		public @Nonnull Module putModule(@Nonnull ModuleMetaData module) {
			throw unused();
		}

		@Override
		public @Nonnull Document putDocument(@Nonnull Customer customer, @Nonnull Module module, @Nonnull DocumentMetaData document) {
			throw unused();
		}

		@Override
		public @Nonnull Document putDocument(@Nonnull Module module, @Nonnull DocumentMetaData document) {
			throw unused();
		}

		@Override
		public @Nonnull View putView(@Nonnull Customer customer, @Nonnull String uxui, @Nonnull Document document, @Nonnull ViewMetaData view) {
			throw unused();
		}

		@Override
		public @Nonnull View putView(@Nonnull String uxui, @Nonnull Document document, @Nonnull ViewMetaData view) {
			throw unused();
		}

		@Override
		public @Nonnull View putView(@Nonnull Customer customer, @Nonnull Document document, @Nonnull ViewMetaData view) {
			throw unused();
		}

		@Override
		public @Nonnull View putView(@Nonnull Document document, @Nonnull ViewMetaData view) {
			throw unused();
		}

		@Override
		public @Nonnull ActionMetaData putMetaDataAction(@Nonnull Customer customer, @Nonnull Document document, @Nonnull ActionMetaData action) {
			throw unused();
		}

		@Override
		public @Nonnull ActionMetaData putMetaDataAction(@Nonnull Document document, @Nonnull ActionMetaData action) {
			throw unused();
		}

		@Override
		public @Nonnull BizletMetaData putMetaDataBizlet(@Nonnull Customer customer, @Nonnull Document document, @Nonnull BizletMetaData bizlet) {
			throw unused();
		}

		@Override
		public @Nonnull BizletMetaData putMetaDataBizlet(@Nonnull Document document, @Nonnull BizletMetaData bizlet) {
			throw unused();
		}
	}
}
