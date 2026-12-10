package org.skyve.impl.metadata.view;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.lang.reflect.Modifier;
import java.net.URL;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.view.ActionAvailability.Offer;
import org.skyve.impl.metadata.view.ViewGuard.Cell;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.metadata.view.ViewGuard.Grid;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.metadata.view.ViewGuard.Zoomable;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.web.WebContext;

import modules.admin.domain.Configuration;
import modules.admin.domain.Group;
import modules.kitchensink.AgentGridFixture.AgentGridFixtureBizlet;
import modules.kitchensink.AgentGridFixture.actions.HumanAction;
import modules.kitchensink.AgentGridFixture.actions.LookupAdded;
import modules.kitchensink.AgentGridFixture.actions.LookupEdited;
import modules.kitchensink.AgentGridFixture.actions.NeverAction;
import modules.kitchensink.AgentGridFixture.actions.NoteSelection;
import modules.kitchensink.AgentGridFixtureRow.AgentGridFixtureRowBizlet;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureLine;
import modules.kitchensink.domain.AgentGridFixtureRow;
import jakarta.annotation.Nullable;
import util.AbstractH2Test;

/**
 * Tests {@link ViewGuard}, {@link ActionAvailability}'s frame and grid answers and {@link AgentPolicy} against the real
 * repository: a field in an admin view's component, the kitchen sink agent grid fixture the engine is tested with, and
 * the agent policies of admin and fixture actions, Java and metadata, as the customer resolves them.
 */
@SuppressWarnings("static-method") // JUnit test methods
class ViewGuardH2Test extends AbstractH2Test {
	private static final String UXUI = "desktop";

	/**
	 * A named component's fields are found by their own bindings, and a bound component's by its binding followed by
	 * theirs, as the renderers send them.
	 */
	@Test
	void aFieldInAnAdminComponentIsFoundByTheGuard() {
		Group group = Group.newInstance();
		Configuration configuration = Configuration.newInstance();
		ViewGuard groupGuard = guard(Group.MODULE_NAME, Group.DOCUMENT_NAME, group);
		ViewGuard configurationGuard = guard(Configuration.MODULE_NAME, Configuration.DOCUMENT_NAME, configuration);
		Field name = groupGuard.getField(Group.namePropertyName);
		Field roles = groupGuard.getField(Group.rolesPropertyName);
		Field minLength = configurationGuard.getField(Configuration.passwordMinLengthPropertyName);
		Field environment = configurationGuard.getField(Configuration.startupPropertyName + ".environmentIdentifier");
		assertAll(() -> assertNotNull(name, "Group's _groupCreator component"),
					() -> assertTrue(Objects.requireNonNull(name).isVisible()),
					() -> assertNotNull(roles, "Group's _groupCreator component's list membership"),
					() -> assertNotNull(minLength, "Configuration's _tabGeneral component"),
					() -> assertNotNull(environment, "Configuration's component bound to startup"));
	}

	/**
	 * The agent grid fixture's grids offer what its documentation says: a Rows grid that adds, zooms and removes until
	 * Lock Rows is set, an inline Lines grid whose Code cannot be edited and which has a secret column, three list
	 * grids on one query (the third continuing the conversation), and a tree grid of nodes.
	 */
	@Test
	void theAgentGridFixturesGridsAndCellsOfferWhatItsDocumentationSays() {
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		fixture.setKind(AgentGridFixture.Kind.travel);
		AgentGridFixtureLine line = AgentGridFixtureLine.newInstance();
		fixture.addLinesElement(line);
		String lineBinding = AgentGridFixture.linesPropertyName + "ElementById(" + line.getBizId() + ").";
		ViewGuard open = fixtureGuard(fixture);
		List<String> names = new ArrayList<>();
		for (Grid grid : open.getGrids()) {
			names.add(grid.getName());
		}
		Grid rows = Objects.requireNonNull(open.getGrid(AgentGridFixture.rowsPropertyName));
		Grid lines = Objects.requireNonNull(open.getGrid(AgentGridFixture.linesPropertyName));
		Grid conversation = Objects.requireNonNull(open.getGrid("qAgentFixtureCategories#3"));
		Cell lineName = Objects.requireNonNull(open.getCell(lineBinding + AgentGridFixtureLine.namePropertyName));
		Cell lineCode = Objects.requireNonNull(open.getCell(lineBinding + AgentGridFixtureLine.codePropertyName));
		fixture.setLockRows(Boolean.TRUE);
		Grid lockedRows = Objects.requireNonNull(fixtureGuard(fixture).getGrid(AgentGridFixture.rowsPropertyName));
		assertAll(() -> assertEquals(List.of("rows", "lines", "qAgentFixtureCategories", "qAgentFixtureCategories#2", "qAgentFixtureCategories#3",
												"qConditionsFixtureNodes"),
										names),
					() -> assertEquals(Grid.Kind.TREE_GRID, Objects.requireNonNull(open.getGrid("qConditionsFixtureNodes")).getKind()),
					() -> assertTrue(conversation.isContinueConversation()),
					() -> assertNull(conversation.refuse(Grid.Operation.ZOOM)),
					() -> assertNotNull(lines.getColumn(AgentGridFixtureLine.pinPropertyName), "the secret PIN column"),
					() -> assertNull(rows.refuse(Grid.Operation.ADD)),
					() -> assertNull(rows.refuse(Grid.Operation.ZOOM)),
					() -> assertNull(rows.refuse(Grid.Operation.REMOVE)),
					() -> assertNull(rows.refuse(Grid.Operation.SELECT)),
					() -> assertEquals(Refusal.NOT_ON_VIEW, rows.refuse(Grid.Operation.EDIT), "Rows is not inline"),
					() -> assertEquals(AgentGridFixture.selectedRowIdPropertyName, rows.getSelectedIdBinding()),
					() -> assertEquals(List.of("NoteSelection"), serverActions(rows.getSelectedActions())),
					() -> assertEquals(Refusal.DISABLED, lockedRows.refuse(Grid.Operation.REMOVE), "Lock Rows"),
					() -> assertNull(lockedRows.refuse(Grid.Operation.ADD), "Lock Rows locks only Remove"),
					() -> assertNull(lines.refuse(Grid.Operation.EDIT)),
					() -> assertEquals(List.of("HumanAction"), serverActions(lines.getSelectedActions())),
					() -> assertNull(lineName.field().refuseSet(false)),
					() -> assertEquals(Refusal.DISABLED, lineCode.field().refuseSet(false), "Code is not editable"),
					() -> assertEquals(List.of("NeverAction"),
										serverActions(Objects.requireNonNull(open.getGrid("qAgentFixtureCategories#2")).getSelectedActions())));
	}

	/**
	 * The agent grid fixture's Name is in a component, its Category lookup has Edit and New and server handlers, and
	 * its zoomIn is refused while Category is empty.
	 */
	@Test
	void theAgentGridFixturesComponentLookupAndZoomOfferWhatItsDocumentationSays() {
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		ViewGuard open = fixtureGuard(fixture);
		Field category = Objects.requireNonNull(open.getField(AgentGridFixture.categoryPropertyName));
		Zoomable emptyZoom = Objects.requireNonNull(open.getZoomable(AgentGridFixture.categoryPropertyName));
		fixture.setCategory(AgentFixtureCategory.newInstance());
		Zoomable fullZoom = Objects.requireNonNull(fixtureGuard(fixture).getZoomable(AgentGridFixture.categoryPropertyName));
		assertAll(() -> assertNull(refuseSet(open, AgentGridFixture.namePropertyName), "Name, in the _agentGridName component"),
					() -> assertNull(category.refuseEdit()),
					() -> assertNull(category.refuseAdd()),
					() -> assertEquals(List.of("LookupEdited"), serverActions(category.getEditedActions())),
					() -> assertEquals(List.of("LookupAdded"), serverActions(category.getAddedActions())),
					() -> assertEquals(Refusal.DISABLED, emptyZoom.refuseZoomIn(), "no category yet"),
					() -> assertNull(fullZoom.refuseZoomIn()));
	}

	/**
	 * At the root the fixture offers OK and Cancel, not ZoomOut or Remove; zoomed into a row, the row's view offers
	 * ZoomOut and Remove, not OK or Cancel.
	 */
	@Test
	void theFixtureOffersFrameActionsByItsFrame() {
		User user = CORE.getUser();
		Customer customer = user.getCustomer();
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		AgentGridFixtureRow row = AgentGridFixtureRow.newInstance();
		fixture.addRowsElement(row);
		Document fixtureDocument = document(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME);
		View fixtureView = fixtureDocument.getView(UXUI, customer, ViewType.edit.toString());
		Document rowDocument = document(AgentGridFixtureRow.MODULE_NAME, AgentGridFixtureRow.DOCUMENT_NAME);
		View rowView = rowDocument.getView(UXUI, customer, ViewType.edit.toString());
		assertAll(() -> assertEquals(Offer.ENABLED, ActionAvailability.frameOffer(user, fixtureDocument, fixtureView, UXUI, fixture, ImplicitActionName.OK, false)),
					() -> assertEquals(Offer.ENABLED, ActionAvailability.frameOffer(user, fixtureDocument, fixtureView, UXUI, fixture, ImplicitActionName.Cancel, false)),
					() -> assertEquals(Offer.NONE, ActionAvailability.frameOffer(user, fixtureDocument, fixtureView, UXUI, fixture, ImplicitActionName.ZoomOut, false)),
					() -> assertEquals(Offer.NONE, ActionAvailability.frameOffer(user, fixtureDocument, fixtureView, UXUI, fixture, ImplicitActionName.Remove, false)),
					() -> assertEquals(Offer.ENABLED, ActionAvailability.frameOffer(user, rowDocument, rowView, UXUI, row, ImplicitActionName.ZoomOut, true)),
					() -> assertEquals(Offer.ENABLED, ActionAvailability.frameOffer(user, rowDocument, rowView, UXUI, row, ImplicitActionName.Remove, true)),
					() -> assertEquals(Offer.NONE, ActionAvailability.frameOffer(user, rowDocument, rowView, UXUI, row, ImplicitActionName.OK, true)));
	}

	/**
	 * Each hook of the fixture counts on the fixture: the row bizlet's Add, Edit, Remove and ZoomOut (with or without
	 * the parent bean given), the fixture bizlet's OK, and each action; other implicit actions count nothing.
	 */
	@Test
	void theFixturesHooksCountWhatRan() throws Exception {
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		AgentGridFixtureRow row = AgentGridFixtureRow.newInstance();
		fixture.addRowsElement(row);
		WebContext webContext = mock(WebContext.class);
		AgentGridFixtureRowBizlet rowBizlet = new AgentGridFixtureRowBizlet();
		rowBizlet.preExecute(ImplicitActionName.Add, row, fixture, webContext);
		rowBizlet.preExecute(ImplicitActionName.Edit, row, fixture, webContext);
		rowBizlet.preExecute(ImplicitActionName.Remove, row, null, webContext);
		rowBizlet.preExecute(ImplicitActionName.ZoomOut, row, null, webContext);
		rowBizlet.preExecute(ImplicitActionName.Save, row, fixture, webContext);
		AgentGridFixtureBizlet fixtureBizlet = new AgentGridFixtureBizlet();
		fixtureBizlet.preExecute(ImplicitActionName.OK, fixture, null, webContext);
		fixtureBizlet.preExecute(ImplicitActionName.Save, fixture, null, webContext);
		new HumanAction().execute(fixture, webContext);
		new NeverAction().execute(fixture, webContext);
		new NoteSelection().execute(fixture, webContext);
		new LookupEdited().execute(fixture, webContext);
		new LookupAdded().execute(fixture, webContext);
		Integer one = Integer.valueOf(1);
		assertAll(() -> assertEquals(one, fixture.getAddCount()),
					() -> assertEquals(one, fixture.getEditCount()),
					() -> assertEquals(one, fixture.getRemoveCount()),
					() -> assertEquals(one, fixture.getZoomOutCount()),
					() -> assertEquals(one, fixture.getOkCount()),
					() -> assertEquals(one, fixture.getHumanCount()),
					() -> assertEquals(one, fixture.getNeverCount()),
					() -> assertEquals(one, fixture.getSelectedCount()),
					() -> assertEquals(one, fixture.getLookupEditedCount()),
					() -> assertEquals(one, fixture.getLookupAddedCount()));
	}

	/**
	 * The agent policy of an action as the customer resolves it: each admin action that is not {@code allow}, the
	 * fixture's Java and metadata actions, and actions that say nothing ({@code allow}).
	 */
	@Test
	void anActionsPolicyIsReadFromTheActionTheCustomerResolves() {
		List<String> never = List.of("admin.DataMaintenance.Truncate",
									"admin.DataMaintenance.TruncateAuditLog",
									"admin.DataMaintenance.Drop",
									"admin.DataMaintenance.Create",
									"admin.DataMaintenance.Sync",
									"admin.ControlPanel.DeleteTestData",
									"admin.ControlPanel.GenerateTestData",
									"admin.ControlPanel.SwapCustomer",
									"admin.ControlPanel.ExecuteQuery",
									"admin.ControlPanel.ExecuteSAIL",
									"admin.Startup.SaveChanges",
									"admin.Tag.BulkDocumentAction",
									"admin.ReportDataset.TestQuery",
									"admin.DocumentCreator.Submit",
									"admin.AgentToken.Issue",
									"kitchensink.AgentGridFixture.NeverAction",
									"kitchensink.AgentGridFixture.MetaNever");
		List<String> human = List.of("admin.DataMaintenance.Restore",
									"admin.DataMaintenance.DeleteBackup",
									"admin.DataMaintenance.Backup",
									"admin.DataMaintenance.DropIndexing",
									"admin.DataMaintenance.Reindex",
									"admin.DataMaintenance.ReindexData",
									"admin.DataMaintenance.ReindexContent",
									"admin.DataMaintenance.RefreshDocumentTuples",
									"admin.DataMaintenance.CollectContentGarbage",
									"admin.Communication.SendNow",
									"admin.Communication.TestSend",
									"admin.Communication.CreateFiles",
									"admin.Communication.DeleteBatch",
									"admin.UserList.InviteUsers",
									"admin.UserList.CreateUsers",
									"admin.User.ResendActivation",
									"admin.User.SignOutEverywhere",
									"admin.User.GeneratePassword",
									"admin.SelfRegistration.ResendActivation",
									"admin.Job.CancelJob",
									"admin.Job.RerunJob",
									"admin.Jobs.DeleteCompletedJobs",
									"admin.MonitoringDashboard.Purge",
									"admin.ControlPanel.EvictFromCache",
									"admin.ControlPanel.EvictSelectedCache",
									"admin.ControlPanel.StopOrStartSelectedCache",
									"admin.Tag.Clear",
									"admin.Tag.TagAll",
									"admin.Tag.PerformCombination",
									"admin.Configuration.SendMail",
									"admin.JobSchedule.RunJobNow",
									"admin.UserAccount.SignOutOtherSessions",
									"admin.ImportExport.RunImport",
									"admin.ChangePassword.MakePasswordChange",
									"admin.SelfRegistration.Register",
									"kitchensink.AgentGridFixture.HumanAction",
									"kitchensink.AgentGridFixture.MetaHuman");
		List<String> allow = List.of("kitchensink.AgentGridFixture.NoteSelection",
										"kitchensink.AgentFixture.MarkReviewed",
										"kitchensink.AgentGridFixture.MetaAllow",
										"admin.Communication.BatchSelected");
		List<Executable> checks = new ArrayList<>();
		for (String key : never) {
			checks.add(() -> assertEquals(AgentPolicy.never, policy(key), key));
		}
		for (String key : human) {
			checks.add(() -> assertEquals(AgentPolicy.human, policy(key), key));
		}
		for (String key : allow) {
			checks.add(() -> assertEquals(AgentPolicy.allow, policy(key), key));
		}
		assertAll(checks);
	}

	/**
	 * Every server-side action of the admin module, Java or metadata, as the customer resolves it, has a policy other
	 * than {@code allow} or is on the reviewed list of {@code allow} actions ({@link #reviewedAllowAdminActions()}), and
	 * every action on that list exists and is {@code allow}, so a new admin action cannot be added without someone
	 * deciding its agent policy.
	 */
	@Test
	void everyAdminServerSideActionHasAPolicyOrIsReviewedAllow() throws Exception {
		Map<String, String> reviewed = reviewedAllowAdminActions();
		List<String> found = new ArrayList<>();
		List<Executable> checks = new ArrayList<>();
		for (String key : adminServerSideActions()) {
			found.add(key);
			AgentPolicy policy = policy(key);
			if (reviewed.containsKey(key)) {
				checks.add(() -> assertEquals(AgentPolicy.allow, policy, key + " is on the reviewed allow list but is " + policy));
			}
			else {
				checks.add(() -> assertNotEquals(AgentPolicy.allow, policy, key + " is allow but not on the reviewed allow list"));
			}
		}
		for (String key : reviewed.keySet()) {
			checks.add(() -> assertTrue(found.contains(key), key + " is on the reviewed allow list but is not an admin action"));
		}
		checks.add(() -> assertTrue(found.size() > reviewed.size(), "the admin actions were found: " + found));
		assertAll(checks);
	}

	/**
	 * Returns the admin module's server-side actions, as {@code admin.Document.Action}: its concrete action classes and
	 * its metadata actions, found under {@code modules/admin/<Document>/actions} in every class path root (main and
	 * test classes both hold the package).
	 */
	private static List<String> adminServerSideActions() throws Exception {
		Set<String> result = new TreeSet<>();
		Enumeration<URL> roots = Thread.currentThread().getContextClassLoader().getResources("modules/admin");
		while (roots.hasMoreElements()) {
			Path adminPath = Path.of(roots.nextElement().toURI());
			try (Stream<Path> paths = Files.walk(adminPath)) {
				for (Path path : paths.toList()) {
					String key = adminServerSideAction(adminPath.relativize(path));
					if (key != null) {
						result.add(key);
					}
				}
			}
		}
		return new ArrayList<>(result);
	}

	/**
	 * Returns {@code admin.Document.Action} when the path, relative to {@code modules/admin}, is a concrete server-side
	 * action class of the form {@code <Document>/actions/<Class>.class} or a metadata action of the form
	 * {@code <Document>/actions/<Action>.xml}, else null.
	 */
	private static @Nullable String adminServerSideAction(Path relative) throws ClassNotFoundException {
		String fileName = relative.getFileName().toString();
		if ((relative.getNameCount() == 3) && "actions".equals(relative.getName(1).toString())) {
			String documentName = relative.getName(0).toString();
			String prefix = Group.MODULE_NAME + '.' + documentName + '.';
			if (fileName.endsWith(".xml")) {
				return prefix + fileName.substring(0, fileName.length() - ".xml".length());
			}
			if (fileName.endsWith(".class") && (fileName.indexOf('$') < 0)) {
				String className = fileName.substring(0, fileName.length() - ".class".length());
				Class<?> type = Class.forName("modules.admin." + documentName + ".actions." + className);
				if (ServerSideAction.class.isAssignableFrom(type) && (! Modifier.isAbstract(type.getModifiers()))) {
					return prefix + className;
				}
			}
		}
		return null;
	}

	/**
	 * Returns the admin server-side actions reviewed and left {@code allow} (the 1b rule applies to them), each with
	 * why.
	 * Upload, download, BizImport and BizExport actions are not server-side actions; the engine refuses them by kind.
	 */
	private static Map<String, String> reviewedAllowAdminActions() {
		Map<String, String> result = new TreeMap<>();
		result.put("admin.Communication.AddUnsubscribeLink", "edits the communication's own text");
		result.put("admin.Communication.BatchSelected", "a metadata selection handler that sets the communication's own refresh flag");
		result.put("admin.Communication.GetCount", "counts the recipients; changes nothing");
		result.put("admin.Communication.GetResults", "shows the batch's results in test mode; sends nothing");
		result.put("admin.ControlPanel.CacheStats", "reads cache statistics");
		result.put("admin.ControlPanel.GenerateMenuSAIL", "generates SAIL text into the view (DevOps; may be removed)");
		result.put("admin.ControlPanel.GenerateModuleSAIL", "generates SAIL text into the view (DevOps; may be removed)");
		result.put("admin.ControlPanel.StartSAILRecording", "records this session only, and needs an HTTP request");
		result.put("admin.ControlPanel.StopSAILRecording", "ends this session's recording, and needs an HTTP request");
		result.put("admin.DataMaintenance.BackupSelected", "a selection handler that updates the view");
		result.put("admin.DataMaintenance.CheckAuditMatches", "reports audit mismatches; changes nothing");
		result.put("admin.DataMaintenance.CheckContent", "reports invalid content links; changes nothing");
		result.put("admin.DataMaintenance.ContentSelected", "a selection handler that updates the view");
		result.put("admin.DataMaintenance.RefreshBackupList", "re-reads the backup folder");
		result.put("admin.DocumentCreator.UpdatePreview", "renders a preview; writes nothing");
		result.put("admin.HeapDumpList.SelectedHeapDump", "a selection handler that updates the view");
		result.put("admin.ImportExport.ClearImport", "clears the uploaded file from the import record itself");
		result.put("admin.ImportExport.ResetColumns", "regenerates the import record's own column definitions");
		result.put("admin.Jobs.Refresh", "re-reads the scheduler's state");
		result.put("admin.MessageAudit.OpenThread", "applies the thread id to the view; changes nothing");
		result.put("admin.MessageAudit.Search", "applies the search criteria to the view; changes nothing");
		result.put("admin.MonitoringDashboard.Save", "saves the dashboard's own settings");
		result.put("admin.ReportTemplate.AddUserToEmail", "edits the template's own distribution list");
		result.put("admin.ReportTemplate.Back", "wizard navigation");
		result.put("admin.ReportTemplate.CopyReport", "copies a template, which can be deleted again");
		result.put("admin.ReportTemplate.Next", "wizard navigation");
		result.put("admin.Snapshot.CopySnapshotToUser", "copies a snapshot to another user; undoable, not destructive");
		result.put("admin.Snapshots.Reorder", "reorders the user's own snapshots");
		result.put("admin.Startup.Dismiss", "dismisses the startup prompt");
		result.put("admin.Tag.CopyTagToUser", "copies a tag to another user; undoable, not destructive");
		result.put("admin.Tag.PrepareExplanation", "writes an explanation of a tag combination; changes no tagged data");
		result.put("admin.User.Back", "wizard navigation");
		result.put("admin.User.Check", "searches for candidate contacts for the wizard");
		result.put("admin.User.GenerateUniqueUserName", "suggests a user name in the wizard");
		result.put("admin.User.New", "wizard navigation to a new contact");
		result.put("admin.User.Next", "wizard navigation");
		result.put("admin.UserCandidateContact.Select", "applies a candidate contact to the wizard");
		result.put("admin.UserDashboard.UpdateMyDetails", "saves the user's own contact details, as the form would");
		return result;
	}

	/** Returns the agent policy of the action the customer resolves for {@code module.Document.Action}. */
	private static AgentPolicy policy(String key) {
		String[] parts = key.split("\\.");
		Customer customer = CORE.getUser().getCustomer();
		return document(parts[0], parts[1]).getServerSideAction(customer, parts[2], true).getAgentPolicy();
	}

	/** Decides a set of a field, which must be on the view, as the engine does. */
	private static Refusal refuseSet(ViewGuard guard, String binding) {
		return Objects.requireNonNull(guard.getField(binding), binding).refuseSet(false);
	}

	/** Guards the agent grid fixture's edit view for a fixture. */
	private static ViewGuard fixtureGuard(AgentGridFixture fixture) {
		return guard(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME, fixture);
	}

	/** Guards a document's edit view for a bean, as the current user sees it. */
	private static ViewGuard guard(String moduleName, String documentName, Bean bean) {
		User user = CORE.getUser();
		Document document = document(moduleName, documentName);
		View view = document.getView(UXUI, user.getCustomer(), ViewType.edit.toString());
		return ViewGuard.guard(user, document, view, UXUI, bean);
	}

	private static Document document(String moduleName, String documentName) {
		Customer customer = CORE.getUser().getCustomer();
		return customer.getModule(moduleName).getDocument(customer, documentName);
	}

	/** Returns the action names of the server event actions among a handler's actions, in order. */
	private static List<String> serverActions(List<EventAction> actions) {
		List<String> result = new ArrayList<>();
		for (EventAction action : actions) {
			if (action instanceof ServerSideActionEventAction server) {
				result.add(server.getActionName());
			}
		}
		return result;
	}
}
