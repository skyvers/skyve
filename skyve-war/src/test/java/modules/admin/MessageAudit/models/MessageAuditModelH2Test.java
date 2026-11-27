package modules.admin.MessageAudit.models;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.UUID;
import java.util.concurrent.Callable;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.ArgumentCaptor;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.CockpitMessages;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.cockpit.MessageAuditService;
import org.skyve.impl.cockpit.MessageLimits;
import org.skyve.impl.cockpit.MessageRow;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.service.smartclient.SmartClientGeneratorServlet;
import org.skyve.impl.web.service.smartclient.SmartClientViewRenderer;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.DataBuilder;
import org.skyve.util.OWASP;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.UserProxy.UserProxyExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.MessageAudit;
import modules.admin.domain.MessageThread;
import modules.admin.domain.MessageThreadMember;
import modules.admin.domain.UserRole;

import util.AbstractH2TestTruncate;

/**
 * Tests the message auditor's two list models over H2 with the audit service stood in for: no read (and so no log)
 * without criteria, the criteria and page passed to the service, paging by {@code endRow + 1}, thread names restricted
 * to the auditor's customer, read-only rows, and that message text, author, thread name and deleter's name stay inert
 * markup in SmartClient and PrimeFaces (escaped columns with the default sanitising, and {@code escapeHTML} in the
 * SmartClient grid's fields, which the Vue grid's column definitions are built from).
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class MessageAuditModelH2Test extends AbstractH2TestTruncate {
	private static final String OTHER_CUSTOMER = "test2";
	private static final String SCRIPT = "<img src=x onerror=alert(1)>";
	private static final List<String> TEXT_BINDINGS = List.of(MessageAudit.textPropertyName,
																MessageAudit.authorNamePropertyName,
																MessageAudit.threadNamePropertyName,
																MessageAudit.deletedByNamePropertyName);

	private final InternalCockpit cockpit = mock(InternalCockpit.class);
	private final CockpitMessages messages = mock(CockpitMessages.class);
	private final MessageAuditService audit = mock(MessageAuditService.class);

	@BeforeEach
	void standInForTheAuditService() {
		when(cockpit.messages()).thenReturn(messages);
		when(messages.audit(any(User.class))).thenReturn(audit);
		CockpitStaticSingleton.set(cockpit);
	}

	@AfterEach
	void restoreTheCockpit() {
		CockpitStaticSingleton.setDefault();
		CORE.getPersistence().newSQL("delete from ADM_MessageThread where bizCustomer = '" + OTHER_CUSTOMER + "'").execute();
		commit();
	}

	@Test
	void aSearchWithNoCriterionReadsNothingSoNothingIsLogged() throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("   ");

		Page page = fetch(searchModel(), criteria, 0, 75);

		assertEquals(List.of(), rows(page));
		assertEquals(0, page.getTotalRows());
		verifyNoInteractions(audit);
	}

	@Test
	void aGridWithNoBeanReadsNothing() throws Exception {
		ListModel<MessageAudit> model = searchModel();
		model.setStartRow(0);
		model.setEndRow(75);

		assertEquals(List.of(), rows(model.fetch()));
		verifyNoInteractions(messages);
	}

	@Test
	void aThreadModelWithNoThreadIdReadsNothing() throws Exception {
		Page page = fetch(threadModel(), MessageAudit.newInstance(), 0, 75);

		assertEquals(List.of(), rows(page));
		verifyNoInteractions(audit);
	}

	@Test
	void theSearchPassesEveryCriterionAndAsksForOneRowMoreThanThePageReaches() throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		UserProxyExtension author = proxy();
		UserProxyExtension member = proxy();
		criteria.setAuthor(author);
		criteria.setMember(member);
		criteria.setThreadId("t1");
		criteria.setCreatedFrom(new DateTime(1_700_000_000_000L));
		criteria.setCreatedTo(new DateTime(1_700_000_600_000L));
		criteria.setContaining("invoice");
		when(audit.search(any(), any(), any(), anyInt())).thenReturn(rows(76, "t1"));

		Page page = fetch(searchModel(), criteria, 0, 75);

		ArgumentCaptor<MessageAuditService.Criteria> searched = ArgumentCaptor.forClass(MessageAuditService.Criteria.class);
		verify(audit).search(searched.capture(), isNull(), isNull(), eq(76));
		assertEquals(new MessageAuditService.Criteria(author.getBizId(), member.getBizId(), "t1",
														new Timestamp(1_700_000_000_000L), new Timestamp(1_700_000_600_000L), "invoice"),
						searched.getValue());
		assertEquals(75, rows(page).size());
		assertEquals(76, page.getTotalRows(), "one more than the page reaches, so the grid asks for more");
		assertEquals("m0", rows(page).get(0).getBizId());
	}

	@Test
	void aLaterPageShowsItsRowsOfTheRowsReadFromTheStart() throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setThreadId("t1");
		when(audit.openThread(eq("t1"), isNull(), isNull(), eq(151))).thenReturn(rows(100, "t1"));

		Page page = fetch(threadModel(), criteria, 75, 150);

		assertEquals(25, rows(page).size());
		assertEquals("m75", rows(page).get(0).getBizId());
		assertEquals(100, page.getTotalRows(), "no more");
	}

	@Test
	void aPageAskedForWithNoEndReadsTheAuditPageSize() throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("x");
		when(audit.search(any(), any(), any(), anyInt())).thenReturn(rows(3, "t1"));

		Page page = fetch(searchModel(), criteria, 0, Integer.MAX_VALUE);

		verify(audit).search(any(), isNull(), isNull(), eq(MessageLimits.MAX_AUDIT_PAGE_SIZE));
		assertEquals(3, rows(page).size());
	}

	@Test
	void aRowCarriesTheMessageItsDeletionAndItsThreadsNameInTheAuditorsCustomer() throws Exception {
		MessageThread channel = thread(MessageThread.Kind.channel, "Team", null);
		MessageThread recordThread = thread(MessageThread.Kind.record, null, "Invoice 7");
		MessageThread direct = thread(MessageThread.Kind.direct, null, null);
		member(direct, user("Bob"));
		member(direct, user("Alice"));
		MessageThread theirs = thread(MessageThread.Kind.channel, "Not yours", null);
		commit();
		CORE.getPersistence().newSQL("update ADM_MessageThread set bizCustomer = '" + OTHER_CUSTOMER + "' where bizId = '" + theirs.getBizId() + "'").execute();
		commit();
		Timestamp created = new Timestamp(1_700_000_000_000L);
		Timestamp deletedAt = new Timestamp(1_700_000_100_000L);
		List<MessageRow> read = List.of(new MessageRow("m1", channel.getBizId(), "a", "Ann", "hello", null, null, null, null, null,
														created, created, true, "d", "Dee", deletedAt),
										row(2, recordThread.getBizId()),
										row(3, direct.getBizId()),
										row(4, theirs.getBizId()));
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("x");
		when(audit.search(any(), any(), any(), anyInt())).thenReturn(read);

		// as an auditor, who has no privilege on the message documents
		List<Bean> rows = rows(asRole("MessageAuditor", () -> fetch(searchModel(), criteria, 0, 75)));

		Bean first = rows.get(0);
		assertAll(() -> assertEquals("m1", first.getBizId()),
					() -> assertEquals(MessageAudit.DOCUMENT_NAME, first.getBizDocument()),
					() -> assertEquals("Team", Binder.get(first, MessageAudit.threadNamePropertyName)),
					() -> assertEquals(channel.getBizId(), Binder.get(first, MessageAudit.threadIdPropertyName)),
					() -> assertEquals("Ann", Binder.get(first, MessageAudit.authorNamePropertyName)),
					() -> assertEquals("hello", Binder.get(first, MessageAudit.textPropertyName)),
					() -> assertEquals(created, Binder.get(first, MessageAudit.createdTimePropertyName)),
					() -> assertEquals(created, Binder.get(first, MessageAudit.editedTimePropertyName)),
					() -> assertEquals(Boolean.TRUE, Binder.get(first, MessageAudit.deletedPropertyName)),
					() -> assertEquals("Dee", Binder.get(first, MessageAudit.deletedByNamePropertyName)),
					() -> assertEquals(deletedAt, Binder.get(first, MessageAudit.deletedTimePropertyName)),
					() -> assertEquals(Boolean.TRUE, Binder.get(first, MessageAudit.archivedPropertyName)),
					() -> assertEquals(Boolean.FALSE, Binder.get(rows.get(1), MessageAudit.deletedPropertyName)),
					() -> assertEquals("Invoice 7", Binder.get(rows.get(1), MessageAudit.threadNamePropertyName)),
					() -> assertEquals("Alice, Bob", Binder.get(rows.get(2), MessageAudit.threadNamePropertyName)),
					() -> assertNull(Binder.get(rows.get(3), MessageAudit.threadNamePropertyName), "another customer's thread is not named"));
	}

	@Test
	void markupInAMessageIsInertInSmartClientAndPrimeFacesRows() throws Exception {
		MessageThread channel = thread(MessageThread.Kind.channel, SCRIPT, null);
		commit();
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("img");
		ListModel<MessageAudit> model = searchModel();
		when(audit.search(any(), any(), any(), anyInt()))
			.thenReturn(List.of(new MessageRow("m1", channel.getBizId(), "a", SCRIPT, SCRIPT, null, null, null, null, null,
												new Timestamp(), null, false, "d", SCRIPT, new Timestamp())));

		List<Bean> smartClient = rows(fetch(model, criteria, 0, 75));
		OWASP.sanitiseAndEscapeListModelRows(smartClient, model.getColumns(), false);
		List<Bean> primeFaces = rows(fetch(model, criteria, 0, 75));
		OWASP.sanitiseAndEscapeListModelRows(primeFaces, model.getColumns(), true);

		List<Executable> assertions = new ArrayList<>();
		for (String binding : TEXT_BINDINGS) {
			MetaDataQueryProjectedColumn column = column(model, binding);
			assertions.add(() -> assertTrue(column.isEscape(), binding + " is escaped"));
			String sc = (String) Objects.requireNonNull(Binder.get(smartClient.get(0), binding));
			String pf = (String) Objects.requireNonNull(Binder.get(primeFaces.get(0), binding));
			assertions.add(() -> assertFalse(pf.contains("<"), binding + " in PrimeFaces: " + pf));
			assertions.add(() -> assertTrue(pf.contains("&lt;img"), binding + " in PrimeFaces shows as text: " + pf));
			if (MessageAudit.textPropertyName.equals(binding)) {
				// exactly as typed: SmartClient's grid field escapes it (theSmartClientGridsEscapeEveryTextColumn)
				assertions.add(() -> assertEquals(Sanitisation.none, column.getSanitise(), binding + " is not sanitised"));
				assertions.add(() -> assertEquals(SCRIPT, sc, binding + " in SmartClient"));
			}
			else {
				assertions.add(() -> assertEquals(new MetaDataQueryProjectedColumnImpl().getSanitise(), column.getSanitise(),
													binding + " has the default sanitising"));
				assertions.add(() -> assertFalse(sc.contains("onerror"), binding + " in SmartClient: " + sc));
			}
		}
		assertAll(assertions);
	}

	/**
	 * Pins what an auditor sees of text that looks like markup: exactly what was typed. The text column is not
	 * sanitised ({@link MessageAuditModel#TEXT_SANITISATION}) and is escaped: SmartClient is sent the text as typed and
	 * its grid field escapes it, and PrimeFaces is sent it escaped, so neither shows markup and nothing is lost.
	 */
	@Test
	void whatAnAuditorSeesOfTextThatLooksLikeMarkupIsExactlyWhatWasTyped() throws Exception {
		assertEquals(Sanitisation.none, column(searchModel(), MessageAudit.textPropertyName).getSanitise());
		List<String> typed = List.of("<script>x</script>", "email me <bob@x.com>", "a <b and c> d", SCRIPT);
		List<String> sentToPrimeFaces = List.of("&lt;script&gt;x&lt;/script&gt;",
												"email me &lt;bob@x.com&gt;",
												"a &lt;b and c&gt; d",
												"&lt;img src=x onerror=alert(1)&gt;");

		List<Executable> assertions = new ArrayList<>();
		for (int i = 0; i < typed.size(); i++) {
			String text = typed.get(i);
			String smartClient = textAsSent(text, false);
			String primeFaces = textAsSent(text, true);
			String expectedPrimeFaces = sentToPrimeFaces.get(i);
			assertions.add(() -> assertEquals(text, smartClient, text + " in SmartClient"));
			assertions.add(() -> assertEquals(expectedPrimeFaces, primeFaces, text + " in PrimeFaces"));
		}
		assertAll(assertions);
	}

	@Test
	void aReadThatReachesTheCapEndsWithANoticeThatThereMayBeMore() throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("x");
		when(audit.search(any(), any(), any(), anyInt())).thenReturn(rows(MessageLimits.MAX_AUDIT_PAGE_SIZE, "t1"));

		Page page = fetch(searchModel(), criteria, 975, 1050);

		verify(audit).search(any(), isNull(), isNull(), eq(MessageLimits.MAX_AUDIT_PAGE_SIZE));
		List<Bean> rows = rows(page);
		assertEquals(26, rows.size(), "the last 25 messages and the notice");
		assertEquals("m975", rows.get(0).getBizId());
		Bean notice = rows.get(25);
		assertEquals(MessageAuditModel.CAPPED_ROW_ID, notice.getBizId());
		assertEquals("At most 1000 messages are shown, and there may be more. Narrow the search, for example by dates, to see the others.",
						Binder.get(notice, MessageAudit.textPropertyName));
		assertEquals(MessageLimits.MAX_AUDIT_PAGE_SIZE + 1L, page.getTotalRows(), "the notice is the last row");
	}

	@Test
	void aPageOfACappedReadBeforeItsEndOrPastTheNoticeHasNoNotice() throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setThreadId("t1");
		when(audit.openThread(any(), any(), any(), anyInt())).thenReturn(rows(MessageLimits.MAX_AUDIT_PAGE_SIZE, "t1"));

		List<Bean> before = rows(fetch(threadModel(), criteria, 900, 975));
		List<Bean> past = rows(fetch(threadModel(), criteria, 1001, 1075));

		assertEquals(75, before.size());
		assertTrue(before.stream().noneMatch(row -> MessageAuditModel.CAPPED_ROW_ID.equals(row.getBizId())));
		assertEquals(List.of(), past);
	}

	@Test
	void aReadUnderTheCapHasNoNotice() throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("x");
		when(audit.search(any(), any(), any(), anyInt())).thenReturn(rows(MessageLimits.MAX_AUDIT_PAGE_SIZE - 1, "t1"));

		Page page = fetch(searchModel(), criteria, 0, Integer.MAX_VALUE);

		assertEquals(MessageLimits.MAX_AUDIT_PAGE_SIZE - 1, rows(page).size());
		assertEquals(MessageLimits.MAX_AUDIT_PAGE_SIZE - 1L, page.getTotalRows());
		assertTrue(rows(page).stream().noneMatch(row -> MessageAuditModel.CAPPED_ROW_ID.equals(row.getBizId())));
	}

	/**
	 * SmartClient escapes a grid field whose definition says {@code escapeHTML:true}; the Vue grid takes its column's
	 * {@code escape} from the same column definition and shows an escaped column as text.
	 */
	@Test
	void theSmartClientGridsEscapeEveryTextColumn() {
		Customer customer = CORE.getCustomer();
		Document document = AdminDocument.MESSAGE_AUDIT.toDocument(customer);
		View view = document.getView("desktop", customer, ViewType.edit.toString());
		SmartClientViewRenderer renderer = SmartClientGeneratorServlet.newRenderer(CORE.getUser(),
																					customer.getModule(document.getOwningModuleName()),
																					document,
																					view,
																					"desktop",
																					false);
		renderer.visit();
		String code = renderer.getCode().toString();

		Map<String, List<String>> fields = new TreeMap<>();
		Matcher matcher = Pattern.compile("\\{name:'(\\w+)'[^{}]*\\}").matcher(code);
		while (matcher.find()) {
			fields.computeIfAbsent(matcher.group(1), k -> new ArrayList<>()).add(matcher.group());
		}
		List<Executable> assertions = new ArrayList<>();
		for (String binding : TEXT_BINDINGS) {
			List<String> definitions = fields.getOrDefault(binding, List.of());
			assertions.add(() -> assertFalse(definitions.isEmpty(), binding + " has a grid field"));
			for (String definition : definitions) {
				assertions.add(() -> assertTrue(definition.contains("escapeHTML:true"), definition));
			}
		}
		assertAll(assertions);
	}

	@Test
	void theRowsCannotBeChangedRemovedOrExported() {
		ListModel<MessageAudit> model = searchModel();

		TreeMap<String, Object> values = new TreeMap<>();
		assertThrows(UnsupportedOperationException.class, () -> model.update("m1", values));
		assertThrows(UnsupportedOperationException.class, () -> model.remove("m1"));
		assertThrows(UnsupportedOperationException.class, model::iterate);
		assertNull(model.getFilter());
		assertNull(model.newFilter());
		assertTrue(model.getColumns().stream().map(MetaDataQueryProjectedColumn.class::cast).noneMatch(c -> c.isSortable() || c.isFilterable() || c.isEditable()));
		assertTrue(String.valueOf(model.getDescription()).contains("search"));
		assertTrue(String.valueOf(threadModel().getDescription()).contains("thread"));
		model.putParameter("ignored", "x");
		assertTrue(model.getProjections().containsAll(TEXT_BINDINGS));
		assertEquals(AdminDocument.MESSAGE_AUDIT.toDocument(), model.getDrivingDocument());
	}

	@SuppressWarnings("unchecked")
	static ListModel<MessageAudit> searchModel() {
		return (ListModel<MessageAudit>) (ListModel<?>) AdminDocument.MESSAGE_AUDIT.toDocument().getListModel(CORE.getCustomer(), "MessageAuditSearchModel", true);
	}

	@SuppressWarnings("unchecked")
	static ListModel<MessageAudit> threadModel() {
		return (ListModel<MessageAudit>) (ListModel<?>) AdminDocument.MESSAGE_AUDIT.toDocument().getListModel(CORE.getCustomer(), "MessageAuditThreadModel", true);
	}

	static Page fetch(ListModel<MessageAudit> model, MessageAudit criteria, int startRow, int endRow) throws Exception {
		model.setBean(criteria);
		model.setStartRow(startRow);
		model.setEndRow(endRow);
		return model.fetch();
	}

	/**
	 * The message text of one row as the list servlets send it: SmartClient's ({@code escape} false), which the
	 * client escapes, or PrimeFaces' ({@code escape} true).
	 */
	private String textAsSent(String text, boolean escape) throws Exception {
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("x");
		ListModel<MessageAudit> model = searchModel();
		when(audit.search(any(), any(), any(), anyInt()))
			.thenReturn(List.of(new MessageRow("m1", "t1", "a", "Ann", text, null, null, null, null, null,
												new Timestamp(), null, false, null, null, null)));
		List<Bean> sent = rows(fetch(model, criteria, 0, 75));
		OWASP.sanitiseAndEscapeListModelRows(sent, model.getColumns(), escape);
		return (String) Binder.get(sent.get(0), MessageAudit.textPropertyName);
	}

	private static List<Bean> rows(Page page) {
		return Objects.requireNonNull(page.getRows());
	}

	private static MetaDataQueryProjectedColumn column(ListModel<MessageAudit> model, String binding) {
		for (MetaDataQueryColumn column : model.getColumns()) {
			if (binding.equals(column.getBinding())) {
				return (MetaDataQueryProjectedColumn) column;
			}
		}
		throw new IllegalArgumentException(binding);
	}

	private static List<MessageRow> rows(int count, String threadId) {
		List<MessageRow> result = new ArrayList<>(count);
		for (int i = 0; i < count; i++) {
			result.add(row(i, threadId));
		}
		return result;
	}

	private static MessageRow row(int i, String threadId) {
		return new MessageRow("m" + i, threadId, "a", "Ann", "text " + i, null, null, null, null, null,
								new Timestamp(1_700_000_000_000L - i * 1000L), null, false, null, null, null);
	}

	private static UserProxyExtension proxy() {
		return new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER_PROXY);
	}

	private static MessageThread thread(MessageThread.Kind kind, String title, String aboutBizKey) {
		MessageThread result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_THREAD);
		result.setKind(kind);
		result.setTitle(title);
		result.setDirectKey((kind == MessageThread.Kind.direct) ? UUID.randomUUID().toString() : null);
		result.setAboutModuleName(null);
		result.setAboutDocumentName(null);
		result.setAboutBizId((kind == MessageThread.Kind.record) ? UUID.randomUUID().toString() : null);
		result.setAboutBizKey(aboutBizKey);
		return CORE.getPersistence().save(result);
	}

	private static MessageThreadMember member(MessageThread thread, UserExtension user) {
		MessageThreadMember result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_THREAD_MEMBER);
		result.setThreadId(thread.getBizId());
		result.setUserId(user.getBizId());
		return CORE.getPersistence().save(result);
	}

	static UserExtension user(String contactName) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(contactName.toLowerCase() + System.nanoTime());
		Objects.requireNonNull(result.getContact()).setName(contactName);
		result.setDataGroup(null);
		// a role rather than the fixture's groups, whose random names can repeat
		result.getGroups().clear();
		result.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		result.addRolesElement(role);
		return CORE.getPersistence().save(result);
	}

	/**
	 * Does some work as a user with one admin role, as in a request, then goes back to the persistence's user.
	 */
	private static <T> T asRole(String roleName, Callable<T> work) throws Exception {
		Module admin = CORE.getCustomer().getModule("admin");
		UserImpl user = new UserImpl();
		user.setCustomerName(CUSTOMER);
		user.setName("role-" + roleName);
		user.setId(UUID.randomUUID().toString());
		user.addRole((RoleImpl) Objects.requireNonNull(admin.getRole(roleName)));
		Objects.requireNonNull(ProvidedRepositoryFactory.get()).resetMenus(user);
		AbstractPersistence persistence = AbstractPersistence.get();
		User original = persistence.getUser();
		persistence.setUser(user);
		try {
			return work.call();
		}
		finally {
			persistence.setUser(original);
		}
	}

	private static void commit() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}
}
