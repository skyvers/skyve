package modules.admin.MessageChannelList.models;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.TreeMap;
import java.util.UUID;
import java.util.concurrent.Callable;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.MessageChannelList;
import modules.admin.domain.MessageThread;
import modules.admin.domain.MessageThreadMember;
import modules.admin.domain.UserRole;

import util.AbstractH2TestTruncate;

/**
 * Tests the administrators' channel list over H2: only the customer's channels, newest first, paged, with the owner,
 * the member count and the members' names (sorted, cut at 200 characters, a member whose user is gone counted but not
 * named), escaped columns, and no message, edit, removal or export.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class MessageChannelListModelH2Test extends AbstractH2TestTruncate {
	private static final String OTHER_CUSTOMER = "test2";

	@AfterEach
	void removeTheOtherCustomersRows() {
		Persistence p = CORE.getPersistence();
		p.newSQL("delete from ADM_MessageThread where bizCustomer = '" + OTHER_CUSTOMER + "'").execute();
		p.newSQL("delete from ADM_MessageThreadMember where bizCustomer = '" + OTHER_CUSTOMER + "'").execute();
		commit();
	}

	@Test
	void theCustomersChannelsAreListedNewestFirstWithTheirOwnerAndMembers() throws Exception {
		UserExtension alice = user("Alice");
		UserExtension bob = user("Bob");
		MessageThread older = channel("Older", alice, new Timestamp(1_700_000_000_000L));
		member(older, alice);
		member(older, bob);
		member(older, null);
		MessageThread newer = channel("<b>Newer</b>", bob, new Timestamp(1_700_000_600_000L));
		member(newer, bob);
		MessageThread empty = channel("Empty", alice, new Timestamp(1_600_000_000_000L));
		direct(alice, bob);
		MessageThread theirs = channel("Theirs", alice, new Timestamp(1_800_000_000_000L));
		member(theirs, alice);
		commit();
		toOtherCustomer(theirs);

		// as a security administrator, who has no privilege on the message documents
		Page page = asRole("SecurityAdministrator", () -> fetch(0, 75));

		List<Bean> rows = rows(page);
		assertEquals(3, page.getTotalRows(), "channels only, of this customer only");
		assertAll(() -> assertEquals(List.of(newer.getBizId(), older.getBizId(), empty.getBizId()), rows.stream().map(Bean::getBizId).toList()),
					() -> assertEquals("<b>Newer</b>", Binder.get(rows.get(0), MessageChannelList.titlePropertyName)),
					() -> assertEquals("Bob", Binder.get(rows.get(0), MessageChannelList.ownerNamePropertyName)),
					() -> assertEquals(Integer.valueOf(1), Binder.get(rows.get(0), MessageChannelList.memberCountPropertyName)),
					() -> assertEquals("Alice", Binder.get(rows.get(1), MessageChannelList.ownerNamePropertyName)),
					() -> assertEquals(Integer.valueOf(3), Binder.get(rows.get(1), MessageChannelList.memberCountPropertyName),
										"a member whose user is gone is counted"),
					() -> assertEquals("Alice, Bob", Binder.get(rows.get(1), MessageChannelList.memberNamesPropertyName)),
					() -> assertEquals(new Timestamp(1_700_000_000_000L), Binder.get(rows.get(1), MessageChannelList.createdTimePropertyName)),
					() -> assertEquals(Integer.valueOf(0), Binder.get(rows.get(2), MessageChannelList.memberCountPropertyName)),
					() -> assertNull(Binder.get(rows.get(2), MessageChannelList.memberNamesPropertyName)),
					() -> assertNull(Binder.get(rows.get(2), MessageChannelList.ownerNamePropertyName), "an owner who is not a member is not named"),
					() -> assertEquals(MessageChannelList.DOCUMENT_NAME, rows.get(0).getBizDocument()));
	}

	@Test
	void aPageOfChannelsIsTheRowsAskedFor() throws Exception {
		UserExtension alice = user("Alice");
		List<String> ids = new ArrayList<>();
		for (int i = 0; i < 5; i++) {
			ids.add(channel("Channel " + i, alice, new Timestamp(1_700_000_000_000L - i * 1000L)).getBizId());
		}
		commit();

		Page page = fetch(1, 3);

		assertEquals(ids.subList(1, 3), rows(page).stream().map(Bean::getBizId).toList());
		assertEquals(5, page.getTotalRows());
		assertEquals(List.of(), rows(fetch(3, 3)));
		assertEquals(List.of(), rows(fetch(5, 10)), "past the last channel");
	}

	/**
	 * A request with no end row (SmartClient sends the largest int) reads one page of at most
	 * {@link MessageChannelListModel#MAX_PAGE_SIZE} channels, not every channel; the total still counts them all.
	 */
	@Test
	void aPageAskedForWithNoEndReadsAtMostThePageSize() throws Exception {
		MessageThread first = channel("Channel 0", user("Owner"), new Timestamp(1_700_000_000_000L));
		commit();
		int more = MessageChannelListModel.MAX_PAGE_SIZE;
		CORE.getPersistence().newSQL("insert into ADM_MessageThread (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, " +
											"kind, title, createdTime, lastMessageTime, aboutDeleted) " +
										"select concat('more-', x), 0, t.bizLock, t.bizKey, t.bizCustomer, t.bizUserId, " +
											"t.kind, t.title, t.createdTime, t.lastMessageTime, false " +
										"from ADM_MessageThread t, system_range(1, " + more + ") " +
										"where t.bizId = '" + first.getBizId() + "'")
							.execute();
		commit();

		Page page = fetch(0, Integer.MAX_VALUE);

		assertEquals(MessageChannelListModel.MAX_PAGE_SIZE, rows(page).size());
		assertEquals(MessageChannelListModel.MAX_PAGE_SIZE + 1L, page.getTotalRows());
	}

	@Test
	void manyMembersNamesAreCutAt200Characters() throws Exception {
		UserExtension owner = user("Owner");
		MessageThread channel = channel("Big", owner, new Timestamp());
		for (int i = 0; i < 30; i++) {
			member(channel, user("Member number " + (10 + i)));
		}
		commit();

		String names = (String) Objects.requireNonNull(Binder.get(rows(fetch(0, 75)).get(0), MessageChannelList.memberNamesPropertyName));

		assertEquals(MessageChannelListModel.MEMBER_NAMES_LENGTH, names.length());
		assertTrue(names.startsWith("Member number 10, Member number 11"), names);
		assertTrue(names.endsWith("…"), names);
	}

	@Test
	void theListIsReadOnlyAndEscaped() {
		ListModel<MessageChannelList> model = model();

		TreeMap<String, Object> values = new TreeMap<>();
		assertThrows(UnsupportedOperationException.class, () -> model.update("t1", values));
		assertThrows(UnsupportedOperationException.class, () -> model.remove("t1"));
		assertThrows(UnsupportedOperationException.class, model::iterate);
		assertNull(model.getFilter());
		assertNull(model.newFilter());
		model.putParameter("ignored", "x");
		for (MetaDataQueryColumn column : model.getColumns()) {
			MetaDataQueryProjectedColumn projected = (MetaDataQueryProjectedColumn) column;
			assertTrue(projected.isEscape(), column.getBinding());
			assertTrue(! (projected.isSortable() || projected.isFilterable() || projected.isEditable()), column.getBinding());
		}
		assertEquals(5, model.getColumns().size());
		assertTrue(model.getProjections().contains(MessageChannelList.memberNamesPropertyName));
		assertEquals(AdminDocument.MESSAGE_CHANNEL_LIST.toDocument(), model.getDrivingDocument());
		assertTrue(String.valueOf(model.getDescription()).contains("channels"));
	}

	@SuppressWarnings("unchecked")
	private static ListModel<MessageChannelList> model() {
		return (ListModel<MessageChannelList>) (ListModel<?>) AdminDocument.MESSAGE_CHANNEL_LIST.toDocument()
																	.getListModel(CORE.getCustomer(), "MessageChannelListModel", true);
	}

	private static Page fetch(int startRow, int endRow) throws Exception {
		ListModel<MessageChannelList> model = model();
		model.setStartRow(startRow);
		model.setEndRow(endRow);
		return model.fetch();
	}

	private static List<Bean> rows(Page page) {
		return Objects.requireNonNull(page.getRows());
	}

	private static MessageThread channel(String title, UserExtension owner, Timestamp created) {
		MessageThread result = thread(MessageThread.Kind.channel);
		result.setTitle(title);
		result.setOwnerUserId(owner.getBizId());
		result.setCreatedTime(created);
		return CORE.getPersistence().save(result);
	}

	private static void direct(UserExtension a, UserExtension b) {
		MessageThread result = thread(MessageThread.Kind.direct);
		result.setDirectKey(a.getBizId() + ':' + b.getBizId());
		result = CORE.getPersistence().save(result);
		member(result, a);
		member(result, b);
	}

	private static MessageThread thread(MessageThread.Kind kind) {
		MessageThread result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_THREAD);
		result.setKind(kind);
		result.setTitle(null);
		result.setOwnerUserId(null);
		result.setDirectKey(null);
		result.setAboutModuleName(null);
		result.setAboutDocumentName(null);
		result.setAboutBizId(null);
		result.setAboutBizKey(null);
		return result;
	}

	/**
	 * Makes a member of a thread; a {@code null} user stands for one whose user no longer exists.
	 */
	private static MessageThreadMember member(MessageThread thread, UserExtension user) {
		MessageThreadMember result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_THREAD_MEMBER);
		result.setThreadId(thread.getBizId());
		result.setUserId((user == null) ? UUID.randomUUID().toString() : user.getBizId());
		return CORE.getPersistence().save(result);
	}

	private static UserExtension user(String contactName) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName("u" + System.nanoTime());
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

	private static void toOtherCustomer(MessageThread thread) {
		Persistence p = CORE.getPersistence();
		p.newSQL("update ADM_MessageThread set bizCustomer = '" + OTHER_CUSTOMER + "' where bizId = '" + thread.getBizId() + "'").execute();
		p.newSQL("update ADM_MessageThreadMember set bizCustomer = '" + OTHER_CUSTOMER + "' where threadId = '" + thread.getBizId() + "'").execute();
		commit();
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
