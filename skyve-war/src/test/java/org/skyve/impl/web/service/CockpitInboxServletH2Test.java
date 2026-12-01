package org.skyve.impl.web.service;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxLink;
import org.skyve.cockpit.InboxPage;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.CockpitMessages;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.UserAgent;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.UserAccess;

import util.AbstractCockpitServletH2Test;

/**
 * Tests the inbox's calls of {@link CockpitServlet}, {@code GET inbox} and {@code GET inbox/items}, and the inbox's
 * part of {@code GET counts}, through the real servlet and the real cockpit service as real {@code admin.BasicUser}
 * users: who is refused (with no provider called), the JSON shapes, the statuses, the links the servlet checks and
 * builds, and that a provider's failure never fails the request.
 */
@SuppressWarnings({"java:S5960", "java:S1192"}) // assertions and repeated JSON keys are test-only
class CockpitInboxServletH2Test extends AbstractCockpitServletH2Test {
	private static final String GROUP_KEYS = "[provider, title, count, failed]";
	private static final String ITEMS_KEYS = "[items, more, failed]";
	private static final String ITEM_KEYS = "[id, title, subtitle, due, link]";
	private static final String LINK_KEYS = "[module, document, query, bizId, defaultQuery, href, access]";
	private static final String BAD_PAGE = "{\"error\":\"The page asked for is not valid.\"}";
	private static final String NO_SUCH_INBOX = "{\"error\":\"That list was not found.\"}";

	private UserImpl alice;
	private Customer customer;

	@BeforeEach
	void makeAlice() {
		alice = user("alice", null, true);
		customer = superUser.getCustomer();
	}

	// ======== who is refused ========

	@Test
	void everyRefusedRequestIsRefusedBeforeAnyProviderIsCalled() throws Exception {
		Counting timesheets = register(provider("Timesheets", u -> 3, (u, page) -> items(0, 3)));
		UserImpl publicUser = user("public." + System.nanoTime(), null, true);
		makePublicUser(publicUser.getName());
		UserImpl carol = user("carol", null, false);

		for (Call call : everyInboxCall("Timesheets")) {
			assertRefused(new Request(call.method(), call.path()).session(alice).send(), "no principal: " + call);
			assertRefused(new Request(call.method(), call.path()).as(publicUser).send(), "the public user: " + call);
			assertRefused(new Request(call.method(), call.path()).as(carol).send(), "no cockpit role: " + call);
		}
		cockpitRoles.remove(COCKPIT_ROLE);
		for (Call call : everyInboxCall("Timesheets")) {
			assertRefused(new Request(call.method(), call.path()).as(alice).send(), "a customer with no cockpit roles: " + call);
		}

		assertEquals(0, timesheets.counts + timesheets.lists, "no provider was called");
	}

	@Test
	void aPostToAnInboxCallIsRefusedWithoutTheTokenAndIsNoCallWithIt() throws Exception {
		Counting timesheets = register(provider("Timesheets", u -> 3, (u, page) -> items(0, 3)));

		for (String path : new String[] {"/inbox", "/inbox/items"}) {
			Answer withoutToken = new Request("POST", path).as(alice).json("{}").token(null).send();
			Answer withToken = new Request("POST", path).as(alice).json("{}").send();
			Answer put = new Request("PUT", path).as(alice).send();

			assertEquals(403, withoutToken.status, path);
			assertEquals("{\"error\":\"The page is out of date. Reload it and try again.\"}", withoutToken.body);
			assertEquals(404, withToken.status, path);
			assertEquals("{\"error\":\"There is no such cockpit call.\"}", withToken.body);
			assertEquals(405, put.status, path);
		}
		assertEquals(404, new Request("GET", "/inbox/nothing").as(alice).send().status);
		assertEquals(0, timesheets.counts + timesheets.lists, "no provider was called");
	}

	// ======== GET inbox ========

	@Test
	void theGroupsAreAnsweredInRegistrationOrderWithEveryKey() throws Exception {
		register(provider("Timesheets", u -> 3));
		register(provider("Broken", u -> {
			throw new IllegalStateException("secret internals");
		}));
		register(provider("Purchase orders", u -> 0));

		Answer answer = new Request("GET", "/inbox").as(alice).send();

		assertEquals(200, answer.status, answer.body);
		assertEquals("{\"groups\":[{\"provider\":\"Timesheets\",\"title\":\"Timesheets\",\"count\":3,\"failed\":false}," +
						"{\"provider\":\"Broken\",\"title\":\"Broken\",\"count\":0,\"failed\":true}," +
						"{\"provider\":\"Purchase orders\",\"title\":\"Purchase orders\",\"count\":0,\"failed\":false}]}",
						answer.body);
		assertFalse(answer.body.contains("secret"));
		assertEquals(GROUP_KEYS, groups(answer).get(0).keySet().toString());
	}

	@Test
	void aCustomerWithNoProviderHasNoGroupsAndNoInbox() throws Exception {
		assertEquals("{\"groups\":[]}", new Request("GET", "/inbox").as(alice).send().body);
		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":0}", new Request("GET", "/counts").as(alice).send().body);
	}

	@Test
	void eachUserSeesOnlyTheirOwnRows() throws Exception {
		UserImpl bob = user("bob", null, true);
		tag(alice);
		tag(alice);
		tag(bob);
		register(provider("My tags", u -> tags()));

		assertEquals(2L, ((Number) groups(new Request("GET", "/inbox").as(alice).send()).get(0).get("count")).longValue());
		assertEquals(1L, ((Number) groups(new Request("GET", "/inbox").as(bob).send()).get(0).get("count")).longValue());
	}

	// ======== GET counts ========

	@Test
	void theCountsIncludeTheInboxAndAFailedProviderAddsNothing() throws Exception {
		register(provider("Timesheets", u -> 3));
		register(provider("Purchase orders", u -> 4));
		register(provider("Broken", u -> {
			throw new IllegalStateException("secret internals");
		}));

		Answer answer = new Request("GET", "/counts").as(alice).send();

		assertEquals(200, answer.status, answer.body);
		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":7}", answer.body);
	}

	@Test
	void aProviderWhoseStatementFailsInTheDatabaseDoesNotFailTheRequest() throws Exception {
		register(provider("Bad SQL", u -> Objects.requireNonNull(CORE.getPersistence().newSQL("select count(*) from ADM_NoSuchTable").scalarResult(Number.class)).longValue()));
		register(provider("Timesheets", u -> 3));

		Answer counts = new Request("GET", "/counts").as(alice).send();
		Answer inbox = new Request("GET", "/inbox").as(alice).send();

		assertEquals("{\"activity\":0,\"messages\":0,\"inbox\":3}", counts.body);
		assertEquals(200, inbox.status, inbox.body);
		assertEquals(Boolean.TRUE, groups(inbox).get(0).get("failed"));
	}

	@Test
	void theInboxIsCountedAfterTheNotificationsAndTheMessages() throws Exception {
		InternalCockpit counting = mock(InternalCockpit.class);
		CockpitMessages messages = mock(CockpitMessages.class);
		when(counting.messages()).thenReturn(messages);
		when(Long.valueOf(counting.countUnreadNotifications(any()))).thenReturn(Long.valueOf(1));
		when(Long.valueOf(messages.countUnreadMessages(any()))).thenReturn(Long.valueOf(2));
		when(Long.valueOf(counting.countInbox(any()))).thenReturn(Long.valueOf(3));
		CockpitStaticSingleton.set(counting);

		Answer answer = new Request("GET", "/counts").as(alice).send();

		assertEquals("{\"activity\":1,\"messages\":2,\"inbox\":3}", answer.body);
		InOrder order = inOrder(counting, messages);
		order.verify(counting).countUnreadNotifications(any());
		order.verify(messages).countUnreadMessages(any());
		order.verify(counting).countInbox(any());
	}

	@Test
	void noInboxCallPushes() throws Exception {
		register(provider("Timesheets", u -> 3, (u, page) -> items(0, 3)));
		Receiver receiver = receiver(alice);

		for (Call call : everyInboxCall("Timesheets")) {
			assertEquals(200, new Request(call.method(), call.path()).as(alice).send().status, call.toString());
		}

		assertTrue(receiver.messages.isEmpty());
	}

	// ======== GET inbox/items ========

	@Test
	void aPageOfItemsHasEveryKeyAndMoreWhenTheProviderHadAnother() throws Exception {
		UtilImpl.ACCESS_CONTROL = false;
		Timestamp due = new Timestamp(1_800_000_000_000L);
		List<InboxItem> answered = List.of(new InboxItem("1", "Approve <b>this</b>", "For Alice", due, InboxLink.edit("admin", "Contact", "abc-123")),
											new InboxItem("2", "Second", null, null, InboxLink.list("admin", "Contact")),
											new InboxItem("3", "Third", null, null, InboxLink.query("admin", "qContacts")));
		Counting timesheets = register(provider("Timesheets", u -> 3, (u, page) -> answered));

		Answer answer = new Request("GET", "/inbox/items?provider=Timesheets&limit=2").as(alice).send();

		assertEquals(200, answer.status, answer.body);
		Map<String, Object> page = json(answer);
		assertEquals(ITEMS_KEYS, page.keySet().toString());
		assertEquals(Boolean.TRUE, page.get("more"));
		assertEquals(Boolean.FALSE, page.get("failed"));
		List<Map<String, Object>> items = items(answer);
		assertEquals(List.of("1", "2"), ids(items));
		Map<String, Object> first = items.get(0);
		assertEquals(ITEM_KEYS, first.keySet().toString());
		assertEquals("Approve <b>this</b>", first.get("title"), "the text is as the provider gave it");
		assertEquals("For Alice", first.get("subtitle"));
		assertEquals(iso(due), first.get("due"));
		assertEquals(link("admin", "Contact", null, "abc-123", null, "?a=e&m=admin&d=Contact&i=abc-123", "here"), first.get("link"));
		assertNull(items.get(1).get("subtitle"));
		assertNull(items.get(1).get("due"));
		assertEquals(new InboxPage(0, 3), timesheets.lastPage);
	}

	@Test
	void eachValidLinkGetsItsRouterUrl() throws Exception {
		UtilImpl.ACCESS_CONTROL = false;
		String bizId = UUID.randomUUID().toString();
		register(provider("Links", u -> 3, (u, page) -> List.of(item("record", InboxLink.edit("admin", "Contact", bizId)),
																item("list", InboxLink.list("admin", "Contact")),
																item("query", InboxLink.query("admin", "qContacts")))));

		List<Map<String, Object>> items = items(new Request("GET", "/inbox/items?provider=Links").as(alice).send());

		assertEquals(link("admin", "Contact", null, bizId, null, "?a=e&m=admin&d=Contact&i=" + bizId, "here"), items.get(0).get("link"));
		assertEquals(link("admin", "Contact", null, null, "qContacts", "?a=l&m=admin&q=qContacts", "here"), items.get(1).get("link"));
		assertEquals(link("admin", null, "qContacts", null, null, "?a=l&m=admin&q=qContacts", "here"), items.get(2).get("link"));
		@SuppressWarnings("unchecked")
		Map<String, Object> first = (Map<String, Object>) items.get(0).get("link");
		assertEquals(LINK_KEYS, first.keySet().toString());
	}

	/**
	 * A document's list carries the name of the document's default query in the link's module, the list its menu item
	 * opens: the document's own name when its document ref names no query, else the query it names. Record and query
	 * links carry none.
	 */
	@Test
	void aDocumentsListCarriesItsDefaultQueryAndNoOtherLinkDoes() throws Exception {
		UtilImpl.ACCESS_CONTROL = false;
		String bizId = UUID.randomUUID().toString();
		register(provider("Lists", u -> 5, (u, page) -> List.of(item("no default query named", InboxLink.list("admin", "Group")),
																item("contacts", InboxLink.list("admin", "Contact")),
																item("fixtures", InboxLink.list("kitchensink", "ConvertersFixture")),
																item("record", InboxLink.edit("kitchensink", "ConvertersFixture", bizId)),
																item("query", InboxLink.query("kitchensink", "qConvertersDates")))));

		List<Map<String, Object>> items = items(new Request("GET", "/inbox/items?provider=Lists").as(alice).send());

		assertEquals(link("admin", "Group", null, null, "Group", "?a=l&m=admin&q=Group", "nowhere"), items.get(0).get("link"));
		assertEquals(link("admin", "Contact", null, null, "qContacts", "?a=l&m=admin&q=qContacts", "here"), items.get(1).get("link"));
		assertEquals(link("kitchensink", "ConvertersFixture", null, null, "qConvertersFixtures", "?a=l&m=kitchensink&q=qConvertersFixtures", "nowhere"),
						items.get(2).get("link"));
		assertEquals(link("kitchensink", "ConvertersFixture", null, bizId, null, "?a=e&m=kitchensink&d=ConvertersFixture&i=" + bizId, "nowhere"),
						items.get(3).get("link"));
		assertEquals(link("kitchensink", null, "qConvertersDates", null, null, "?a=l&m=kitchensink&q=qConvertersDates", "nowhere"), items.get(4).get("link"));
	}

	/**
	 * A list of a document that the module only references gets the module's own URL, and the module resolves its default
	 * query itself: the kitchen sink's reference to admin's Contact names no query, so the list is the one the kitchen
	 * sink makes, named Contact, and not admin's qContacts. A record of it opens by the module that owns the document.
	 */
	@Test
	void aListOfADocumentTheModuleOnlyReferencesIsTheModulesOwnAndARecordIsTheOwners() throws Exception {
		UtilImpl.ACCESS_CONTROL = false;
		reference("Contact", () -> {
			String bizId = UUID.randomUUID().toString();
			register(provider("Referenced", u -> 1, (u, page) -> List.of(item("record", InboxLink.edit("kitchensink", "Contact", bizId)),
																			item("list", InboxLink.list("kitchensink", "Contact")))));

			List<Map<String, Object>> items = items(new Request("GET", "/inbox/items?provider=Referenced").as(alice).send());

			assertEquals(link("admin", "Contact", null, bizId, null, "?a=e&m=admin&d=Contact&i=" + bizId, "here"), items.get(0).get("link"));
			assertEquals(link("kitchensink", "Contact", null, null, "Contact", "?a=l&m=kitchensink&q=Contact", "here"), items.get(1).get("link"));
		});
	}

	@Test
	@SuppressWarnings("null") // a provider is application code: a link can break its contract and have no module
	void aLinkThatDoesNotCheckOutIsSentAsNoLinkAndTheItemIsStillListed() throws Exception {
		List<InboxItem> answered = Arrays.asList(item("unknown module", InboxLink.edit("nosuch", "Contact", "abc")),
													item("unknown document", InboxLink.edit("admin", "NoSuch", "abc")),
													item("unknown list", InboxLink.list("admin", "NoSuch")),
													item("unknown query", InboxLink.query("admin", "qNoSuch")),
													item("bad bizId", InboxLink.edit("admin", "Contact", "has space")),
													item("long bizId", InboxLink.edit("admin", "Contact", "a".repeat(37))),
													item("document and query", new InboxLink("admin", "Contact", "qContacts", null)),
													item("query and bizId", new InboxLink("admin", null, "qContacts", "abc")),
													item("bizId alone", new InboxLink("admin", null, null, "abc")),
													item("module alone", new InboxLink("admin", null, null, null)),
													item("no module", new InboxLink(null, "Contact", null, null)),
													item("a path", InboxLink.list("../admin", "Contact")),
													item("a transient document's list", InboxLink.list("admin", "ChangePassword")),
													item("no link", null));
		register(provider("Bad links", u -> answered.size(), (u, page) -> answered));

		Answer answer = new Request("GET", "/inbox/items?provider=Bad+links").as(alice).send();

		List<Map<String, Object>> items = items(answer);
		assertEquals(answered.size(), items.size(), "every item is listed");
		for (Map<String, Object> item : items) {
			assertTrue(item.containsKey("link"), item.toString());
			assertNull(item.get("link"), item.get("id") + " has no link");
		}
	}

	// ======== where the user can open a link ========

	/**
	 * A basic user's menu has the tags list in the desktop alone and the reports list in the external and tablet
	 * UX/UIs alone, and no configuration, so each of them opens here, elsewhere or nowhere by the UX/UI in use. A
	 * record, a query's list and a document's list (by its default query, the access its menu item gives) say alike.
	 */
	@Test
	void eachLinkSaysWhereTheUserCanOpenItByTheUxUiInUse() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		String tagRecord = "?a=e&m=admin&d=Tag&i=t1";
		String tagList = "?a=l&m=admin&q=qTags";
		String reports = "?a=l&m=admin&q=qEnabledReports";
		String configuration = "?a=e&m=admin&d=Configuration&i=c1";
		register(provider("Links", u -> 5, (u, page) -> List.of(item("tag", InboxLink.edit("admin", "Tag", "t1")),
																item("tags query", InboxLink.query("admin", "qTags")),
																item("tags", InboxLink.list("admin", "Tag")),
																item("reports", InboxLink.query("admin", "qEnabledReports")),
																item("configuration", InboxLink.edit("admin", "Configuration", "c1")))));

		assertEquals(List.of(tagRecord + " elsewhere", tagList + " elsewhere", tagList + " elsewhere", reports + " here", configuration + " nowhere"),
						hrefsAndAccess(new Request("GET", "/inbox/items?provider=Links").as(alice).uxui("external").send()));
		assertEquals(List.of(tagRecord + " here", tagList + " here", tagList + " here", reports + " elsewhere", configuration + " nowhere"),
						hrefsAndAccess(new Request("GET", "/inbox/items?provider=Links").as(alice).uxui("desktop").send()));

		UtilImpl.ACCESS_CONTROL = false;
		assertEquals(List.of(tagRecord + " here", tagList + " here", tagList + " here", reports + " here", configuration + " here"),
						hrefsAndAccess(new Request("GET", "/inbox/items?provider=Links").as(alice).uxui("external").send()));
	}

	/**
	 * The accesses that menus give to a record's page are of the module that owns the document, so a record link whose
	 * module only references it opens by the owner: here, elsewhere or nowhere as the owner's own link, and the same for
	 * canOpen.
	 */
	@Test
	void aRecordThatTheLinksModuleOnlyReferencesOpensByTheModuleThatOwnsItsDocument() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		give(alice, "BasicUser");
		reference("Tag", () -> reference("Configuration", () -> {
			InboxLink tag = InboxLink.edit("kitchensink", "Tag", "t1");
			InboxLink configuration = InboxLink.edit("kitchensink", "Configuration", "c1");
			register(provider("Referenced", u -> 3, (u, page) -> List.of(item("tag", tag),
																			item("the owner's tag", InboxLink.edit("admin", "Tag", "t1")),
																			item("configuration", configuration))));
			Map<String, Object> elsewhere = link("admin", "Tag", null, "t1", null, "?a=e&m=admin&d=Tag&i=t1", "elsewhere");
			Map<String, Object> here = link("admin", "Tag", null, "t1", null, "?a=e&m=admin&d=Tag&i=t1", "here");
			Map<String, Object> nowhere = link("admin", "Configuration", null, "c1", null, "?a=e&m=admin&d=Configuration&i=c1", "nowhere");

			assertEquals(List.of(elsewhere, elsewhere, nowhere), links(new Request("GET", "/inbox/items?provider=Referenced").as(alice).uxui("external").send()));
			assertEquals(List.of(here, here, nowhere), links(new Request("GET", "/inbox/items?provider=Referenced").as(alice).uxui("desktop").send()));
			assertTrue(EXT.getCockpit().canOpen(alice, tag));
			assertFalse(EXT.getCockpit().canOpen(alice, configuration));
		}));
	}

	@Test
	void aPageWithNoItemsDoesNotConsultTheUxUiSelection() throws Exception {
		register(provider("Nothing", u -> 0, (u, page) -> List.of()));

		Answer answer = new Request("GET", "/inbox/items?provider=Nothing").as(alice).send();

		assertEquals(200, answer.status);
		verify(answer.request, never()).getAttribute(UserAgent.class.getName() + ".selection");
	}

	/**
	 * The menu a user has gives them access to the data groups and the document numbers, but their role has no permission
	 * on either document, which the record's and the list's pages check too, whether or not access control is on.
	 */
	@Test
	void aDocumentTheUserHasNoPermissionOnOpensNowhereThoughTheUserHasTheAccess() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		UserImpl administrator = user("administrator", null, true);
		give(administrator, "SecurityAdministrator");
		Module admin = customer.getModule("admin");
		alice.putModuleMenu(admin, Objects.requireNonNull(administrator.getModuleMenu("admin")));
		assertTrue(alice.canAccess(UserAccess.singular("admin", "DataGroup"), "external"), "the access");
		assertTrue(alice.canAccess(UserAccess.documentAggregate("admin", "DataGroup"), "external"), "the access");
		assertTrue(administrator.canAccessDocument(admin.getDocument(customer, "DataGroup")));
		register(provider("Links", u -> 2, (u, page) -> List.of(item("data group", InboxLink.edit("admin", "DataGroup", "g1")),
																item("data groups", InboxLink.list("admin", "DataGroup")))));
		String group = "?a=e&m=admin&d=DataGroup&i=g1";
		String list = "?a=l&m=admin&q=DataGroup";

		assertEquals(List.of(group + " nowhere", list + " nowhere"),
						hrefsAndAccess(new Request("GET", "/inbox/items?provider=Links").as(alice).send()));
		assertEquals(List.of(group + " here", list + " here"),
						hrefsAndAccess(new Request("GET", "/inbox/items?provider=Links").as(administrator).send()));
		UtilImpl.ACCESS_CONTROL = false;
		assertEquals(List.of(group + " nowhere", list + " nowhere"),
						hrefsAndAccess(new Request("GET", "/inbox/items?provider=Links").as(alice).send()));
	}

	/**
	 * A page of links to one document, and its list, asks the user once for each, as a refusal costs a rebuild of the
	 * user's accesses in dev mode.
	 */
	@Test
	void eachDistinctTargetIsCheckedOnceForARequest() throws Exception {
		UtilImpl.ACCESS_CONTROL = true;
		List<UserAccess> asked = new ArrayList<>();
		UserImpl counted = new UserImpl() {
			private static final long serialVersionUID = 1L;

			@Override
			public boolean canAccess(UserAccess access) {
				asked.add(access);
				return super.canAccess(access);
			}
		};
		counted.setCustomerName(CUSTOMER);
		counted.setName("counted");
		counted.setId(UUID.randomUUID().toString());
		give(counted, "BasicUser");
		List<InboxItem> answered = new ArrayList<>();
		for (int i = 0; i < 18; i++) {
			answered.add(item("tag" + i, InboxLink.edit("admin", "Tag", "t" + i)));
		}
		answered.add(item("tags", InboxLink.list("admin", "Tag")));
		answered.add(item("tags again", InboxLink.list("admin", "Tag")));
		register(provider("Tags", u -> answered.size(), (u, page) -> answered));

		assertEquals(20, items(new Request("GET", "/inbox/items?provider=Tags").as(counted).uxui("desktop").send()).size());

		assertEquals(List.of(UserAccess.singular("admin", "Tag"), UserAccess.queryAggregate("admin", "qTags")), asked);
	}

	/**
	 * A provider's name is sent back verbatim, URL-encoded as the panel sends it, so a name with an {@code &}, a space
	 * and a letter outside ASCII finds its provider.
	 */
	@Test
	void aProviderNameThatNeedsEncodingIsFoundByItsEncodedName() throws Exception {
		String name = "Caf\u00E9 & Co";
		register(provider(name, u -> 1, (u, page) -> items(0, 1)));

		List<Map<String, Object>> groups = groups(new Request("GET", "/inbox").as(alice).send());
		String encoded = URLEncoder.encode(name, StandardCharsets.UTF_8);
		Answer page = new Request("GET", "/inbox/items?provider=" + encoded).as(alice).send();

		assertEquals("Caf%C3%A9+%26+Co", encoded);
		assertEquals(name, groups.get(0).get("provider"));
		assertEquals(List.of("item0"), ids(items(page)));
	}

	@Test
	void aFailedProviderAnswersAFailedPage() throws Exception {
		register(provider("Broken", u -> 1, (u, page) -> {
			throw new IllegalStateException("secret internals");
		}));

		Answer answer = new Request("GET", "/inbox/items?provider=Broken").as(alice).send();

		assertEquals(200, answer.status);
		assertEquals("{\"items\":[],\"more\":false,\"failed\":true}", answer.body);
	}

	@Test
	void theOffsetAndLimitAreCheckedAndTheLimitIsCut() throws Exception {
		Counting timesheets = register(provider("Timesheets", u -> 3, (u, page) -> items(page.offset(), page.offset() + 3)));

		for (String query : new String[] {"provider=Timesheets&offset=x",
											"provider=Timesheets&offset=-1",
											"provider=Timesheets&offset=1001",
											"provider=Timesheets&offset=1.5",
											"provider=Timesheets&limit=0",
											"provider=Timesheets&limit=-3",
											"provider=Timesheets&limit=x",
											"offset=0",
											"provider=",
											"provider=%20"}) {
			Answer answer = new Request("GET", "/inbox/items?" + query).as(alice).send();
			assertEquals(400, answer.status, query);
			assertEquals(BAD_PAGE, answer.body, query);
		}
		assertEquals(0, timesheets.lists, "a refused page calls no provider");

		assertEquals(200, new Request("GET", "/inbox/items?provider=Timesheets&offset=1000&limit=500").as(alice).send().status);
		assertEquals(new InboxPage(1000, 101), timesheets.lastPage, "the limit is cut to 100, and one more is asked for");
		new Request("GET", "/inbox/items?provider=Timesheets").as(alice).send();
		assertEquals(new InboxPage(0, 21), timesheets.lastPage, "the offset defaults to 0 and the limit to 20");
	}

	/**
	 * The checks come in the panel's stand-in's order: the provider, the offset and the limit, each 400, and only then
	 * an unknown provider's 404, so a request with several faults gets the first one's answer.
	 */
	@Test
	void theProviderIsCheckedFirstAndTheNotFoundLast() throws Exception {
		register(provider("Timesheets", u -> 1, (u, page) -> items(0, 1)));

		for (String query : new String[] {"provider=%20&offset=x",
											"provider=&offset=-1&limit=0",
											"provider=Nothing&offset=x",
											"provider=Nothing&limit=0"}) {
			Answer answer = new Request("GET", "/inbox/items?" + query).as(alice).send();
			assertEquals(400, answer.status, query);
			assertEquals(BAD_PAGE, answer.body, query);
		}
		Answer unknown = new Request("GET", "/inbox/items?provider=Nothing&offset=0&limit=20").as(alice).send();
		assertEquals(404, unknown.status);
		assertEquals(NO_SUCH_INBOX, unknown.body);
	}

	@Test
	void moreStopsWhereTheNextPageWouldStartPastTheLargestOffset() throws Exception {
		register(provider("Endless", u -> 1_000_000, (u, page) -> items(page.offset(), page.offset() + page.limit())));

		Map<String, Object> lastAllowed = json(new Request("GET", "/inbox/items?provider=Endless&offset=980&limit=20").as(alice).send());
		Map<String, Object> pastIt = json(new Request("GET", "/inbox/items?provider=Endless&offset=990&limit=20").as(alice).send());

		assertEquals(Boolean.TRUE, lastAllowed.get("more"), "the next page starts at 1,000");
		assertEquals(Boolean.FALSE, pastIt.get("more"), "the next page would start at 1,010");
	}

	@Test
	void anUnknownProviderAndAnotherCustomersAreTheSameNotFound() throws Exception {
		register(provider("Timesheets", u -> 1));
		Customer other = mock(Customer.class);
		when(other.getName()).thenReturn("test2");
		Counting foreign = provider("Purchase orders", u -> 1, (u, page) -> items(0, 1));
		CockpitStaticSingleton.get().addInboxProvider(other, foreign);

		Answer unknown = new Request("GET", "/inbox/items?provider=Nothing").as(alice).send();
		Answer foreigners = new Request("GET", "/inbox/items?provider=Purchase+orders").as(alice).send();

		for (Answer answer : List.of(unknown, foreigners)) {
			assertEquals(404, answer.status);
			assertEquals(NO_SUCH_INBOX, answer.body);
		}
		assertEquals(0, foreign.counts + foreign.lists);
	}

	@Test
	void theInboxsErrorsAreInTheUsersLanguage() throws Exception {
		alice.setLanguageTag("de");
		register(provider("Timesheets", u -> 1));

		Answer unknown = new Request("GET", "/inbox/items?provider=Nothing").as(alice).send();
		Answer badPage = new Request("GET", "/inbox/items?provider=Timesheets&offset=x").as(alice).send();

		assertEquals("Diese Liste wurde nicht gefunden.", json(unknown).get("error"));
		assertEquals("Die angeforderte Seite ist ungültig.", json(badPage).get("error"));
	}

	/**
	 * Registers a provider for the harness customer.
	 */
	private Counting register(Counting provider) {
		CockpitStaticSingleton.get().addInboxProvider(customer, provider);
		return provider;
	}

	/**
	 * Makes an item whose id and title are this text.
	 */
	private static InboxItem item(String text, InboxLink link) {
		return new InboxItem(text, text, null, null, link);
	}

	/**
	 * Reads each item's link from a 200 answer.
	 */
	private static List<Object> links(Answer answer) throws Exception {
		List<Object> result = new ArrayList<>();
		for (Map<String, Object> item : items(answer)) {
			result.add(item.get("link"));
		}
		return result;
	}

	/**
	 * Reads each item's link's {@code href} and {@code access}, separated by a space, from a 200 answer.
	 */
	private static List<String> hrefsAndAccess(Answer answer) throws Exception {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> item : items(answer)) {
			Map<?, ?> link = (Map<?, ?>) item.get("link");
			result.add(link.get("href") + " " + link.get("access"));
		}
		return result;
	}

	/**
	 * Makes the {@code inboxLink} shape the servlet answers.
	 */
	private static Map<String, Object> link(String module, String document, String query, String bizId, String defaultQuery, String href, String access) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("module", module);
		result.put("document", document);
		result.put("query", query);
		result.put("bizId", bizId);
		result.put("defaultQuery", defaultQuery);
		result.put("href", href);
		result.put("access", access);
		return result;
	}

	/**
	 * Reads the {@code groups} of a 200 answer.
	 */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> groups(Answer answer) throws Exception {
		assertEquals(200, answer.status, answer.body);
		return (List<Map<String, Object>>) json(answer).get("groups");
	}
}
