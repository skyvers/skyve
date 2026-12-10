package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentDiscoveryH2Test.assertRefused;
import static org.skyve.impl.web.service.agent.AgentFixtures.BASIC_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.SECURITY_ADMINISTRATOR;
import static org.skyve.impl.web.service.agent.AgentFixtures.call;
import static org.skyve.impl.web.service.agent.AgentFixtures.commit;
import static org.skyve.impl.web.service.agent.AgentFixtures.dataGroup;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;
import static org.skyve.impl.web.service.agent.AgentFixtures.principal;
import static org.skyve.impl.web.service.agent.AgentFixtures.result;
import static org.skyve.impl.web.service.agent.AgentFixtures.user;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.Month;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.locationtech.jts.io.ParseException;
import org.locationtech.jts.io.WKTReader;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.module.menu.Menu;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.UserAccess;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import modules.admin.domain.Snapshot;
import modules.kitchensink.domain.ConvertersFixture;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.ListAttributes;
import modules.kitchensink.domain.ListAttributes.ConstantEnum;
import util.AbstractH2TestTruncate;

/**
 * Tests the {@value AgentToolNames#QUERY} tool through the agent service, as users with real roles resolved by the
 * repository: typed values (decimals at their type's scale), every filter operator, filters and sorts only on the
 * list's own filterable and sortable columns, paging, the user's data scope, and each refusal.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentQueryH2Test extends AbstractH2TestTruncate {
	private static final String KITCHENSINK = "kitchensink";
	private static final String ADMIN = "admin";
	private static final String LIST_ATTRIBUTES = "ListAttributes";
	private static final String CONVERTERS_FIXTURE = "ConvertersFixture";
	private static final String CONVERTERS_NUMBERS_MODEL = "ConvertersNumbersModel";

	@Test
	void rowsHoldTypedValuesWithDecimalsAtTheirTypesScale() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		ListAttributes row = listAttributes("typed", 7);
		row.setDecimal2(new Decimal2(20));
		row.setDecimal5(new Decimal5("1.5"));
		row.setDecimal10(Decimal10.ZERO);
		row.setLongInteger(Long.valueOf(9_000_000_000L));
		row.setBooleanFlag(Boolean.TRUE);
		row.setConstantEnum(ConstantEnum.two2);
		row.setDate(new DateOnly(LocalDate.of(2026, Month.JANUARY, 2)));
		row.setDateTime(new DateTime(LocalDateTime.of(2026, Month.JANUARY, 2, 3, 4, 5)));
		row.setTimestamp(new Timestamp(LocalDateTime.of(2026, Month.JANUARY, 2, 3, 4, 6)));
		row.setTime(new TimeOnly(13, 14, 15));
		row = commit(row);

		Map<String, Object> answer = result(dev, AgentToolNames.QUERY, listAttributes(filter("text", "equals", "typed")));

		List<Map<String, Object>> rows = list(answer, "rows");
		Map<String, Object> first = rows.get(0);
		Map<?, ?> values = (Map<?, ?>) first.get("values");
		String json = JSON.marshall(answer);
		String bizId = row.getBizId();
		assertAll(() -> assertEquals(1, rows.size()),
					() -> assertEquals(bizId, first.get("bizId")),
					() -> assertEquals("typed", first.get("bizKey")),
					() -> assertEquals("typed", values.get("text")),
					() -> assertEquals(Integer.valueOf(7), values.get("normalInteger")),
					() -> assertEquals(Long.valueOf(9_000_000_000L), values.get("longInteger")),
					() -> assertEquals(Boolean.TRUE, values.get("booleanFlag")),
					() -> assertEquals("two", values.get("constantEnum")),
					() -> assertEquals("2026-01-02", values.get("date")),
					() -> assertEquals("2026-01-02T03:04:05", values.get("dateTime")),
					() -> assertEquals("2026-01-02T03:04:06", values.get("timestamp")),
					() -> assertEquals("13:14:15", values.get("time")),
					() -> assertTrue(json.contains("\"decimal2\":20.00"), json),
					() -> assertTrue(json.contains("\"decimal5\":1.50000"), json),
					() -> assertTrue(json.contains("\"decimal10\":0.0000000000"), json),
					() -> assertEquals(KITCHENSINK, answer.get("module")),
					() -> assertEquals(LIST_ATTRIBUTES, answer.get("document")),
					() -> assertFalse(answer.containsKey("query"), "a default list has no query"),
					() -> assertEquals(Long.valueOf(1), answer.get("totalRows")),
					() -> assertEquals(Boolean.FALSE, answer.get("more")));
	}

	@Test
	void eachFilterOperatorSelectsItsRows() throws ParseException {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		commit(listAttributes("alpha", 1));
		commit(listAttributes("beta", 2));
		ListAttributes gamma = listAttributes("gamma", 3);
		gamma.setMemo(null);
		gamma.setGeometry(new WKTReader().read("POINT (1 2)"));
		commit(gamma);

		assertAll(() -> assertEquals(List.of("beta"), texts(dev, filter("text", "equals", "beta"))),
					() -> assertEquals(List.of("alpha", "gamma"), texts(dev, filter("text", "notEquals", "beta"))),
					() -> assertEquals(List.of("gamma"), texts(dev, filter("text", "contains", "mm"))),
					() -> assertEquals(List.of("beta", "gamma"), texts(dev, filter("text", "endsWith", "a"), filter("normalInteger", "greaterThan", Long.valueOf(1))), "every term must match"),
					() -> assertEquals(List.of("beta"), texts(dev, filter("text", "startsWith", "be"))),
					() -> assertEquals(List.of("alpha", "beta", "gamma"), texts(dev, filter("text", "endsWith", "a"))),
					() -> assertEquals(List.of("gamma"), texts(dev, filter("normalInteger", "greaterThan", Long.valueOf(2)))),
					() -> assertEquals(List.of("beta", "gamma"), texts(dev, filter("normalInteger", "greaterThanOrEqualTo", Long.valueOf(2)))),
					() -> assertEquals(List.of("alpha"), texts(dev, filter("normalInteger", "lessThan", Long.valueOf(2)))),
					() -> assertEquals(List.of("alpha", "beta"), texts(dev, filter("normalInteger", "lessThanOrEqualTo", Long.valueOf(2)))),
					() -> assertEquals(List.of("alpha", "gamma"), texts(dev, filter("text", "in", List.of("alpha", "gamma", "delta")))),
					() -> assertEquals(List.of("gamma"), texts(dev, filter("memo", "null", null))),
					() -> assertEquals(List.of("alpha", "beta"), texts(dev, filter("memo", "notNull", null))),
					() -> assertEquals(List.of("beta"), texts(dev, filter("constantEnum", "equals", "two"))),
					() -> assertEquals(List.of("gamma"), texts(dev, filter("geometry", "equals", "POINT (1 2)"))),
					() -> assertEquals(List.of("alpha", "beta"), texts(dev, filter("decimal2", "lessThan", "2.50"))),
					() -> assertEquals(List.of("beta", "gamma"), texts(dev, filter("date", "greaterThanOrEqualTo", "2026-01-02"))),
					() -> assertEquals(List.of("alpha", "beta", "gamma"), texts(dev, new ArrayList<>())));
	}

	@Test
	void aFilterOperatorMustSuitItsColumnAndTakeTheRightValue() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));

		assertAll(() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("text", "like", "a")),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("booleanFlag", "greaterThan", Boolean.TRUE)),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("constantEnum", "lessThan", "two")),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("geometry", "greaterThan", "POINT (1 2)")),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("normalInteger", "contains", Long.valueOf(1))),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("memo", "null", "x")),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("text", "equals", null)),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("text", "in", List.of())),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("text", "in", Collections.nCopies(AgentToolNames.MAX_IN_VALUES + 1, "a"))),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("text", "in", "a")),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, "not a term"),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, Map.of("binding", "text", "op", "equals", "value", "a", "other", "b")),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, Map.of("op", "equals", "value", "a")),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "document", LIST_ATTRIBUTES, "filter", "text"))),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("normalInteger", "equals", "seven")),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("decimal2", "equals", "1.234")),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("date", "equals", "2 January 2026")),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("constantEnum", "equals", "four")),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("text", "in", List.of("a", Long.valueOf(1)))));
	}

	@Test
	void aColumnWithNoAttributeIsTextAndFiltersAsText() {
		AgentPrincipal admin = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));
		Map<String, Object> communications = Map.of("module", ADMIN, "document", "Communication");

		Map<String, Object> answer = result(admin, AgentToolNames.QUERY, with(communications, "filter", List.of(filter("template.bizKey", "contains", "x"))));

		Map<String, Object> column = column(answer, "template.bizKey");
		assertAll(() -> assertFalse(column.containsKey("type"), "an implicit attribute has no type"),
					() -> assertEquals(Boolean.TRUE, column.get("filterable")),
					() -> assertEquals(List.of(), list(answer, "rows")),
					() -> assertRefused(AgentRefusal.TYPE_MISMATCH,
											call(admin, AgentToolNames.QUERY, with(communications, "filter", List.of(filter("template.bizKey", "equals", Long.valueOf(5)))))));
	}

	@Test
	void filtersAndSortsNameOnlyTheListsOwnColumns() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		AgentPrincipal admin = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));
		Map<String, Object> escaping = Map.of("module", KITCHENSINK, "query", "qEscapingFixture");
		Map<String, Object> categories = Map.of("module", KITCHENSINK, "query", "qAgentFixtureCategories");
		Map<String, Object> schedules = Map.of("module", ADMIN, "query", "qReportSchedules");
		Map<String, Object> logins = Map.of("module", ADMIN, "query", "qLoginHistory");

		assertAll(() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(escaping, "filter", List.of(filter("normalInteger", "equals", Long.valueOf(1)))))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(escaping, "sort", List.of(sort("normalInteger", null))))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(categories, "filter", List.of(filter("active", "equals", Boolean.TRUE))))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(categories, "sort", List.of(sort("active", "descending"))))),
					// Report Schedules is a desktop-only menu item, which an agent does not reach
					() -> assertRefused(AgentRefusal.NOT_FOUND, call(admin, AgentToolNames.QUERY, schedules)),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(admin, AgentToolNames.QUERY, with(logins, "filter", List.of(filter("countryName", "equals", "x"))))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(admin, AgentToolNames.QUERY, with(logins, "sort", List.of(sort("countryName", null))))),
					() -> assertEquals(List.of(), list(result(dev, AgentToolNames.QUERY, with(escaping, "filter", List.of(filter("text", "equals", "a")))), "rows")),
					() -> assertEquals(List.of(), list(result(admin, AgentToolNames.QUERY, with(logins, "filter", List.of(filter("userName", "equals", "nobody")))), "rows")));
	}

	@Test
	void sortsByColumnsInEitherDirection() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		commit(listAttributes("alpha", 2));
		commit(listAttributes("beta", 3));
		commit(listAttributes("gamma", 1));
		Map<String, Object> all = listAttributes();

		assertAll(() -> assertEquals(List.of("gamma", "alpha", "beta"), texts(result(dev, AgentToolNames.QUERY, with(all, "sort", List.of(sort("normalInteger", null)))))),
					() -> assertEquals(List.of("beta", "alpha", "gamma"), texts(result(dev, AgentToolNames.QUERY, with(all, "sort", List.of(sort("normalInteger", "descending")))))),
					() -> assertEquals(List.of("alpha", "beta", "gamma"), texts(result(dev, AgentToolNames.QUERY, with(all, "sort", List.of(sort("text", "ascending")))))),
					() -> assertEquals(texts(result(dev, AgentToolNames.QUERY, all)), texts(result(dev, AgentToolNames.QUERY, with(all, "sort", List.of()))), "the list's own order"),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(all, "sort", List.of(sort("text", "up"))))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(all, "sort", List.of("text")))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(all, "sort", "text"))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(all, "sort", List.of(Map.of("binding", "text", "by", "x"))))));
	}

	@Test
	void pagesWithStartAndLimitAndSaysWhetherThereIsMore() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		for (int i = 1; i <= 5; i++) {
			commit(listAttributes("row" + i, i));
		}
		Map<String, Object> sorted = with(listAttributes(), "sort", List.of(sort("normalInteger", null)));
		Map<String, Object> first = with(with(sorted, "start", Long.valueOf(0)), "limit", Long.valueOf(2));
		Map<String, Object> last = with(with(sorted, "start", Long.valueOf(4)), "limit", Long.valueOf(2));

		Map<String, Object> firstPage = result(dev, AgentToolNames.QUERY, first);
		Map<String, Object> lastPage = result(dev, AgentToolNames.QUERY, last);
		Map<String, Object> wholePage = result(dev, AgentToolNames.QUERY, sorted);
		assertAll(() -> assertEquals(List.of("row1", "row2"), texts(firstPage)),
					() -> assertEquals(Long.valueOf(5), firstPage.get("totalRows")),
					() -> assertEquals(Boolean.TRUE, firstPage.get("more")),
					() -> assertEquals(Integer.valueOf(2), firstPage.get("limit")),
					() -> assertEquals(List.of("row5"), texts(lastPage)),
					() -> assertEquals(Integer.valueOf(4), lastPage.get("start")),
					() -> assertEquals(Boolean.FALSE, lastPage.get("more")),
					() -> assertEquals(Integer.valueOf(AgentToolNames.DEFAULT_QUERY_LIMIT), wholePage.get("limit")),
					() -> assertEquals(5, texts(wholePage).size()),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(sorted, "limit", Long.valueOf(0)))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(sorted, "limit", Long.valueOf(AgentToolNames.MAX_QUERY_LIMIT + 1L)))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(sorted, "start", Long.valueOf(-1)))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(sorted, "start", "0"))));
	}

	@Test
	void aFilterAndASortTakeABoundedNumberOfTerms() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		Map<String, Object> all = listAttributes();
		List<Object> filters = Collections.nCopies(AgentToolNames.MAX_FILTER_TERMS, filter("text", "notEquals", "x"));
		List<Object> tooManyFilters = Collections.nCopies(AgentToolNames.MAX_FILTER_TERMS + 1, filter("text", "notEquals", "x"));
		List<Object> sorts = Collections.nCopies(AgentToolNames.MAX_SORT_TERMS, sort("text", null));
		List<Object> tooManySorts = Collections.nCopies(AgentToolNames.MAX_SORT_TERMS + 1, sort("text", null));

		AgentAnswer filtered = call(dev, AgentToolNames.QUERY, with(all, "filter", tooManyFilters));
		AgentAnswer sorted = call(dev, AgentToolNames.QUERY, with(all, "sort", tooManySorts));
		assertAll(() -> assertEquals(List.of(), list(result(dev, AgentToolNames.QUERY, with(all, "filter", filters)), "rows")),
					() -> assertEquals(List.of(), list(result(dev, AgentToolNames.QUERY, with(all, "sort", sorts)), "rows")),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, filtered),
					() -> assertEquals("A filter takes at most 20 terms", filtered.message()),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, sorted),
					() -> assertEquals("A sort takes at most 5 terms", sorted.message()));
	}

	/**
	 * Rows that tie on the sort come in bizId order, on every page, so that paging neither repeats nor skips one: they
	 * are committed out of that order here.
	 */
	@Test
	void rowsThatTieOnTheSortComeInBizIdOrder() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		List<String> bizIds = List.of("agent-tie-c", "agent-tie-a", "agent-tie-b");
		for (String bizId : bizIds) {
			ListAttributes row = listAttributes("tie", 1);
			row.setBizId(bizId);
			commit(row);
		}
		Map<String, Object> sorted = with(listAttributes(), "sort", List.of(sort("normalInteger", "descending")));
		List<Object> paged = new ArrayList<>();
		for (long start = 0; start < bizIds.size(); start++) {
			paged.addAll(bizIds(result(dev, AgentToolNames.QUERY, with(with(sorted, "start", Long.valueOf(start)), "limit", Long.valueOf(1)))));
		}

		List<Object> expected = List.of("agent-tie-a", "agent-tie-b", "agent-tie-c");
		assertAll(() -> assertEquals(expected, bizIds(result(dev, AgentToolNames.QUERY, sorted)), "sorted"),
					() -> assertEquals(expected, bizIds(result(dev, AgentToolNames.QUERY, listAttributes())), "in the list's own order"),
					() -> assertEquals(expected, paged, "a page at a time"));
	}

	/**
	 * A date-time or timestamp read is the value stored (Skyve clears the milliseconds when it makes one), so an equals
	 * filter on it matches its row.
	 */
	@Test
	void aDateTimeReadMatchesItselfInAnEqualsFilter() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		ListAttributes row = listAttributes("precise", 1);
		row.setTimestamp(new Timestamp(LocalDateTime.of(2026, Month.JANUARY, 2, 3, 4, 5, 250_000_000)));
		row.setDateTime(new DateTime(LocalDateTime.of(2026, Month.JANUARY, 2, 3, 4, 5, 750_000_000)));
		commit(row);
		commit(listAttributes("imprecise", 2));

		Map<?, ?> values = (Map<?, ?>) list(result(dev, AgentToolNames.QUERY, listAttributes(filter("text", "equals", "precise"))), "rows").get(0).get("values");
		Object timestamp = values.get("timestamp");
		Object dateTime = values.get("dateTime");

		assertAll(() -> assertEquals("2026-01-02T03:04:05", timestamp),
					() -> assertEquals("2026-01-02T03:04:05", dateTime),
					() -> assertEquals(List.of("precise"), texts(dev, filter("timestamp", "equals", timestamp))),
					() -> assertEquals(List.of("precise"), texts(dev, filter("dateTime", "equals", dateTime))));
	}

	@Test
	void aCallNamesExactlyOneListAndNoOtherArguments() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));

		assertAll(() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, Map.of("module", KITCHENSINK))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "document", LIST_ATTRIBUTES, "query", "qEscapingFixture"))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, Map.of("document", LIST_ATTRIBUTES))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "document", LIST_ATTRIBUTES, "where", "1=1"))));
	}

	@Test
	void aListTheUserCannotReachIsNotFoundAsOneThatDoesNotExist() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		AgentPrincipal admin = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));

		AgentAnswer hiddenDocument = call(basic, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "document", LIST_ATTRIBUTES));
		AgentAnswer missingDocument = call(basic, AgentToolNames.QUERY, Map.of("module", ADMIN, "document", "NoSuchDocument"));
		AgentAnswer hiddenDefaultList = call(admin, AgentToolNames.QUERY, Map.of("module", ADMIN, "document", "User"));
		AgentAnswer hiddenQuery = call(basic, AgentToolNames.QUERY, Map.of("module", ADMIN, "query", "qUsers"));
		AgentAnswer missingQuery = call(basic, AgentToolNames.QUERY, Map.of("module", ADMIN, "query", "qNoSuchQuery"));
		AgentAnswer missingModule = call(basic, AgentToolNames.QUERY, Map.of("module", "nosuchmodule", "query", "qUsers"));
		assertAll(() -> assertNotFound("There is no document ListAttributes in module kitchensink", hiddenDocument),
					() -> assertNotFound("There is no document NoSuchDocument in module admin", missingDocument),
					() -> assertNotFound("There is no document User in module admin", hiddenDefaultList),
					() -> assertNotFound("There is no query qUsers in module admin", hiddenQuery),
					() -> assertNotFound("There is no query qNoSuchQuery in module admin", missingQuery),
					() -> assertNotFound("There is no query qUsers in module nosuchmodule", missingModule));
	}

	@Test
	void listsWithParametersAndAggregateListsAreUnsupported() {
		AgentPrincipal admin = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));
		// no role in the H2 customer reaches an aggregate list, so the administrator is granted one
		UserImpl granted = spy((UserImpl) admin.user());
		doReturn(Boolean.TRUE).when(granted).canAccess(UserAccess.queryAggregate(ADMIN, "qContactsByContactType"), UxUi.AGENT_NAME);
		AgentPrincipal aggregator = new AgentPrincipal(granted, admin.key(), admin.actedBy(), admin.scopes());

		assertAll(() -> assertRefused(AgentRefusal.UNSUPPORTED, call(admin, AgentToolNames.QUERY, Map.of("module", ADMIN, "query", "qUsersInGroup"))),
					() -> assertRefused(AgentRefusal.UNSUPPORTED, call(aggregator, AgentToolNames.QUERY, Map.of("module", ADMIN, "query", "qContactsByContactType"))),
					() -> assertRefused(AgentRefusal.NOT_FOUND, call(admin, AgentToolNames.QUERY, Map.of("module", ADMIN, "query", "qContactsByContactType"))));
	}

	@Test
	void aListOverADocumentTheUserCannotReadIsNotFound() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		// no role in the H2 customer lists a document it cannot read, so the developer is refused one
		UserImpl refused = spy((UserImpl) dev.user());
		doReturn(Boolean.FALSE).when(refused).canReadDocument(argThat(d -> LIST_ATTRIBUTES.equals(d.getName())));
		AgentPrincipal unread = new AgentPrincipal(refused, dev.key(), dev.actedBy(), dev.scopes());
		List<Object> shown = new ArrayList<>();
		for (Map<String, Object> module : list(result(unread, AgentToolNames.DESCRIBE_SYSTEM, Map.of()), "modules")) {
			for (Map<String, Object> entry : list(module, "lists")) {
				shown.add(entry.get("document"));
			}
			for (Map<String, Object> document : list(module, "documents")) {
				shown.add(document.get("name"));
			}
		}

		assertAll(() -> assertFalse(shown.contains(LIST_ATTRIBUTES), shown.toString()),
					() -> assertTrue(shown.contains("AgentFixtureCategory"), shown.toString()),
					() -> assertNotFound("There is no document ListAttributes in module kitchensink",
											call(unread, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "document", LIST_ATTRIBUTES))),
					() -> assertNotFound("There is no query qEscapingFixture in module kitchensink",
											call(unread, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "query", "qEscapingFixture"))),
					() -> assertNotFound("There is no document ListAttributes in module kitchensink",
											call(unread, AgentToolNames.DESCRIBE_DOCUMENT, Map.of("module", KITCHENSINK, "document", LIST_ATTRIBUTES))),
					() -> assertEquals(List.of(), list(result(unread, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "query", "qAgentFixtureCategories")), "rows"),
											"another document's list"));
	}

	@Test
	void secretColumnsAreNeitherDescribedNorSent() {
		AgentPrincipal admin = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));

		Map<String, Object> answer = result(admin, AgentToolNames.QUERY, Map.of("module", ADMIN, "query", "qUsers"));

		List<Map<String, Object>> rows = list(answer, "rows");
		List<Object> names = new ArrayList<>();
		for (Map<String, Object> column : list(answer, "columns")) {
			names.add(column.get("name"));
		}
		assertAll(() -> assertTrue(names.contains("userName"), names.toString()),
					() -> assertFalse(names.contains("passwordExpired"), "secret"),
					() -> assertFalse(rows.isEmpty(), "the H2 users"),
					() -> assertTrue(rows.stream().noneMatch(r -> ((Map<?, ?>) r.get("values")).containsKey("passwordExpired")), "secret"));
	}

	@Test
	void aUserScopedListShowsOnlyTheUsersOwnRows() {
		UserExtension mine = commit(user("basicUser", BASIC_USER));
		UserExtension theirs = commit(user("otherUser", BASIC_USER));
		commit(snapshot("my snapshot", mine));
		commit(snapshot("their snapshot", theirs));

		Map<String, Object> answer = result(principal(mine), AgentToolNames.QUERY, Map.of("module", ADMIN, "query", "qSnapshots"));

		List<Object> names = new ArrayList<>();
		for (Map<String, Object> row : list(answer, "rows")) {
			names.add(((Map<?, ?>) row.get("values")).get("name"));
		}
		assertAll(() -> assertEquals(List.of("my snapshot"), names),
					() -> assertEquals(Long.valueOf(1), answer.get("totalRows")));
	}

	@Test
	void aDataGroupScopedListShowsOnlyTheGroupsRows() {
		DataGroup ours = dataGroup("ours");
		DataGroup others = dataGroup("others");
		UserExtension member = user("devUser", DEV);
		member.setDataGroup(ours);
		member = commit(member);
		ListAttributes inGroup = listAttributes("in group", 1);
		inGroup.setBizDataGroupId(ours.getBizId());
		commit(inGroup);
		ListAttributes inOtherGroup = listAttributes("in other group", 2);
		inOtherGroup.setBizDataGroupId(others.getBizId());
		commit(inOtherGroup);
		commit(listAttributes("in no group", 3));

		Map<String, Object> answer = result(principal(member), AgentToolNames.QUERY, listAttributes());

		assertAll(() -> assertEquals(List.of("in group"), texts(answer)),
					() -> assertEquals(Long.valueOf(1), answer.get("totalRows")));
	}

	@Test
	void rowsAreSanitisedAsTheListServletSanitisesThem() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		ListAttributes row = listAttributes("sanitised", 1);
		row.setMarkup("<b>bold</b><script>alert(1)</script>");
		commit(row);

		Map<String, Object> answer = result(dev, AgentToolNames.QUERY, listAttributes(filter("text", "equals", "sanitised")));

		Object markup = ((Map<?, ?>) list(answer, "rows").get(0).get("values")).get("markup");
		assertAll(() -> assertTrue(String.valueOf(markup).contains("bold"), String.valueOf(markup)),
					() -> assertFalse(String.valueOf(markup).contains("<script"), String.valueOf(markup)));
	}

	/**
	 * A row with no value in the column does not equal the value, as both browsers' list grids negate a filter; the
	 * other operators still leave it out.
	 */
	@Test
	void notEqualsListsTheRowsWithNoValue() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		commit(listAttributes("alpha", 1));
		commit(listAttributes("beta", 2));
		ListAttributes gamma = listAttributes("gamma", 3);
		gamma.setMemo(null);
		commit(gamma);

		assertAll(() -> assertEquals(List.of("beta", "gamma"), texts(dev, filter("memo", "notEquals", "memo alpha"))),
					() -> assertEquals(List.of("gamma"), texts(dev, filter("memo", "notEquals", "memo alpha"), filter("memo", "notEquals", "memo beta"))),
					() -> assertEquals(List.of("alpha", "beta"), texts(dev, filter("memo", "contains", "memo"))),
					() -> assertEquals(List.of("alpha"), texts(dev, filter("memo", "notEquals", "memo beta"), filter("text", "notEquals", "gamma"))));
	}

	/**
	 * A date on a date-time or timestamp column compares with that whole day, as the browsers' list grids filter a
	 * date-time shown as a date: notEquals leaves the day out and keeps the row with no value; a date-time still compares
	 * exactly; a date is no value for another operator, nor an impossible one for any.
	 */
	@Test
	void aDateOnADateTimeColumnComparesWithTheWholeDay() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		commit(dated("alpha", LocalDateTime.of(2026, Month.JANUARY, 1, 10, 0), LocalDateTime.of(2026, Month.JANUARY, 1, 23, 59, 59)));
		commit(dated("beta", LocalDateTime.of(2026, Month.JANUARY, 2, 0, 0), LocalDateTime.of(2026, Month.JANUARY, 2, 12, 0)));
		commit(dated("delta", LocalDateTime.of(2026, Month.JANUARY, 3, 0, 0), LocalDateTime.of(2026, Month.JANUARY, 5, 0, 0)));
		commit(dated("gamma", null, null));
		String day = "2026-01-02";

		assertAll(() -> assertEquals(List.of("beta"), texts(dev, filter("dateTime", "equals", day))),
					() -> assertEquals(List.of("alpha", "delta", "gamma"), texts(dev, filter("dateTime", "notEquals", day))),
					() -> assertEquals(List.of("alpha"), texts(dev, filter("dateTime", "lessThan", day))),
					() -> assertEquals(List.of("alpha", "beta"), texts(dev, filter("dateTime", "lessThanOrEqualTo", day))),
					() -> assertEquals(List.of("delta"), texts(dev, filter("dateTime", "greaterThan", day))),
					() -> assertEquals(List.of("beta", "delta"), texts(dev, filter("dateTime", "greaterThanOrEqualTo", day))),
					() -> assertEquals(List.of("alpha"), texts(dev, filter("timestamp", "equals", "2026-01-01"))),
					() -> assertEquals(List.of("beta", "delta", "gamma"), texts(dev, filter("timestamp", "notEquals", "2026-01-01"))),
					() -> assertEquals(List.of("alpha", "delta", "gamma"), texts(dev, filter("dateTime", "notEquals", day), filter("timestamp", "notEquals", "2026-01-03"))),
					() -> assertEquals(List.of(), texts(dev, filter("dateTime", "equals", "2026-01-02T00:00:01")), "a date-time compares exactly"),
					() -> assertEquals(List.of("alpha", "delta", "gamma"), texts(dev, filter("dateTime", "notEquals", "2026-01-02T00:00:00"))),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("dateTime", "in", List.of(day))),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("dateTime", "contains", day)),
					() -> assertRefusedFilter(dev, AgentRefusal.TYPE_MISMATCH, filter("dateTime", "equals", "2026-02-30")),
					() -> assertRefusedFilter(dev, AgentRefusal.BAD_REQUEST, filter("dateTime", "null", day)));
	}

	/**
	 * A menu's list of a list model is read by its document and model, as the menu names it, with the model's columns,
	 * filters, sorts and pages; the call names the model only with its document.
	 */
	@Test
	void aMenusListOfAListModelIsReadByItsDocumentAndModel() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		for (String name : List.of("model b", "model a", "model c", "other")) {
			commit(convertersFixture(name));
		}
		Map<String, Object> model = Map.of("module", KITCHENSINK, "document", CONVERTERS_FIXTURE, "model", CONVERTERS_NUMBERS_MODEL);
		Map<String, Object> filtered = with(with(model, "filter", List.of(filter("name", "startsWith", "model"))), "sort", List.of(sort("name", "descending")));

		Map<String, Object> answer = result(dev, AgentToolNames.QUERY, filtered);
		Map<String, Object> page = result(dev, AgentToolNames.QUERY, with(with(filtered, "start", Long.valueOf(1)), "limit", Long.valueOf(1)));
		List<Object> names = new ArrayList<>();
		for (Map<String, Object> row : list(answer, "rows")) {
			names.add(((Map<?, ?>) row.get("values")).get("name"));
		}
		Map<String, Object> name = column(answer, "name");
		assertAll(() -> assertEquals(List.of("model c", "model b", "model a"), names),
					() -> assertEquals(CONVERTERS_NUMBERS_MODEL, answer.get("model")),
					() -> assertEquals(CONVERTERS_FIXTURE, answer.get("document")),
					() -> assertFalse(answer.containsKey("query"), "a model is no query"),
					() -> assertEquals(Boolean.TRUE, name.get("filterable")),
					() -> assertEquals(Boolean.TRUE, name.get("sortable")),
					() -> assertEquals(Long.valueOf(3), page.get("totalRows")),
					() -> assertEquals(Boolean.TRUE, page.get("more")),
					() -> assertEquals(1, list(page, "rows").size()),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, with(model, "filter", List.of(filter("bizKey", "equals", "x"))))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "model", CONVERTERS_NUMBERS_MODEL))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST,
											call(dev, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "query", "qConvertersNumbers", "model", CONVERTERS_NUMBERS_MODEL))));
	}

	/**
	 * A list model is read only as the menu's list serves it: the user can access it as a list in the agent UX/UI and
	 * can read its driving document; otherwise it is not found, as a model that does not exist is.
	 */
	@Test
	void aListModelTheUserCannotReachIsNotFound() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		Map<String, Object> model = Map.of("module", KITCHENSINK, "document", CONVERTERS_FIXTURE, "model", CONVERTERS_NUMBERS_MODEL);
		// the developer's menu item reaches every UX/UI; refused the agent's only, the model is not found
		UserImpl desktopOnly = spy((UserImpl) dev.user());
		doReturn(Boolean.FALSE).when(desktopOnly).canAccess(UserAccess.modelAggregate(KITCHENSINK, CONVERTERS_FIXTURE, CONVERTERS_NUMBERS_MODEL), UxUi.AGENT_NAME);
		UserImpl unread = spy((UserImpl) dev.user());
		doReturn(Boolean.FALSE).when(unread).canReadDocument(argThat(d -> CONVERTERS_FIXTURE.equals(d.getName())));
		String notFound = "There is no model ConvertersNumbersModel of document ConvertersFixture in module kitchensink";

		assertAll(() -> assertNotFound(notFound, call(basic, AgentToolNames.QUERY, model)),
					() -> assertNotFound(notFound, call(new AgentPrincipal(desktopOnly, dev.key(), dev.actedBy(), dev.scopes()), AgentToolNames.QUERY, model)),
					() -> assertNotFound(notFound, call(new AgentPrincipal(unread, dev.key(), dev.actedBy(), dev.scopes()), AgentToolNames.QUERY, model)),
					() -> assertNotFound("There is no model NoSuchModel of document ConvertersFixture in module kitchensink",
											call(dev, AgentToolNames.QUERY, with(model, "model", "NoSuchModel"))),
					() -> assertNotFound("There is no model ConvertersNumbersModel of document ConvertersFixture in module admin",
											call(dev, AgentToolNames.QUERY, with(model, "module", ADMIN))),
					() -> assertNotFound("There is no model ConvertersNumbersModel of document ConvertersFixture in module nosuchmodule",
											call(dev, AgentToolNames.QUERY, with(model, "module", "nosuchmodule"))),
					() -> assertEquals(CONVERTERS_NUMBERS_MODEL, result(dev, AgentToolNames.QUERY, model).get("model"), "the developer reaches it"));
	}

	/**
	 * A list model that only a view's list grid lists is not found, as a model that does not exist is, though the
	 * grid grants its access: such a model may read the view's bean (BatchesModel reads its Communication), which a
	 * query does not give it. The menu's model is still read.
	 */
	@Test
	void aListModelOnlyAViewListsIsNotFound() {
		AgentPrincipal admin = principal(commit(user("viewModelUser", BASIC_USER, SECURITY_ADMINISTRATOR, "admin.DevOps", "admin.MessageAuditor")));
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		List<List<String>> viewModels = List.of(List.of(ADMIN, "Communication", "BatchesModel"),
												List.of(ADMIN, "HeapDumpList", "HeapDumpsModel"),
												List.of(ADMIN, "DataMaintenance", "BackupsModel"),
												List.of(ADMIN, "MessageAudit", "MessageAuditSearchModel"),
												List.of(ADMIN, "MonitoringDashboard", "RequestListModel"),
												List.of(ADMIN, "SystemDashboard", "RecentSecurityLogModel"),
												List.of(KITCHENSINK, "ModelLookupFixture", "LookupValuesModel"));
		List<Executable> checks = new ArrayList<>();
		for (List<String> named : viewModels) {
			String moduleName = named.get(0);
			String documentName = named.get(1);
			String modelName = named.get(2);
			AgentPrincipal principal = KITCHENSINK.equals(moduleName) ? dev : admin;
			checks.add(() -> assertNotFound("There is no model " + modelName + " of document " + documentName + " in module " + moduleName,
											call(principal, AgentToolNames.QUERY, Map.of("module", moduleName, "document", documentName, "model", modelName))));
		}
		checks.add(() -> assertEquals(CONVERTERS_NUMBERS_MODEL,
										result(dev, AgentToolNames.QUERY, Map.of("module", KITCHENSINK, "document", CONVERTERS_FIXTURE, "model", CONVERTERS_NUMBERS_MODEL)).get("model"),
										"the menu's model is read"));
		assertAll(checks);
	}

	/**
	 * A list model is found on the module's menu inside a group, after a group that does not list it: only the menu's
	 * list items are looked at, wherever they are.
	 */
	@Test
	void aListModelInAMenuGroupIsRead() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		ListItem query = new ListItem();
		query.setQueryName("qConvertersNumbers");
		ListItem model = new ListItem();
		model.setDocumentName(CONVERTERS_FIXTURE);
		model.setModelName(CONVERTERS_NUMBERS_MODEL);
		MenuGroup queries = mock(MenuGroup.class);
		doReturn(List.of(query)).when(queries).getItems();
		MenuGroup models = mock(MenuGroup.class);
		doReturn(List.of(model)).when(models).getItems();
		Menu menu = mock(Menu.class);
		doReturn(List.of(queries, models)).when(menu).getItems();
		UserImpl grouped = spy((UserImpl) dev.user());
		doReturn(menu).when(grouped).getModuleMenu(KITCHENSINK);
		Map<String, Object> arguments = Map.of("module", KITCHENSINK, "document", CONVERTERS_FIXTURE, "model", CONVERTERS_NUMBERS_MODEL);

		assertEquals(CONVERTERS_NUMBERS_MODEL,
						result(new AgentPrincipal(grouped, dev.key(), dev.actedBy(), dev.scopes()), AgentToolNames.QUERY, arguments).get("model"));
	}

	/**
	 * Builds a ListAttributes row, unsaved, with a date-time and a timestamp.
	 */
	private static ListAttributes dated(String text, LocalDateTime dateTime, LocalDateTime timestamp) {
		ListAttributes result = listAttributes(text, 1);
		result.setDateTime((dateTime == null) ? null : new DateTime(dateTime));
		result.setTimestamp((timestamp == null) ? null : new Timestamp(timestamp));
		return result;
	}

	/**
	 * Builds a Converters Fixture, unsaved, with a name.
	 */
	private static ConvertersFixture convertersFixture(String name) {
		ConvertersFixture result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.CONVERTERS_FIXTURE);
		result.setName(name);
		result.setBizDataGroupId(null);
		return result;
	}

	/**
	 * Asserts a not-found refusal with its message, which must not tell a hidden list from a missing one.
	 */
	private static void assertNotFound(String message, AgentAnswer answer) {
		assertRefused(AgentRefusal.NOT_FOUND, answer);
		assertEquals(message, answer.message());
	}

	/**
	 * Builds a ListAttributes row, unsaved, with a text, an integer, a decimal2 of the integer, a date in January 2026
	 * on the integer's day, a memo and an enumeration value by the integer.
	 */
	private static ListAttributes listAttributes(String text, int number) {
		ListAttributes result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LIST_ATTRIBUTES);
		result.setText(text);
		result.setNormalInteger(Integer.valueOf(number));
		result.setDecimal2(new Decimal2(number));
		result.setDate(new DateOnly(LocalDate.of(2026, Month.JANUARY, number)));
		result.setMemo("memo " + text);
		result.setConstantEnum(ConstantEnum.values()[(number - 1) % 3]);
		result.setBizDataGroupId(null);
		return result;
	}

	/**
	 * Builds a snapshot owned by a user, unsaved.
	 */
	private static Snapshot snapshot(String name, UserExtension owner) {
		Snapshot result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.SNAPSHOT);
		result.setName(name);
		result.setBizUserId(owner.getBizId());
		result.setBizDataGroupId(null);
		return result;
	}

	/**
	 * The arguments of a query of the ListAttributes default list, with filter terms.
	 */
	private static Map<String, Object> listAttributes(Object... terms) {
		Map<String, Object> result = new HashMap<>();
		result.put("module", KITCHENSINK);
		result.put("document", LIST_ATTRIBUTES);
		if (terms.length > 0) {
			result.put("filter", List.of(terms));
		}
		return result;
	}

	/**
	 * Copies arguments with one more.
	 */
	private static Map<String, Object> with(Map<String, Object> arguments, String name, Object value) {
		Map<String, Object> result = new HashMap<>(arguments);
		result.put(name, value);
		return result;
	}

	/**
	 * A filter term; a {@code null} value is left out.
	 */
	private static Map<String, Object> filter(String binding, String op, Object value) {
		Map<String, Object> result = new HashMap<>();
		result.put("binding", binding);
		result.put("op", op);
		if (value != null) {
			result.put("value", value);
		}
		return result;
	}

	/**
	 * A sort term; a {@code null} direction is left out.
	 */
	private static Map<String, Object> sort(String binding, String direction) {
		Map<String, Object> result = new HashMap<>();
		result.put("binding", binding);
		if (direction != null) {
			result.put("direction", direction);
		}
		return result;
	}

	/**
	 * The texts of the ListAttributes rows that filter terms select, sorted by text.
	 */
	private static List<Object> texts(AgentPrincipal principal, Object... terms) {
		Map<String, Object> arguments = listAttributes(terms);
		arguments.put("sort", List.of(sort("text", null)));
		return texts(result(principal, AgentToolNames.QUERY, arguments));
	}

	/**
	 * The texts of the ListAttributes rows that a filter list selects, sorted by text.
	 */
	private static List<Object> texts(AgentPrincipal principal, List<Object> terms) {
		Map<String, Object> arguments = listAttributes();
		arguments.put("filter", terms);
		arguments.put("sort", List.of(sort("text", null)));
		return texts(result(principal, AgentToolNames.QUERY, arguments));
	}

	/**
	 * The bizIds of a result's rows, in order.
	 */
	private static List<Object> bizIds(Map<String, Object> result) {
		List<Object> bizIds = new ArrayList<>();
		for (Map<String, Object> row : list(result, "rows")) {
			bizIds.add(row.get("bizId"));
		}
		return bizIds;
	}

	/**
	 * The texts of a result's rows, in order.
	 */
	private static List<Object> texts(Map<String, Object> result) {
		List<Object> texts = new ArrayList<>();
		for (Map<String, Object> row : list(result, "rows")) {
			texts.add(((Map<?, ?>) row.get("values")).get("text"));
		}
		return texts;
	}

	/**
	 * Refuses a query of the ListAttributes default list with one filter term.
	 */
	private static void assertRefusedFilter(AgentPrincipal principal, String code, Object term) {
		Map<String, Object> arguments = listAttributes();
		arguments.put("filter", Collections.singletonList(term));
		assertRefused(code, call(principal, AgentToolNames.QUERY, arguments));
	}

	/**
	 * A column of a result, by name.
	 */
	private static Map<String, Object> column(Map<String, Object> result, String name) {
		for (Map<String, Object> column : list(result, "columns")) {
			if (name.equals(column.get("name"))) {
				return column;
			}
		}
		throw new AssertionError("No column " + name);
	}

}
