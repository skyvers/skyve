package sail.parity;

import java.util.Map;
import java.util.TreeMap;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import sail.parity.AuditNormaliser.Leg;

/**
 * Audit rows for the parity unit tests, from real audit JSON: the insert that {@code pf/pf-converters-dates.xml}'s
 * browser leg wrote for its record a on the deployed server (2026-12-10, customer demo, run token
 * {@value #BROWSER_TOKEN}), and an engine leg's row of the same save, which differs from it only in what legitimately
 * differs: the ids, the run token, the time and the agent's columns.
 */
final class AuditFixtures {
	/** The browser leg's run token. */
	static final String BROWSER_TOKEN = "mxhdbq6f";
	/** When the browser leg's row was written. */
	static final long BROWSER_MILLIS = 1796895749678L;
	/** The browser leg: its run token's time is 1796895734343. */
	static final Leg BROWSER = new Leg("browser", 1796895734000L, 1796895810000L, BROWSER_TOKEN);
	/** When the engine leg started: ten minutes after the browser leg ended. */
	private static final long ENGINE_START = 1796896410000L;
	/** The engine leg's run token, made as RunState makes one. */
	static final String ENGINE_TOKEN = Long.toString(ENGINE_START + 5L, Character.MAX_RADIX);
	/** The engine leg. */
	static final Leg ENGINE = new Leg("engine", ENGINE_START, ENGINE_START + 120_000L, ENGINE_TOKEN);
	/** When the engine leg's row was written. */
	static final long ENGINE_MILLIS = ENGINE_START + 15_000L;

	/** The record's id in the browser leg. */
	private static final String BROWSER_RECORD = "01a25f55-2994-7ba1-a096-678430115822";
	/** The inline grid row's id in the browser leg. */
	private static final String BROWSER_ROW = "01a25f55-3251-77e3-9321-d8fe13604cc9";

	/** The detail of the browser leg's insert, as the interceptor wrote it. */
	static final String DETAIL = """
			{
				"": {
					"bizId": "01a25f55-2994-7ba1-a096-678430115822",
					"bizKey": "SAIL dates mxhdbq6f a",
					"ddMmYyyy": "2026-06-05",
					"ddMmYyyyDateTime": null,
					"ddMmYyyyHh24Mi": null,
					"ddMmYyyyHh24MiSs": null,
					"ddMmYyyyHhMi": null,
					"ddMmYyyyHhMiSs": null,
					"ddMmYyyyTimestamp": null,
					"ddMmmYyyy": "2026-06-05",
					"ddMmmYyyyDateTime": null,
					"ddMmmYyyyHh24Mi": null,
					"ddMmmYyyyHh24MiSs": null,
					"ddMmmYyyyHhMi": null,
					"ddMmmYyyyHhMiSs": null,
					"ddMmmYyyyTimestamp": null,
					"decimal10DollarsAndCents": null,
					"decimal10Integer": null,
					"decimal10IntegerPercentage": null,
					"decimal10OneDecimalPlace": null,
					"decimal10TwoDecimalPlaces": null,
					"decimal10TwoDecimalPlacesPercentage": null,
					"decimal2DollarsAndCents": null,
					"decimal2DollarsAndCentsAbsolute": null,
					"decimal2Integer": null,
					"decimal2IntegerPercentage": null,
					"decimal2OneDecimalPlace": null,
					"decimal5DollarsAndCents": null,
					"decimal5Integer": null,
					"decimal5IntegerPercentage": null,
					"decimal5OneDecimalPlace": null,
					"decimal5TimeDuration": null,
					"decimal5TwoDecimalPlaces": null,
					"decimal5TwoDecimalPlacesPercentage": null,
					"hh24Mi": null,
					"hh24MiSs": null,
					"hhMi": null,
					"hhMiSs": null,
					"integerSeparator": null,
					"longIntegerSeparator": null,
					"mmDdYyyy": "2026-06-05",
					"mmDdYyyyDateTime": null,
					"mmDdYyyyHh24Mi": null,
					"mmDdYyyyHh24MiSs": null,
					"mmDdYyyyHhMi": null,
					"mmDdYyyyHhMiSs": null,
					"mmDdYyyyTimestamp": null,
					"mmmDdYyyy": "2026-06-05",
					"mmmDdYyyyDateTime": null,
					"mmmDdYyyyHh24Mi": null,
					"mmmDdYyyyHh24MiSs": null,
					"mmmDdYyyyHhMi": null,
					"mmmDdYyyyHhMiSs": null,
					"mmmDdYyyyTimestamp": null,
					"name": "SAIL dates mxhdbq6f a",
					"plainDecimal2": null,
					"simplePercentage": null,
					"yyyyMmDd": "2026-06-05",
					"yyyyMmDdDateTime": null,
					"yyyyMmDdHh24Mi": null,
					"yyyyMmDdHh24MiSs": null,
					"yyyyMmDdHhMi": null,
					"yyyyMmDdHhMiSs": null,
					"yyyyMmDdTimestamp": null
				},
				"dateRows[0]": {
					"bizId": "01a25f55-3251-77e3-9321-d8fe13604cc9",
					"bizKey": "Converters Fixture Row",
					"ddMmYyyy": "2026-05-06",
					"ddMmYyyyDateTime": null,
					"ddMmYyyyHh24Mi": null,
					"ddMmYyyyHh24MiSs": null,
					"ddMmYyyyHhMi": null,
					"ddMmYyyyHhMiSs": null,
					"ddMmYyyyTimestamp": null,
					"ddMmmYyyy": "2026-05-06",
					"ddMmmYyyyDateTime": null,
					"ddMmmYyyyHh24Mi": null,
					"ddMmmYyyyHh24MiSs": null,
					"ddMmmYyyyHhMi": null,
					"ddMmmYyyyHhMiSs": null,
					"ddMmmYyyyTimestamp": null,
					"decimal10DollarsAndCents": null,
					"decimal10Integer": null,
					"decimal10IntegerPercentage": null,
					"decimal10OneDecimalPlace": null,
					"decimal10TwoDecimalPlaces": null,
					"decimal10TwoDecimalPlacesPercentage": null,
					"decimal2DollarsAndCents": null,
					"decimal2DollarsAndCentsAbsolute": null,
					"decimal2Integer": null,
					"decimal2IntegerPercentage": null,
					"decimal2OneDecimalPlace": null,
					"decimal5DollarsAndCents": null,
					"decimal5Integer": null,
					"decimal5IntegerPercentage": null,
					"decimal5OneDecimalPlace": null,
					"decimal5TimeDuration": null,
					"decimal5TwoDecimalPlaces": null,
					"decimal5TwoDecimalPlacesPercentage": null,
					"hh24Mi": null,
					"hh24MiSs": null,
					"hhMi": null,
					"hhMiSs": null,
					"integerSeparator": null,
					"longIntegerSeparator": null,
					"mmDdYyyy": "2026-05-06",
					"mmDdYyyyDateTime": null,
					"mmDdYyyyHh24Mi": null,
					"mmDdYyyyHh24MiSs": null,
					"mmDdYyyyHhMi": null,
					"mmDdYyyyHhMiSs": null,
					"mmDdYyyyTimestamp": null,
					"mmmDdYyyy": "2026-05-06",
					"mmmDdYyyyDateTime": null,
					"mmmDdYyyyHh24Mi": null,
					"mmmDdYyyyHh24MiSs": null,
					"mmmDdYyyyHhMi": null,
					"mmmDdYyyyHhMiSs": null,
					"mmmDdYyyyTimestamp": null,
					"simplePercentage": null,
					"yyyyMmDd": "2026-05-06",
					"yyyyMmDdDateTime": null,
					"yyyyMmDdHh24Mi": null,
					"yyyyMmDdHh24MiSs": null,
					"yyyyMmDdHhMi": null,
					"yyyyMmDdHhMiSs": null,
					"yyyyMmDdTimestamp": null
				}
			}
			""";

	/** Not made: the fixtures are static. */
	private AuditFixtures() {
	}

	/**
	 * Returns a row of the browser leg's record a.
	 *
	 * @param operation {@code I}, {@code U} or {@code D}; never {@code null}
	 * @param millis when it was written
	 * @return the row; never {@code null}
	 */
	static @Nonnull AuditRow browserRow(@Nonnull String operation, long millis) {
		return new AuditRow("01a25f55-2a2e-7000-8000-00000000000" + operation.toLowerCase(),
							millis,
							operation,
							"kitchensink",
							"ConvertersFixture",
							BROWSER_RECORD,
							"SAIL dates " + BROWSER_TOKEN + " a",
							"admin",
							null,
							null,
							null,
							null,
							AuditReader.detail(DETAIL));
	}

	/**
	 * Returns the engine leg's row of the same save of record a: other ids, the engine's run token, and the agent's
	 * columns.
	 *
	 * @param operation {@code I}, {@code U} or {@code D}; never {@code null}
	 * @param millis when it was written
	 * @return the row; never {@code null}
	 */
	static @Nonnull AuditRow engineRow(@Nonnull String operation, long millis) {
		String engineRecord = "01a25f61-0b7c-7d10-9e2a-5b4c3d2e1f00";
		String detail = DETAIL.replace(BROWSER_RECORD, engineRecord)
								.replace(BROWSER_ROW, "01a25f61-0c01-7aa2-8b33-6c5d4e3f2a10")
								.replace(BROWSER_TOKEN, ENGINE_TOKEN);
		return new AuditRow("01a25f61-0d00-7000-8000-00000000000" + operation.toLowerCase(),
							millis,
							operation,
							"kitchensink",
							"ConvertersFixture",
							engineRecord,
							"SAIL dates " + ENGINE_TOKEN + " a",
							"admin",
							"agent token parity (01a25f60)",
							"Save",
							"7d2c9a4e-3b1f-4e6a-9c8d-1a2b3c4d5e6f",
							null,
							AuditReader.detail(detail));
	}

	/**
	 * Returns a copy of a row with one value of its detail changed.
	 *
	 * @param row the row; never {@code null}
	 * @param binding the bean's binding, {@code ""} for the record; never {@code null}
	 * @param name the value's name; never {@code null}
	 * @param value the new value; may be {@code null}
	 * @return the copy; never {@code null}
	 */
	static @Nonnull AuditRow with(@Nonnull AuditRow row, @Nonnull String binding, @Nonnull String name, @Nullable Object value) {
		Map<String, Map<String, Object>> detail = new TreeMap<>(row.detail());
		Map<String, Object> node = new TreeMap<>(detail.get(binding));
		node.put(name, value);
		detail.put(binding, node);
		return new AuditRow(row.bizId(),
							row.millis(),
							row.operation(),
							row.moduleName(),
							row.documentName(),
							row.auditBizId(),
							row.auditBizKey(),
							row.userName(),
							row.actedBy(),
							row.actionName(),
							row.conversationId(),
							row.taskRun(),
							detail);
	}
}
