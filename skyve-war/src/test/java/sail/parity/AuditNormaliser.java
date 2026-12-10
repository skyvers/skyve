package sail.parity;

import java.time.Instant;
import java.time.format.DateTimeParseException;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.EnumSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.function.UnaryOperator;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Normalises a parity leg's audit rows, so that what legitimately differs between a browser run and an engine run of
 * the same script does not show as a difference (research R5.5.4). The normalisations are the named table
 * {@link Normalisation}, each with its reason; the comparison ({@link AuditComparison}) then compares what is left of
 * each row: its operation, module and document, its user, and every audited value of every bean in its detail.
 *
 * <p>Threading: stateless and thread-safe.
 */
public final class AuditNormaliser {
	/** What a record's id becomes. */
	static final String ID = "{id}";
	/** What a run token becomes. */
	static final String RUN = "{run}";
	/** What a time during the leg becomes. */
	static final String NOW = "{now}";

	/** The audit row's own id, a column the comparison would otherwise compare. */
	static final String BIZ_ID = "bizId";
	/** When the server wrote the row, a column the comparison would otherwise compare. */
	static final String MILLIS = "millis";
	/** The audited record's id. */
	static final String AUDIT_BIZ_ID = "auditBizId";
	/** The audited record's business key. */
	static final String AUDIT_BIZ_KEY = "auditBizKey";
	/** The user whose permissions were used. */
	static final String USER_NAME = "userName";
	/** Who acted for the user. */
	static final String ACTED_BY = "actedBy";
	/** The action that made the change. */
	static final String ACTION_NAME = "actionName";
	/** The agent conversation that made the change. */
	static final String CONVERSATION_ID = "conversationId";
	/** A bean's business key in the detail. */
	static final String BIZ_KEY = "bizKey";

	/** A record's id: a UUID, as Skyve generates them. */
	private static final Pattern UUID = Pattern.compile("[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}");
	/** A run of the characters a run token is made of: lower-case letters and digits (base 36). */
	private static final Pattern BASE_36 = Pattern.compile("[0-9a-z]+");
	/** A date-time or timestamp as the audit detail writes it: ISO 8601 in UTC. */
	private static final Pattern DATE_TIME = Pattern.compile("\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}(\\.\\d+)?Z");
	/** How far before a leg's start a time it wrote may be: a date-time keeps whole minutes, so it can be up to a minute earlier. */
	private static final long CLOCK_SLACK_MILLIS = 60_000L;

	/**
	 * A parity leg's time: from just before it started to just after it ended, on the one machine's clock (the IT and
	 * the server it runs against share it).
	 *
	 * @param name the leg's name, such as {@code browser}; never {@code null}
	 * @param startMillis when the leg started
	 * @param endMillis when the leg ended
	 */
	public record Leg(@Nonnull String name, long startMillis, long endMillis) {
		/**
		 * Checks the leg's times are in order.
		 */
		public Leg {
			if (endMillis < startMillis) {
				throw new IllegalArgumentException("Leg " + name + " ends before it starts");
			}
		}

		/**
		 * Indicates if a time is in the leg: from a minute before it started to a minute after it ended.
		 *
		 * @param millis the time
		 * @return {@code true} if it is
		 */
		boolean during(long millis) {
			return (millis >= (startMillis - CLOCK_SLACK_MILLIS)) && (millis <= (endMillis + CLOCK_SLACK_MILLIS));
		}
	}

	/**
	 * An audit row after normalisation: what the comparison compares.
	 *
	 * @param operation {@code I}, {@code U} or {@code D}; never {@code null}
	 * @param document the audited record's {@code module.document}; never {@code null}
	 * @param columns the row's columns that are left to compare, by name; never {@code null}
	 * @param nodes the detail's beans that are left to compare, by binding, each to its values; never {@code null}
	 * @param source the row as it was read; never {@code null}
	 */
	public record Operation(@Nonnull String operation,
							@Nonnull String document,
							@Nonnull Map<String, Object> columns,
							@Nonnull Map<String, Map<String, Object>> nodes,
							@Nonnull AuditRow source) {
		/**
		 * Returns what aligns the operation with the other leg's: its operation and document.
		 *
		 * @return the key, such as {@code I kitchensink.ConvertersFixture}; never {@code null}
		 */
		@Nonnull String key() {
			return operation + ' ' + document;
		}
	}

	/**
	 * The normalisations, in the order they are applied: each says what differs between two legs of the same script
	 * that is not a difference in what was saved, and what is done to it.
	 */
	public enum Normalisation {
		/** The audit row's own id and time. */
		AUDIT_ROW("the audit row's own bizId and millis",
					"when and as which row the server wrote it: never the same in two legs; dropped") {
			@Override
			void row(@Nonnull Map<String, Object> columns, @Nonnull Map<String, Map<String, Object>> nodes, @Nonnull Leg leg) {
				columns.remove(BIZ_ID);
				columns.remove(MILLIS);
			}
		},
		/** The agent's audit columns. */
		AGENT_COLUMNS("actedBy, actionName and conversationId",
						"filled for an agent's changes only (decision 74): null in the browser leg, the token, action and conversation in the engine leg; dropped (the IT checks the engine leg's rows are the agent's by actedBy)") {
			@Override
			void row(@Nonnull Map<String, Object> columns, @Nonnull Map<String, Map<String, Object>> nodes, @Nonnull Leg leg) {
				columns.remove(ACTED_BY);
				columns.remove(ACTION_NAME);
				columns.remove(CONVERSATION_ID);
			}
		},
		/** Record ids. */
		RECORD_IDS("every record id: the audited record's, each bean's bizId in the detail, and any id-typed value",
					"generated afresh for each insert, so never the same in two legs; each becomes " + ID) {
			@Override
			void row(@Nonnull Map<String, Object> columns, @Nonnull Map<String, Map<String, Object>> nodes, @Nonnull Leg leg) {
				replaceValues(columns, nodes, value -> UUID.matcher(value).replaceAll(ID));
			}
		},
		/** The run token. */
		RUN_TOKEN("the run token in any text",
					"{run} is a base-36 time token made afresh for each run (RunState), so each leg has its own; a token of the leg's time becomes " + RUN + ", found after capture, so RunState needs no new API (P14)") {
			@Override
			void row(@Nonnull Map<String, Object> columns, @Nonnull Map<String, Map<String, Object>> nodes, @Nonnull Leg leg) {
				replaceValues(columns, nodes, value -> runTokens(value, leg));
			}
		},
		/** Business keys. */
		BIZ_KEYS("the audited record's bizKey and each bean's bizKey in the detail",
					"computed from the bean's fields, which are compared themselves, and may hold an id, a time or the run token; dropped") {
			@Override
			void row(@Nonnull Map<String, Object> columns, @Nonnull Map<String, Map<String, Object>> nodes, @Nonnull Leg leg) {
				columns.remove(AUDIT_BIZ_KEY);
				for (Map<String, Object> node : nodes.values()) {
					node.remove(BIZ_KEY);
				}
			}
		},
		/** Times set during the leg. */
		NOW_TIMES("a date-time or timestamp of the leg's own time",
					"stamped when the record was saved (a created or changed time, a default of now), so each leg has its own; becomes " + NOW + ". A date-time a script types is far from the run's time and stays") {
			@Override
			void row(@Nonnull Map<String, Object> columns, @Nonnull Map<String, Map<String, Object>> nodes, @Nonnull Leg leg) {
				replaceValues(columns, nodes, value -> now(value, leg));
			}
		},
		/** The order of rows written at once. */
		ROW_ORDER("the order of rows written in the same millisecond",
					"one save writes a record's rows in the persistence's flush order, not the script's, so rows of one moment are put in order of their operation, document and values") {
			@Override
			void rows(@Nonnull List<Operation> operations) {
				operations.sort(Comparator.comparingLong((Operation o) -> o.source().millis())
											.thenComparing(o -> o.key() + ' ' + o.columns() + ' ' + o.nodes()));
			}
		};

		/** What is normalised. */
		private final String what;
		/** Why it differs legitimately, and what is done to it. */
		private final String reason;

		/**
		 * Creates a normalisation.
		 *
		 * @param what what is normalised; never {@code null}
		 * @param reason why it differs legitimately, and what is done to it; never {@code null}
		 */
		Normalisation(@Nonnull String what, @Nonnull String reason) {
			this.what = what;
			this.reason = reason;
		}

		/**
		 * Returns what is normalised.
		 *
		 * @return the text; never {@code null}
		 */
		public @Nonnull String what() {
			return what;
		}

		/**
		 * Returns why it differs legitimately between legs, and what is done to it.
		 *
		 * @return the text; never {@code null}
		 */
		public @Nonnull String reason() {
			return reason;
		}

		/**
		 * Normalises one row's columns and detail in place. Does nothing unless the normalisation is of a row.
		 *
		 * @param columns the row's columns; never {@code null}
		 * @param nodes the row's detail beans; never {@code null}
		 * @param leg the leg that wrote the row; never {@code null}
		 */
		void row(@Nonnull Map<String, Object> columns, @Nonnull Map<String, Map<String, Object>> nodes, @Nonnull Leg leg) {
			// a normalisation of the rows' order changes no row
		}

		/**
		 * Normalises the leg's rows in place, after every row is. Does nothing unless the normalisation is of the rows.
		 *
		 * @param operations the leg's rows; never {@code null}
		 */
		void rows(@Nonnull List<Operation> operations) {
			// a normalisation of a row changes no order
		}
	}

	/**
	 * Returns the normalisations as a table, one line each, for the IT's report.
	 *
	 * @return the table; never {@code null}
	 */
	public static @Nonnull String table() {
		StringBuilder result = new StringBuilder(1024);
		for (Normalisation normalisation : Normalisation.values()) {
			result.append(normalisation.name()).append(": ").append(normalisation.what()).append(": ").append(normalisation.reason()).append('\n');
		}
		return result.toString();
	}

	/** Not made: the normaliser's methods are static. */
	private AuditNormaliser() {
	}

	/**
	 * Normalises a leg's audit rows with every normalisation of the table.
	 *
	 * @param rows the leg's rows, in the order they were written; never {@code null}
	 * @param leg the leg; never {@code null}
	 * @return the rows normalised, in their normalised order; never {@code null}
	 */
	public static @Nonnull List<Operation> normalise(@Nonnull List<AuditRow> rows, @Nonnull Leg leg) {
		return normalise(rows, leg, EnumSet.allOf(Normalisation.class));
	}

	/**
	 * Normalises a leg's audit rows with some of the normalisations, in the table's order: the unit tests leave each
	 * out in turn, to show that it is needed.
	 *
	 * @param rows the leg's rows, in the order they were written; never {@code null}
	 * @param leg the leg; never {@code null}
	 * @param applied the normalisations to apply; never {@code null}
	 * @return the rows normalised, in their normalised order; never {@code null}
	 */
	static @Nonnull List<Operation> normalise(@Nonnull List<AuditRow> rows, @Nonnull Leg leg, @Nonnull Set<Normalisation> applied) {
		List<Operation> result = new ArrayList<>(rows.size());
		for (AuditRow row : rows) {
			Map<String, Object> columns = columns(row);
			Map<String, Map<String, Object>> nodes = new TreeMap<>();
			for (Map.Entry<String, Map<String, Object>> node : row.detail().entrySet()) {
				nodes.put(node.getKey(), new TreeMap<>(node.getValue()));
			}
			for (Normalisation normalisation : applied) {
				normalisation.row(columns, nodes, leg);
			}
			result.add(new Operation(row.operation(), row.moduleName() + '.' + row.documentName(), columns, nodes, row));
		}
		for (Normalisation normalisation : applied) {
			normalisation.rows(result);
		}
		return result;
	}

	/**
	 * Returns a row's columns that a normalisation may change or drop, by name: all but its operation, module and
	 * document (which align it) and its detail (its beans).
	 *
	 * @param row the row; never {@code null}
	 * @return the columns, in a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> columns(@Nonnull AuditRow row) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(BIZ_ID, row.bizId());
		result.put(MILLIS, Long.valueOf(row.millis()));
		result.put(AUDIT_BIZ_ID, row.auditBizId());
		result.put(AUDIT_BIZ_KEY, row.auditBizKey());
		result.put(USER_NAME, row.userName());
		result.put(ACTED_BY, row.actedBy());
		result.put(ACTION_NAME, row.actionName());
		result.put(CONVERSATION_ID, row.conversationId());
		return result;
	}

	/**
	 * Changes the text values of a row's columns and detail.
	 *
	 * @param columns the row's columns; never {@code null}
	 * @param nodes the row's detail beans; never {@code null}
	 * @param change what a text value becomes; never {@code null}
	 */
	static void replaceValues(@Nonnull Map<String, Object> columns,
								@Nonnull Map<String, Map<String, Object>> nodes,
								@Nonnull UnaryOperator<String> change) {
		replaceValues(columns, change);
		for (Map<String, Object> node : nodes.values()) {
			replaceValues(node, change);
		}
	}

	/**
	 * Changes the text values of a map.
	 *
	 * @param values the map; never {@code null}
	 * @param change what a text value becomes; never {@code null}
	 */
	private static void replaceValues(@Nonnull Map<String, Object> values, @Nonnull UnaryOperator<String> change) {
		for (Map.Entry<String, Object> entry : values.entrySet()) {
			if (entry.getValue() instanceof String text) {
				entry.setValue(change.apply(text));
			}
		}
	}

	/**
	 * Replaces each run token of a leg in a text: each base-36 word of a token's length, inside any run of lower-case
	 * letters and digits (a token may follow text, as in {@code jane{run}}), whose time is during the leg.
	 *
	 * @param text the text; never {@code null}
	 * @param leg the leg; never {@code null}
	 * @return the text with {@value #RUN} for each token; never {@code null}
	 */
	static @Nonnull String runTokens(@Nonnull String text, @Nonnull Leg leg) {
		long from = leg.startMillis();
		long to = leg.endMillis();
		int length = Long.toString(from, Character.MAX_RADIX).length();
		StringBuilder result = new StringBuilder(text.length());
		Matcher run = BASE_36.matcher(text);
		int copied = 0;
		while (run.find()) {
			int end = run.end();
			int i = run.start();
			while (i + length <= end) {
				long millis = Long.parseLong(text.substring(i, i + length), Character.MAX_RADIX);
				if ((millis >= from) && (millis <= to)) {
					result.append(text, copied, i).append(RUN);
					i += length;
					copied = i;
				}
				else {
					i++;
				}
			}
		}
		return result.append(text, copied, text.length()).toString();
	}

	/**
	 * Replaces a date-time or timestamp of the leg's time with {@value #NOW}.
	 *
	 * @param text the value; never {@code null}
	 * @param leg the leg; never {@code null}
	 * @return {@value #NOW}, or the value if it is not a date-time of the leg's time; never {@code null}
	 */
	static @Nonnull String now(@Nonnull String text, @Nonnull Leg leg) {
		if (! DATE_TIME.matcher(text).matches()) {
			return text;
		}
		Long millis = millis(text);
		return ((millis != null) && leg.during(millis.longValue())) ? NOW : text;
	}

	/**
	 * Parses an ISO 8601 instant.
	 *
	 * @param text the text; never {@code null}
	 * @return the instant in milliseconds, or {@code null} if it is not one
	 */
	private static @Nullable Long millis(@Nonnull String text) {
		try {
			return Long.valueOf(Instant.parse(text).toEpochMilli());
		}
		catch (@SuppressWarnings("unused") DateTimeParseException e) {
			// a value of the shape that is not a real time, such as month 13, is a value to compare, not a time
			return null;
		}
	}
}
