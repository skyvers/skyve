package sail.parity;

import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.customer.InterceptorMetaData;
import org.skyve.util.JSON;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.RDBMSAuditInterceptor;

/**
 * Reads the audit rows a parity leg wrote on the deployed server, straight from its database with JDBC: every row of
 * the customer's {@code ADM_Audit} written after a watermark, with all of its columns, the agent's {@code actedBy},
 * {@code actionName}, {@code conversationId} and {@code taskRun} and the detail JSON included.
 *
 * <p>Why a direct read and not the agent service: {@code query} answers only a list's columns, and {@code qAudits}
 * has neither the detail nor {@code actionName}, {@code conversationId} and {@code taskRun} (decision 74 keeps them in
 * the edit views);
 * the Audit edit view shows no detail either, and an agent may filter and sort only on a list's own columns
 * ({@code AgentQuery}), by design. So no tool can give the rows the comparison needs. The run-skyve server's H2 database
 * is opened with {@code AUTO_SERVER=TRUE}, which lets this JVM read it while the server runs; any other server's
 * database is read through its own JDBC URL. The reader only selects.
 *
 * <p>A leg's rows are those written after a watermark, the newest {@code millis} before the leg: the one server is used
 * by nothing else while the IT holds its lock, so every row after it is the leg's. They are read in the order they were
 * written, which the comparison aligns them by: by {@code millis}, then as the database can tell (see {@link #since(String)}).
 *
 * <p>Threading: not thread-safe; each call opens and closes its own connection.
 */
public final class AuditReader {
	/** The newest audit row's time for a customer, or null when it has none. */
	private static final String WATERMARK = "select max(millis) from ADM_Audit where bizCustomer = ?";
	/** Every audit row of a customer written after a time, without its order. */
	private static final String SINCE = "select bizId, millis, operation, auditModuleName, auditDocumentName, auditBizId, auditBizKey, " +
											"userName, actedBy, actionName, conversationId, taskRun, auditDetail " +
											"from ADM_Audit where bizCustomer = ? and millis > ? order by millis, ";
	/**
	 * H2's order of the rows written in one millisecond: the order they were written. ADM_Audit's primary key is the
	 * varchar bizId, so H2 2.x keys each row by a row id it takes from a counter as the insert runs
	 * ({@code MVPrimaryIndex.add}: {@code lastKey.incrementAndGet()}), and an update keeps it; the interceptor inserts
	 * each row as it audits ({@code upsertBeanTuple}).
	 */
	private static final String H2_WRITTEN = "_ROWID_";
	/**
	 * Any other database's order of the rows written in one millisecond, which has no portable insertion order
	 * (PostgreSQL's ctid is where a row lies and changes, and SQL Server has no row id): an insert before an update
	 * before a delete, which is their order for any one record, then bizId, which is arbitrary for different records.
	 */
	private static final String OPERATION_THEN_BIZ_ID = "case operation when 'I' then 0 when 'U' then 1 else 2 end, bizId";
	/** The database product name H2's JDBC driver gives. */
	private static final String H2 = "H2";

	/** The database's JDBC URL. */
	private final String url;
	/** The database user. */
	private final String user;
	/** The database user's password. */
	private final String password;
	/** The customer whose rows are read. */
	private final String customerName;

	/**
	 * Creates a reader of a customer's audit rows in a database.
	 *
	 * @param url the database's JDBC URL, such as the run-skyve server's
	 * 			{@code jdbc:h2:file:<run>/content/skyve;IFEXISTS=TRUE;AUTO_SERVER=TRUE}; never {@code null}
	 * @param user the database user; never {@code null}
	 * @param password the database user's password; never {@code null}
	 * @param customerName the customer whose rows are read, such as {@code demo}; never {@code null}
	 */
	public AuditReader(@Nonnull String url, @Nonnull String user, @Nonnull String password, @Nonnull String customerName) {
		this.url = url;
		this.user = user;
		this.password = password;
		this.customerName = customerName;
	}

	/**
	 * Checks that the customer audits its writes: that it declares the {@link RDBMSAuditInterceptor}, which writes the
	 * rows a parity run compares ({@code demo} does; {@code bizhub} does not).
	 *
	 * @param customer the customer as the test JVM's metadata has it; never {@code null}
	 * @throws IllegalStateException naming the customer, if it has no audit interceptor
	 */
	public static void requireAuditInterceptor(@Nonnull Customer customer) {
		String auditor = RDBMSAuditInterceptor.class.getName();
		for (InterceptorMetaData interceptor : customer.getInterceptors()) {
			if (auditor.equals(interceptor.getClassName())) {
				return;
			}
		}
		throw new IllegalStateException("Customer " + customer.getName() + " has no " + auditor +
											", so nothing it saves is audited and a parity run has nothing to compare: run it as a customer that has (demo)");
	}

	/**
	 * Returns the watermark before a leg: the newest audit row's time for the customer.
	 *
	 * @return the time in milliseconds, or 0 if the customer has no audit row
	 * @throws IllegalStateException if the database cannot be read
	 */
	public long watermark() {
		try (Connection connection = DriverManager.getConnection(url, user, password); PreparedStatement statement = connection.prepareStatement(WATERMARK)) {
			statement.setString(1, customerName);
			try (ResultSet result = statement.executeQuery()) {
				result.next();
				long millis = result.getLong(1);
				return result.wasNull() ? 0L : millis;
			}
		}
		catch (SQLException e) {
			throw new IllegalStateException("Could not read the newest audit row of customer " + customerName, e);
		}
	}

	/**
	 * Returns the audit rows of the customer written after a watermark, in the order they were written, as far as the
	 * database can tell ({@link #since(String)}).
	 *
	 * @param watermark the newest row's time before the leg, from {@link #watermark()}
	 * @return the rows, possibly none; never {@code null}
	 * @throws IllegalStateException if the database cannot be read, or a row's detail is not the JSON object of
	 * 			bindings the interceptor writes
	 */
	public @Nonnull List<AuditRow> since(long watermark) {
		List<AuditRow> result = new ArrayList<>();
		try (Connection connection = DriverManager.getConnection(url, user, password);
				PreparedStatement statement = connection.prepareStatement(since(connection.getMetaData().getDatabaseProductName()))) {
			statement.setString(1, customerName);
			statement.setLong(2, watermark);
			try (ResultSet rows = statement.executeQuery()) {
				while (rows.next()) {
					result.add(new AuditRow(rows.getString(1),
											rows.getLong(2),
											rows.getString(3),
											rows.getString(4),
											rows.getString(5),
											rows.getString(6),
											rows.getString(7),
											rows.getString(8),
											rows.getString(9),
											rows.getString(10),
											rows.getString(11),
											rows.getString(12),
											detail(rows.getString(13))));
				}
			}
		}
		catch (SQLException e) {
			throw new IllegalStateException("Could not read the audit rows of customer " + customerName, e);
		}
		return result;
	}

	/**
	 * Returns the statement that reads a customer's audit rows written after a time, in the order they were written:
	 * by {@code millis}, then, for the rows of one millisecond (a parent and its children are often saved in one), as
	 * the database can tell. H2 gives the order they were written ({@link #H2_WRITTEN}); any other database gives an
	 * insert before an update before a delete ({@link #OPERATION_THEN_BIZ_ID}), so one record's rows are in order, and
	 * the order of different records' rows in one millisecond is arbitrary.
	 *
	 * @param databaseProductName the database's product name, as its JDBC driver gives it; may be {@code null}
	 * @return the statement, whose parameters are the customer and the time; never {@code null}
	 */
	static @Nonnull String since(@Nullable String databaseProductName) {
		return SINCE + (H2.equals(databaseProductName) ? H2_WRITTEN : OPERATION_THEN_BIZ_ID);
	}

	/**
	 * Returns the audit rows a leg wrote, and fails loudly if it wrote none: a leg that saves nothing audited compares
	 * nothing, and must not pass as if it matched.
	 *
	 * @param watermark the newest row's time before the leg, from {@link #watermark()}
	 * @param leg names the leg in the failure, such as {@code browser}; never {@code null}
	 * @return the rows, at least one; never {@code null}
	 * @throws IllegalStateException naming the leg and the customer, if the leg wrote no audit row
	 */
	public @Nonnull List<AuditRow> written(long watermark, @Nonnull String leg) {
		List<AuditRow> result = since(watermark);
		if (result.isEmpty()) {
			throw new IllegalStateException("The " + leg + " leg wrote no audit rows for customer " + customerName +
												": it saved nothing audited, or the customer has no audit interceptor, so there is nothing to compare");
		}
		return result;
	}

	/**
	 * Parses an audit detail: the JSON object the interceptor writes, of each audited bean's binding to its values.
	 *
	 * @param json the detail; may be {@code null} for a row that has none
	 * @return the bindings, sorted, each to its values in a sorted, unmodifiable map; never {@code null}
	 * @throws IllegalStateException if the detail is missing, not JSON, or not an object of objects
	 */
	static @Nonnull Map<String, Map<String, Object>> detail(@Nullable String json) {
		if (json == null) {
			throw new IllegalStateException("An audit row has no detail");
		}
		Map<?, ?> parsed;
		try {
			parsed = JSON.unmarshall(json, Map.class);
		}
		catch (Exception e) {
			throw new IllegalStateException("An audit row's detail is not JSON: " + abbreviate(json), e);
		}
		if (parsed == null) {
			throw new IllegalStateException("An audit row's detail is not a JSON object: " + abbreviate(json));
		}
		Map<String, Map<String, Object>> result = new TreeMap<>();
		for (Map.Entry<?, ?> entry : parsed.entrySet()) {
			if (! (entry.getValue() instanceof Map<?, ?> values)) {
				throw new IllegalStateException("An audit row's detail binding " + entry.getKey() + " is not an object: " + abbreviate(json));
			}
			Map<String, Object> node = new TreeMap<>();
			for (Map.Entry<?, ?> value : values.entrySet()) {
				node.put(String.valueOf(value.getKey()), value.getValue());
			}
			result.put(String.valueOf(entry.getKey()), Collections.unmodifiableMap(node));
		}
		return result;
	}

	/**
	 * Shortens a detail for a failure message.
	 *
	 * @param json the detail; never {@code null}
	 * @return its first 200 characters; never {@code null}
	 */
	private static @Nonnull String abbreviate(@Nonnull String json) {
		return (json.length() <= 200) ? json : (json.substring(0, 200) + "...");
	}
}
