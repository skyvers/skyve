package org.skyve.impl.agent;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.security.SecureRandom;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HexFormat;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;

import org.skyve.CORE;
import org.skyve.agent.AgentScope;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.SecurityUtil;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Issues, finds, touches and revokes the bearer tokens that users issue for agents ({@code admin.AgentToken}; its SQL
 * names the tables as the metadata does, and the columns by the attribute names, which {@code AgentTokensNamesTest}
 * pins to the generated domain).
 *
 * <p>A token is {@code skyve_} followed by 43 base64url characters (32 bytes from {@link SecureRandom}), 49 characters
 * in all; the prefix lets secret scanners find a leaked one. Only its SHA-256 hash, in lower case hexadecimal, is
 * stored: the token has that much randomness, so it needs no slow hash. The token itself is returned once, by
 * {@link #issue(User, String, int, String)}, and never stored or logged.
 *
 * <p>A token is made only by {@link #issue(User, String, int, String)} and never changed after: the token's bizlet refuses any
 * other save ({@link #isBeingIssued(Bean)}).
 *
 * <p>Threading: every method works on the calling thread's persistence (or, for {@link #touch(TokenRow)}, a temporary
 * one) and may be called from any thread that has one. The state kept is per thread (the token being issued) or
 * concurrent (when {@link #touch(TokenRow)} last wrote each token).
 */
public final class AgentTokens {
	/** The prefix of every token. */
	public static final String TOKEN_PREFIX = "skyve_";

	/** The length of every token: the prefix and 43 base64url characters. */
	public static final int TOKEN_LENGTH = 49;

	/** The most tokens that have not expired a user may hold at once. */
	public static final int MAX_LIVE_TOKENS = 10;

	/** The longest lifetime of a token, in days. */
	public static final int MAX_DAYS = 90;

	/** The document of agent tokens, in the admin module. */
	public static final String AGENT_TOKEN_DOCUMENT_NAME = "AgentToken";

	/** The code of the scope that lets an agent read: {@link AgentScope#read}'s name. */
	public static final String READ_SCOPE = AgentScope.read.name();

	/** The code of the scope that lets an agent read and write: {@link AgentScope#write}'s name. */
	public static final String WRITE_SCOPE = AgentScope.write.name();

	/** The least time between two writes of a token's last use, in milliseconds (5 minutes). */
	static final long TOUCH_INTERVAL_MILLIS = 5L * 60L * 1000L;

	/** A day, in milliseconds. */
	private static final long DAY_MILLIS = 24L * 60L * 60L * 1000L;
	/** The randomness of a token, in bytes. */
	private static final int TOKEN_BYTES = 32;
	/** The source of every token's randomness. */
	private static final SecureRandom RANDOM = new SecureRandom();

	/**
	 * The token that {@link #issue(User, String, int, String)} is saving on this thread, if any: set by {@code issue} just
	 * before its save and removed in a {@code finally} just after, so it is set only while the token's bizlet runs for
	 * that save.
	 */
	private static final ThreadLocal<Bean> ISSUING = new ThreadLocal<>();

	/**
	 * When {@link #touch(TokenRow)} last wrote each token (millis by token bizId), so that one thread writes a token per
	 * {@link #TOUCH_INTERVAL_MILLIS}. Entries older than the interval are evicted whenever a token is written, so the map
	 * holds only the tokens written in the last interval.
	 */
	private static final ConcurrentHashMap<String, Long> LAST_WRITES = new ConcurrentHashMap<>();

	/** The token's user: {@code AgentToken.userPropertyName} (its column is this and {@code _id}). */
	static final String USER_ATTRIBUTE_NAME = "user";
	/** What the user calls the agent: {@code AgentToken.namePropertyName}. */
	static final String NAME_ATTRIBUTE_NAME = "name";
	/** The lifetime chosen, in days (not stored): {@code AgentToken.daysPropertyName}. */
	static final String DAYS_ATTRIBUTE_NAME = "days";
	/** The token's SHA-256 hash, also the parameter that carries it: {@code AgentToken.tokenHashPropertyName}. */
	static final String TOKEN_HASH_ATTRIBUTE_NAME = "tokenHash";
	/** The token's scope code: {@code AgentToken.scopePropertyName}. */
	static final String SCOPE_ATTRIBUTE_NAME = "scope";
	/** When the token was issued: {@code AgentToken.issuedPropertyName}. */
	static final String ISSUED_ATTRIBUTE_NAME = "issued";
	/** When the token stops working: {@code AgentToken.expiresPropertyName}. */
	static final String EXPIRES_ATTRIBUTE_NAME = "expires";
	/** When the token was last used: {@code AgentToken.lastUsedPropertyName}. */
	static final String LAST_USED_ATTRIBUTE_NAME = "lastUsed";

	/** The column of the token's user (an association's column is its name and {@code _id}). */
	private static final String USER_COLUMN = USER_ATTRIBUTE_NAME + "_id";
	/** The SQL parameter of a user's bizId. */
	private static final String USER_ID = "userId";
	/** The SQL parameter of the time now. */
	private static final String NOW = "now";
	/** The start of every query's condition. */
	private static final String WHERE = " where ";
	/** The name and id of the super user that records a token's last use. */
	private static final String TOUCH_USER_NAME = "agentTokens";

	/**
	 * A stored token, as {@link #find(String)} reads it, for the code that authenticates a request.
	 *
	 * @param bizId	The token's id: an agent's stable key, and (its first 8 characters) how the audit names the token.
	 * @param customerName	The customer of the token's user.
	 * @param userId	The bizId of the token's user: the caller checks that the user it resolves by name is this one.
	 * @param userName	The user name of the token's user (not prefixed by the customer).
	 * @param name	What the user called the agent.
	 * @param scope	The code of the token's scope: the name of an {@link AgentScope}.
	 * @param expires	When the token stops working; the caller refuses the token from then on.
	 * @param lastUsed	When the token was last used, or {@code null} if it never was.
	 */
	public record TokenRow(@Nonnull String bizId,
							@Nonnull String customerName,
							@Nonnull String userId,
							@Nonnull String userName,
							@Nonnull String name,
							@Nonnull String scope,
							@Nonnull Timestamp expires,
							@Nullable Timestamp lastUsed) {
	}

	/**
	 * A token just issued: the token itself, to show once, and its saved row.
	 *
	 * @param token	The token: {@code skyve_} and 43 base64url characters. It cannot be had again.
	 * @param bean	The saved {@code admin.AgentToken}.
	 */
	public record Issued(@Nonnull String token, @Nonnull PersistentBean bean) {
	}

	/**
	 * Prevents instantiation.
	 */
	private AgentTokens() {
	}

	/**
	 * Whether a code is the name of an {@link AgentScope}, exactly (case matters).
	 *
	 * @param scope	The code.
	 * @return	{@code true} when an agent scope has that name.
	 */
	private static boolean isScope(@Nonnull String scope) {
		for (AgentScope candidate : AgentScope.values()) {
			if (candidate.name().equals(scope)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Issues a token for an agent to act for a user, saves its row, and returns the token, which is not kept anywhere,
	 * with the row.
	 *
	 * <p>Refused, with nothing saved, unless the user may use agents ({@link User#canUseAgents()}), is not the
	 * customer's public user, and holds fewer than {@value #MAX_LIVE_TOKENS} tokens that have not expired,
	 * {@code days} is from 1 to {@value #MAX_DAYS}, and {@code scope} is the name of an {@link AgentScope}.
	 *
	 * <p>Side effects: saves an {@code admin.AgentToken} (audited, so its insert is in the audit, without the hash) on the
	 * calling thread's persistence, which commits it with the caller's transaction; writes an "Agent Token Issued" security
	 * log entry with the token's name, id, lifetime and scope, never the token.
	 *
	 * @param user	The user the agent will act for, who is issuing the token; normally the thread's persistence user.
	 * @param name	What the user calls the agent.
	 * @param days	The token's lifetime in days, from 1 to {@value #MAX_DAYS}.
	 * @param scope	The code of the token's scope, the name of an {@link AgentScope}: {@code read}, or {@code write},
	 * 				which lets the agent change data too (the {@code admin.AgentToken} scope's codes).
	 * @return	The token, to show once, and its saved row.
	 * @throws ValidationException	When the user may not use agents or is the customer's public user, {@code days} is out
	 * 								of range, {@code scope} names no agent scope, the user already holds
	 * 								{@value #MAX_LIVE_TOKENS} live tokens, or the row does not validate (no name, say).
	 */
	public static @Nonnull Issued issue(@Nonnull User user, @Nonnull String name, int days, @Nonnull String scope) {
		if (! user.canUseAgents()) {
			throw new ValidationException(new Message("admin.agentToken.actions.issue.notAllowed"));
		}
		if (ProvidedRepositoryFactory.isPublicUser(user, ProvidedRepositoryFactory.getNullSafe())) {
			throw new ValidationException(new Message("admin.agentToken.actions.issue.publicUser"));
		}
		if ((days < 1) || (days > MAX_DAYS)) {
			throw new ValidationException(new Message(DAYS_ATTRIBUTE_NAME, "admin.agentToken.days.validationMessage"));
		}
		if (! isScope(scope)) {
			throw new ValidationException(new Message(SCOPE_ATTRIBUTE_NAME, "admin.agentToken.scope.validationMessage"));
		}

		Persistence persistence = CORE.getPersistence();
		String userId = user.getId();
		Timestamp now = new Timestamp();
		String countLive = "select count(*) from " + tokenTable() +
							WHERE + USER_COLUMN + " = :" + USER_ID + " and " + EXPIRES_ATTRIBUTE_NAME + " > :" + NOW;
		int live = persistence.newSQL(countLive)
								.putParameter(USER_ID, userId, false)
								.putParameter(NOW, now)
								.scalarResults(Number.class)
								.get(0)
								.intValue();
		if (live >= MAX_LIVE_TOKENS) {
			throw new ValidationException(new Message(Util.nullSafeI18n("admin.agentToken.actions.issue.tooMany",
																			String.valueOf(MAX_LIVE_TOKENS))));
		}

		byte[] bytes = new byte[TOKEN_BYTES];
		RANDOM.nextBytes(bytes);
		String result = TOKEN_PREFIX + Base64.getUrlEncoder().withoutPadding().encodeToString(bytes);

		Customer customer = user.getCustomer();
		Module admin = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
		Document tokenDocument = admin.getDocument(customer, AGENT_TOKEN_DOCUMENT_NAME);
		Document userDocument = admin.getDocument(customer, AppConstants.USER_DOCUMENT_NAME);
		PersistentBean token;
		try {
			token = tokenDocument.newInstance(user);
		}
		catch (Exception e) {
			throw new IllegalStateException("Could not make a new agent token", e);
		}
		Binder.set(token, USER_ATTRIBUTE_NAME, persistence.retrieve(userDocument, userId));
		Binder.set(token, NAME_ATTRIBUTE_NAME, name);
		Binder.set(token, DAYS_ATTRIBUTE_NAME, Integer.valueOf(days));
		Binder.set(token, TOKEN_HASH_ATTRIBUTE_NAME, hash(result));
		Binder.set(token, SCOPE_ATTRIBUTE_NAME, scope);
		Binder.set(token, ISSUED_ATTRIBUTE_NAME, now);
		Binder.set(token, EXPIRES_ATTRIBUTE_NAME, new Timestamp(now.getTime() + (days * DAY_MILLIS)));
		ISSUING.set(token);
		try {
			token = persistence.save(tokenDocument, token);
		}
		finally {
			ISSUING.remove();
		}

		SecurityUtil.log("Agent Token Issued",
							"Agent token " + name + " (" + token.getBizId() + ") issued for " + days + " days with scope " + scope,
							user,
							false);
		return new Issued(result, token);
	}

	/**
	 * Revokes every token of a user: when the user is deleted (a token's user is a foreign key), and when the user's
	 * password is changed or reset (a token issued with a stolen password or session must not outlive it).
	 *
	 * <p>Side effects: deletes the user's {@code admin.AgentToken} rows by SQL on the calling thread's persistence, in
	 * the caller's transaction (so neither the token's bizlet nor the audit sees them), and once that transaction has
	 * committed writes an "Agent Token Revoked" security log entry for each, with its name, id and the reason. A rollback
	 * revokes nothing and logs nothing.
	 *
	 * @param userId	The bizId of the user (an {@code admin.User}).
	 * @param reason	Why, for the security log: "its user was deleted", say.
	 * @return	The number of tokens revoked.
	 */
	public static int revokeAll(@Nonnull String userId, @Nonnull String reason) {
		Persistence persistence = CORE.getPersistence();
		String table = tokenTable();
		String userTokens = "select " + Bean.DOCUMENT_ID + ", " + NAME_ATTRIBUTE_NAME + " from " + table +
								WHERE + USER_COLUMN + " = :" + USER_ID;
		List<Object[]> tokens = persistence.newSQL(userTokens).putParameter(USER_ID, userId, false).tupleResults();
		if (tokens.isEmpty()) {
			return 0;
		}
		persistence.newSQL("delete from " + table + WHERE + USER_COLUMN + " = :" + USER_ID)
						.putParameter(USER_ID, userId, false)
						.execute();
		List<String> revoked = new ArrayList<>(tokens.size());
		for (Object[] token : tokens) {
			revoked.add("Agent token " + token[1] + " (" + token[0] + ") revoked: " + reason);
		}
		persistence.addAfterCommit(() -> {
			for (String message : revoked) {
				SecurityUtil.log("Agent Token Revoked", message, false);
			}
		});
		return tokens.size();
	}

	/**
	 * Whether a bean is the token that {@link #issue(User, String, int, String)} is saving on this thread: the only new token the
	 * token's bizlet lets be saved.
	 *
	 * @param bean	The bean being saved.
	 * @return	{@code true} when {@code issue} is saving this very bean.
	 */
	public static boolean isBeingIssued(@Nonnull Bean bean) {
		return ISSUING.get() == bean;
	}

	/**
	 * Finds the stored token for a token, of any customer, by the token's hash, whether or not it has expired.
	 *
	 * <p>Side effects: one SQL query on the calling thread's persistence, which needs no user; none for a token that is
	 * not {@value #TOKEN_PREFIX} and {@value #TOKEN_LENGTH} characters in all, which no stored token can be.
	 *
	 * @param token	The token, as the agent presented it.
	 * @return	The stored token, or {@code null} when the token is malformed or no token has its hash (unknown, or revoked).
	 * @throws IllegalStateException	When the stored token has no expiry, or two stored tokens have the hash.
	 */
	public static @Nullable TokenRow find(@Nonnull String token) {
		if ((token.length() != TOKEN_LENGTH) || (! token.startsWith(TOKEN_PREFIX))) {
			return null;
		}
		String sql = "select t." + Bean.DOCUMENT_ID + ", t." + Bean.CUSTOMER_NAME + ", t." + USER_COLUMN +
						", u." + AppConstants.USER_NAME_ATTRIBUTE_NAME + ", t." + NAME_ATTRIBUTE_NAME + ", t." + SCOPE_ATTRIBUTE_NAME +
						", t." + EXPIRES_ATTRIBUTE_NAME + ", t." + LAST_USED_ATTRIBUTE_NAME +
						" from " + tokenTable() + " t inner join " + table(AppConstants.USER_DOCUMENT_NAME) +
						" u on u." + Bean.DOCUMENT_ID + " = t." + USER_COLUMN +
						" where t." + TOKEN_HASH_ATTRIBUTE_NAME + " = :" + TOKEN_HASH_ATTRIBUTE_NAME;
		List<Object[]> rows = CORE.getPersistence().newSQL(sql)
													.putParameter(TOKEN_HASH_ATTRIBUTE_NAME, hash(token), false)
													.tupleResults();
		if (rows.isEmpty()) {
			return null;
		}
		if (rows.size() > 1) {
			throw new IllegalStateException(rows.size() + " agent tokens have the same hash");
		}
		Object[] row = rows.get(0);
		Timestamp expires = timestamp(row[6]);
		if (expires == null) {
			throw new IllegalStateException("Agent token " + row[0] + " has no expiry");
		}
		return new TokenRow((String) row[0],
								(String) row[1],
								(String) row[2],
								(String) row[3],
								(String) row[4],
								(String) row[5],
								expires,
								timestamp(row[7]));
	}

	/**
	 * Records that a token was used now, unless it was recorded less than 5 minutes ago.
	 *
	 * <p>Writes at most once per token per {@link #TOUCH_INTERVAL_MILLIS} in this process, whatever the number of
	 * concurrent requests: the first thread past the in-process check writes and the others return at once, without a
	 * connection. The token's {@code lastUsed} as {@link #find(String)} read it is checked too.
	 *
	 * <p>Side effects: when it writes, one SQL update of the token's {@code lastUsed} in a transaction of its own, on a
	 * temporary persistence (a second connection), committed (or, when the update fails, rolled back) and closed before
	 * this returns; the calling thread's persistence and its transaction are not touched. Call it after ending the
	 * caller's own transaction, so that a request holds one connection at a time. The row must be committed for the
	 * update to see it; a token revoked meanwhile is left alone.
	 *
	 * @param row	The token, as {@link #find(String)} gave it.
	 * @throws RuntimeException	When the update fails (a lock timeout, say): nothing is written, and the token is not
	 * 							written again in this process for {@link #TOUCH_INTERVAL_MILLIS}. A caller that must not
	 * 							fail for want of a last-used time catches it.
	 */
	public static void touch(@Nonnull TokenRow row) {
		long now = System.currentTimeMillis();
		Timestamp lastUsed = row.lastUsed();
		if ((lastUsed != null) && ((now - lastUsed.getTime()) < TOUCH_INTERVAL_MILLIS)) {
			return;
		}
		if (claimWrite(row.bizId(), now)) {
			write(row, now, (AbstractHibernatePersistence) AbstractPersistence.newInstance());
		}
	}

	/**
	 * Claims the write of a token's last use for this thread, unless the token was written in the last
	 * {@link #TOUCH_INTERVAL_MILLIS}; first evicts every token written before that.
	 *
	 * @param bizId	The token's id.
	 * @param now	The time of the use, in millis.
	 * @return	{@code true} when this thread is to write.
	 */
	private static boolean claimWrite(@Nonnull String bizId, long now) {
		LAST_WRITES.values().removeIf(written -> (now - written.longValue()) >= TOUCH_INTERVAL_MILLIS);
		AtomicBoolean claimed = new AtomicBoolean();
		LAST_WRITES.compute(bizId, (id, written) -> {
			if ((written != null) && ((now - written.longValue()) < TOUCH_INTERVAL_MILLIS)) {
				return written;
			}
			claimed.set(true);
			return Long.valueOf(now);
		});
		return claimed.get();
	}

	/**
	 * Writes a token's last use on a temporary persistence, in a transaction of its own that always ends: committed, or
	 * rolled back when the update failed ({@code commit} ends a rollback-only transaction, where {@code rollback} would
	 * leave it, and its connection, open); then closes the persistence.
	 *
	 * @param row	The token.
	 * @param now	The time of the use, in millis.
	 * @param p	A new persistence, not the thread's.
	 */
	private static void write(@Nonnull TokenRow row, long now, @Nonnull AbstractHibernatePersistence p) {
		SuperUser toucher = new SuperUser();
		toucher.setCustomerName(row.customerName());
		toucher.setName(TOUCH_USER_NAME);
		toucher.setId(TOUCH_USER_NAME);
		try {
			p.setUser(toucher);
			p.begin();
			p.newSQL("update " + tokenTable() + " set " + LAST_USED_ATTRIBUTE_NAME + " = :" + NOW +
						WHERE + Bean.DOCUMENT_ID + " = :" + Bean.DOCUMENT_ID)
				.putParameter(NOW, new Timestamp(now))
				.putParameter(Bean.DOCUMENT_ID, row.bizId(), false)
				.execute();
		}
		finally {
			try {
				p.commit(false);
			}
			finally {
				p.close();
			}
		}
	}

	/**
	 * Returns the table of agent tokens.
	 *
	 * @return	The table, as {@link #table(String)} gives it.
	 */
	private static @Nonnull String tokenTable() {
		return table(AGENT_TOKEN_DOCUMENT_NAME);
	}

	/**
	 * Returns the table of an admin document as its metadata names it (with its schema or catalog, if any). The vanilla
	 * document's, as one table holds every customer's rows and a token is found whatever its customer.
	 *
	 * @param documentName	The admin document.
	 * @return	The table.
	 * @throws IllegalStateException	When the document is not persistent.
	 */
	private static @Nonnull String table(@Nonnull String documentName) {
		Module admin = ProvidedRepositoryFactory.getNullSafe().getModule(null, AppConstants.ADMIN_MODULE_NAME);
		if (admin == null) {
			throw new IllegalStateException("There is no admin module");
		}
		Persistent persistent = admin.getDocument(null, documentName).getPersistent();
		String result = (persistent == null) ? null : persistent.getPersistentIdentifier();
		if (result == null) {
			throw new IllegalStateException("admin." + documentName + " is not persistent");
		}
		return result;
	}

	/**
	 * Returns the SHA-256 hash of a token, as stored in the token's {@code tokenHash}.
	 *
	 * @param token	The token.
	 * @return	64 lower case hexadecimal characters.
	 */
	public static @Nonnull String hash(@Nonnull String token) {
		try {
			MessageDigest digest = MessageDigest.getInstance("SHA-256");
			return HexFormat.of().formatHex(digest.digest(token.getBytes(StandardCharsets.UTF_8)));
		}
		catch (NoSuchAlgorithmException e) {
			throw new IllegalStateException("SHA-256 is not available", e);
		}
	}

	/**
	 * Returns a time an SQL query gave as a Skyve timestamp.
	 *
	 * @param value	A date (as JDBC drivers give a timestamp column), a local date time, or {@code null}.
	 * @return	The timestamp, or {@code null}.
	 * @throws IllegalStateException	When the value is of another type.
	 */
	static @Nullable Timestamp timestamp(@Nullable Object value) {
		if (value == null) {
			return null;
		}
		if (value instanceof java.util.Date date) {
			return new Timestamp(date);
		}
		if (value instanceof LocalDateTime local) {
			return new Timestamp(java.sql.Timestamp.valueOf(local));
		}
		throw new IllegalStateException("A timestamp column gave a " + value.getClass().getName());
	}
}
