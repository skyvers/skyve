package org.skyve.impl.agent;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.security.SecureRandom;
import java.time.LocalDateTime;
import java.util.Base64;
import java.util.HexFormat;
import java.util.List;

import org.skyve.CORE;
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
 * Issues, finds and touches the bearer tokens that users issue for agents ({@code admin.AgentToken}, table
 * {@code ADM_AgentToken}).
 *
 * <p>A token is {@code skyve_} followed by 43 base64url characters (32 bytes from {@link SecureRandom}), 49 characters
 * in all; the prefix lets secret scanners find a leaked one. Only its SHA-256 hash, in lower case hexadecimal, is
 * stored: the token has that much randomness, so it needs no slow hash. The token itself is returned once, by
 * {@link #issue(User, String, int)}, and never stored or logged.
 *
 * <p>Threading: every method works on the calling thread's persistence (or, for {@link #touch(TokenRow)}, a temporary
 * one) and keeps no state, so they may be called from any thread that has one.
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

	/** The least time between two writes of a token's last use, in milliseconds (5 minutes). */
	static final long TOUCH_INTERVAL_MILLIS = 5L * 60L * 1000L;

	private static final long DAY_MILLIS = 24L * 60L * 60L * 1000L;
	private static final int TOKEN_BYTES = 32;
	private static final SecureRandom RANDOM = new SecureRandom();

	private static final String USER_ATTRIBUTE_NAME = "user";
	private static final String NAME_ATTRIBUTE_NAME = "name";
	private static final String DAYS_ATTRIBUTE_NAME = "days";
	private static final String TOKEN_HASH_ATTRIBUTE_NAME = "tokenHash";
	private static final String ISSUED_ATTRIBUTE_NAME = "issued";
	private static final String EXPIRES_ATTRIBUTE_NAME = "expires";

	private static final String TOKEN_HASH = "tokenHash";
	private static final String USER_ID = "userId";
	private static final String NOW = "now";
	private static final String BIZ_ID = "bizId";
	/** The name and id of the super user that records a token's last use. */
	private static final String TOUCH_USER_NAME = "agentTokens";

	private static final String COUNT_LIVE_SQL = "select count(*) from ADM_AgentToken where user_id = :" + USER_ID +
													" and expires > :" + NOW;
	private static final String FIND_SQL = "select t.bizId, t.bizCustomer, u.userName, t.name, t.scope, t.expires, t.lastUsed " +
											"from ADM_AgentToken t inner join ADM_SecurityUser u on u.bizId = t.user_id " +
											"where t.tokenHash = :" + TOKEN_HASH;
	private static final String TOUCH_SQL = "update ADM_AgentToken set lastUsed = :" + NOW + " where bizId = :" + BIZ_ID;

	/**
	 * A stored token, as {@link #find(String)} reads it, for the code that authenticates a request.
	 *
	 * @param bizId	The token's id: an agent's stable key, and (its first 8 characters) how the audit names the token.
	 * @param customerName	The customer of the token's user.
	 * @param userName	The user name of the token's user (not prefixed by the customer).
	 * @param name	What the user called the agent.
	 * @param scope	The code of the token's scope ({@code read} in phase 1a).
	 * @param expires	When the token stops working; the caller refuses the token from then on.
	 * @param lastUsed	When the token was last used, or {@code null} if it never was.
	 */
	public record TokenRow(@Nonnull String bizId,
							@Nonnull String customerName,
							@Nonnull String userName,
							@Nonnull String name,
							@Nonnull String scope,
							@Nonnull Timestamp expires,
							@Nullable Timestamp lastUsed) {
		// nothing more
	}

	/**
	 * Prevents instantiation.
	 */
	private AgentTokens() {
		// static only
	}

	/**
	 * Issues a token for an agent to act for a user, saves its row, and returns the token, which is not kept anywhere.
	 *
	 * <p>Refused, with nothing saved, unless the user may use agents ({@link User#canUseAgents()}), is not the
	 * customer's public user, and holds fewer than {@value #MAX_LIVE_TOKENS} tokens that have not expired, and
	 * {@code days} is from 1 to {@value #MAX_DAYS}.
	 *
	 * <p>Side effects: saves an {@code admin.AgentToken} (audited, so its insert is in the audit, without the hash) on the
	 * calling thread's persistence, which commits it with the caller's transaction; writes an "Agent Token Issued" security
	 * log entry with the token's name and id, never the token.
	 *
	 * @param user	The user the agent will act for, who is issuing the token; normally the thread's persistence user.
	 * @param name	What the user calls the agent.
	 * @param days	The token's lifetime in days, from 1 to {@value #MAX_DAYS}.
	 * @return	The token: {@code skyve_} and 43 base64url characters. Show it once; it cannot be had again.
	 * @throws ValidationException	When the user may not use agents or is the customer's public user, {@code days} is out
	 * 								of range, the user already holds {@value #MAX_LIVE_TOKENS} live tokens, or the row does
	 * 								not validate (no name, say).
	 */
	public static @Nonnull String issue(@Nonnull User user, @Nonnull String name, int days) {
		if (! user.canUseAgents()) {
			throw new ValidationException(new Message("admin.agentToken.actions.issue.notAllowed"));
		}
		if (ProvidedRepositoryFactory.isPublicUser(user, ProvidedRepositoryFactory.getNullSafe())) {
			throw new ValidationException(new Message("admin.agentToken.actions.issue.publicUser"));
		}
		if ((days < 1) || (days > MAX_DAYS)) {
			throw new ValidationException(new Message(DAYS_ATTRIBUTE_NAME, "admin.agentToken.days.validationMessage"));
		}

		Persistence persistence = CORE.getPersistence();
		String userId = user.getId();
		Timestamp now = new Timestamp();
		Number live = persistence.newSQL(COUNT_LIVE_SQL)
									.putParameter(USER_ID, userId, false)
									.putParameter(NOW, now)
									.scalarResult(Number.class);
		if ((live != null) && (live.intValue() >= MAX_LIVE_TOKENS)) {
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
		Binder.set(token, ISSUED_ATTRIBUTE_NAME, now);
		Binder.set(token, EXPIRES_ATTRIBUTE_NAME, new Timestamp(now.getTime() + (days * DAY_MILLIS)));
		token = persistence.save(tokenDocument, token);

		SecurityUtil.log("Agent Token Issued",
							"Agent token " + name + " (" + token.getBizId() + ") issued for " + days + " days",
							user,
							false);
		return result;
	}

	/**
	 * Finds the stored token for a token, of any customer, by the token's hash, whether or not it has expired.
	 *
	 * <p>Side effects: one SQL query on the calling thread's persistence, which needs no user.
	 *
	 * @param token	The token, as the agent presented it.
	 * @return	The stored token, or {@code null} when no token has that hash (unknown, or revoked).
	 */
	public static @Nullable TokenRow find(@Nonnull String token) {
		List<Object[]> rows = CORE.getPersistence().newSQL(FIND_SQL)
													.putParameter(TOKEN_HASH, hash(token), false)
													.tupleResults();
		if (rows.isEmpty()) {
			return null;
		}
		Object[] row = rows.get(0);
		Timestamp expires = timestamp(row[5]);
		if (expires == null) {
			throw new IllegalStateException("Agent token " + row[0] + " has no expiry");
		}
		return new TokenRow((String) row[0],
								(String) row[1],
								(String) row[2],
								(String) row[3],
								(String) row[4],
								expires,
								timestamp(row[6]));
	}

	/**
	 * Records that a token was used now, unless it was recorded less than 5 minutes ago.
	 *
	 * <p>Side effects: when it writes, one SQL update of the token's {@code lastUsed} in a transaction of its own, on a
	 * temporary persistence, committed before this returns; so it stands whatever happens to the caller's transaction
	 * (a read request is rolled back). The row must be committed for the update to see it; a token revoked meanwhile is
	 * left alone.
	 *
	 * @param row	The token, as {@link #find(String)} gave it.
	 */
	public static void touch(@Nonnull TokenRow row) {
		long now = System.currentTimeMillis();
		Timestamp lastUsed = row.lastUsed();
		if ((lastUsed != null) && ((now - lastUsed.getTime()) < TOUCH_INTERVAL_MILLIS)) {
			return;
		}

		SuperUser toucher = new SuperUser();
		toucher.setCustomerName(row.customerName());
		toucher.setName(TOUCH_USER_NAME);
		toucher.setId(TOUCH_USER_NAME);
		AbstractHibernatePersistence p = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
		try {
			p.setUser(toucher);
			p.begin();
			p.newSQL(TOUCH_SQL).putParameter(NOW, new Timestamp(now)).putParameter(BIZ_ID, row.bizId(), false).execute();
			p.commit(false);
		}
		catch (RuntimeException e) {
			p.rollback();
			throw e;
		}
		finally {
			p.close();
		}
	}

	/**
	 * Returns the SHA-256 hash of a token, as stored in {@code ADM_AgentToken.tokenHash}.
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
