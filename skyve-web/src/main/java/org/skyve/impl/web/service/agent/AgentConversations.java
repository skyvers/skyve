package org.skyve.impl.web.service.agent;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Base64;
import java.util.Collection;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import org.ehcache.Cache;
import org.hibernate.internal.util.SerializationHelper;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.impl.util.UtilImpl;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The agents' open conversations: kept, serialised, in the agent conversation cache
 * ({@link UtilImpl#AGENT_CONVERSATION_CACHE}), never in the browser's conversations cache or an HTTP session; each
 * owned by the principal key that opened it; at most {@value #MAX_PER_PRINCIPAL} for a principal key, the oldest
 * forgotten when another opens; and worked on by one request at a time.
 *
 * <p>The index of each principal key's conversations and the set of busy conversations are in this node's memory
 * (in a cluster, {@code /mcp} needs affinity by its {@code Authorization} header), and a restart forgets them. The
 * cache Skyve configures does not outlive a restart, so its conversations go with it. Were the cache made to persist
 * across restarts, a conversation would stay usable by its web id, since {@link #get} does not read the index, and
 * {@link #put} would index it again; only the cap would miss the conversations not yet used since the restart. An index
 * entry whose conversation has expired from the cache stays until it is forgotten, so a principal key holds at most
 * {@value #MAX_PER_PRINCIPAL} entries either way.
 *
 * <p>Threading: thread-safe. The index is changed under {@link #INDEX}'s lock; the busy set is a concurrent set;
 * Ehcache's operations are thread-safe.
 */
final class AgentConversations {
	/** The most conversations a principal key keeps open; opening another forgets the oldest. */
	static final int MAX_PER_PRINCIPAL = 20;
	/** The length of a conversation's key, a UUID, which starts its web id. */
	static final int KEY_LENGTH = 36;

	/** The keys of each principal key's open conversations, oldest first; guarded by itself, as are its sets. */
	private static final Map<String, Set<String>> INDEX = new HashMap<>();
	/** The keys of the conversations a request is working on, in this node. */
	private static final Set<String> BUSY = ConcurrentHashMap.newKeySet();

	/**
	 * Prevents instances: the store is static.
	 */
	private AgentConversations() {
	}

	/**
	 * Returns the key of the conversation a web id names.
	 *
	 * @param webId the conversation's web id, its key then its current bean's bizId; never {@code null}
	 * @return the key; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#CONVERSATION_ENDED} if the web id cannot name a conversation's bean
	 */
	static @Nonnull String key(@Nonnull String webId) {
		if (webId.length() <= KEY_LENGTH) {
			throw ended();
		}
		return webId.substring(0, KEY_LENGTH);
	}

	/**
	 * Holds a conversation for a request, so that no other request works on it until it is released.
	 *
	 * @param key the conversation's key; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BUSY} if another request holds it
	 */
	static void lock(@Nonnull String key) {
		if (! BUSY.add(key)) {
			throw new AgentRefusal(AgentRefusal.BUSY, "Another request is working on this conversation");
		}
	}

	/**
	 * Releases a conversation a request held.
	 *
	 * @param key the conversation's key; never {@code null}
	 */
	static void unlock(@Nonnull String key) {
		BUSY.remove(key);
	}

	/**
	 * Resumes a conversation of a principal key, as {@code StateUtil.getCachedConversation} resumes a browser's, from
	 * the agent conversation cache and with no session check: its web context with its current bean set from the web
	 * id's bizId. Its persistence is not yet the thread's or begun.
	 *
	 * @param principalKey the requesting principal's key; never {@code null}
	 * @param webId the conversation's web id; never {@code null}
	 * @return the conversation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#CONVERSATION_ENDED}, with the same message, if the web id names no
	 * 			conversation in the cache, one another principal key opened, or no bean of it
	 */
	static @Nonnull AgentWebContext get(@Nonnull String principalKey, @Nonnull String webId) {
		String key = key(webId);
		byte[] value = cache().get(key);
		if (value == null) {
			throw ended();
		}
		AgentWebContext result = (AgentWebContext) SerializationHelper.deserialize(value);
		// another principal's conversation answers as an unknown one, so that its key is not confirmed
		if (! principalKey.equals(result.getPrincipalKey())) {
			throw ended();
		}
		result.setKey(key);
		Bean bean = result.getBean(webId.substring(KEY_LENGTH));
		if (bean == null) {
			throw ended();
		}
		result.setCurrentBean(bean);
		return result;
	}

	/**
	 * Keeps a conversation, as {@code StateUtil.commitAndCacheConversation} keeps a browser's: commits its transaction
	 * without closing its persistence, and puts it, serialised, in the agent conversation cache. A conversation its
	 * principal key has not kept before is added to the key's conversations, and when that makes more than
	 * {@value #MAX_PER_PRINCIPAL}, the oldest are forgotten and removed from the cache.
	 *
	 * @param conversation the conversation; never {@code null}
	 */
	static void put(@Nonnull AgentWebContext conversation) {
		Objects.requireNonNull(conversation.getConversation(), "The conversation's persistence").commit(false);
		String key = conversation.getKey();
		Cache<String, byte[]> cache = cache();
		cache.put(key, SerializationHelper.serialize(conversation));
		String principalKey = conversation.getPrincipalKey();
		synchronized (INDEX) {
			Set<String> keys = INDEX.computeIfAbsent(principalKey, k -> new LinkedHashSet<>());
			keys.add(key);
			Iterator<String> oldest = keys.iterator();
			while (keys.size() > MAX_PER_PRINCIPAL) {
				cache.remove(oldest.next());
				oldest.remove();
			}
		}
	}

	/**
	 * Returns how many conversations a principal key keeps open in this node.
	 *
	 * @param principalKey the principal's key; never {@code null}
	 * @return the count, at most {@value #MAX_PER_PRINCIPAL}
	 */
	static int count(@Nonnull String principalKey) {
		synchronized (INDEX) {
			Set<String> keys = INDEX.get(principalKey);
			return (keys == null) ? 0 : keys.size();
		}
	}

	/**
	 * Indicates whether a principal key still keeps a conversation: in its conversations and in the agent conversation
	 * cache, so neither ended, forgotten as the oldest, nor expired.
	 *
	 * @param principalKey the principal's key; never {@code null}
	 * @param key the conversation's key; never {@code null}
	 * @return {@code true} if it does
	 */
	static boolean exists(@Nonnull String principalKey, @Nonnull String key) {
		synchronized (INDEX) {
			Set<String> keys = INDEX.get(principalKey);
			if ((keys == null) || (! keys.contains(key))) {
				return false;
			}
		}
		return cache().containsKey(key);
	}

	/**
	 * Returns a digest of conversations as they are kept: SHA-256, Base64, of each one's key and serialised state, in
	 * order, so that any change kept to one of them (a value, a zoom, its record's optimistic lock) changes it.
	 *
	 * @param principalKey the principal's key; never {@code null}
	 * @param keys the conversations' keys, in order; never {@code null}
	 * @return the digest, or {@code null} if one of them is no longer kept ({@link #exists})
	 */
	static @Nullable String digest(@Nonnull String principalKey, @Nonnull Collection<String> keys) {
		MessageDigest digest;
		try {
			digest = MessageDigest.getInstance("SHA-256");
		}
		catch (NoSuchAlgorithmException e) {
			// every Java platform has SHA-256
			throw new IllegalStateException(e);
		}
		Cache<String, byte[]> cache = cache();
		for (String key : keys) {
			byte[] value = exists(principalKey, key) ? cache.get(key) : null;
			if (value == null) {
				return null;
			}
			digest.update(key.getBytes(StandardCharsets.UTF_8));
			digest.update(value);
		}
		return Base64.getEncoder().encodeToString(digest.digest());
	}

	/**
	 * Ends a conversation: removes it from the agent conversation cache and from its principal key's conversations.
	 *
	 * @param principalKey the key of the principal that opened it; never {@code null}
	 * @param key the conversation's key; never {@code null}
	 */
	static void remove(@Nonnull String principalKey, @Nonnull String key) {
		cache().remove(key);
		synchronized (INDEX) {
			Set<String> keys = INDEX.get(principalKey);
			if ((keys != null) && keys.remove(key) && keys.isEmpty()) {
				INDEX.remove(principalKey);
			}
		}
	}

	/**
	 * Returns the agent conversation cache.
	 *
	 * @return the cache; never {@code null}
	 * @throws NullPointerException if the agent conversation cache is not configured, which start-up requires
	 */
	private static @Nonnull Cache<String, byte[]> cache() {
		String name = Objects.requireNonNull(UtilImpl.AGENT_CONVERSATION_CACHE, "The agent conversation cache's configuration").getName();
		return EXT.getCaching().getEHCache(name, String.class, byte[].class);
	}

	/**
	 * Builds the refusal of a conversation that has ended, is unknown, or is not the principal's, which every ended
	 * conversation answers alike.
	 *
	 * @return the refusal; never {@code null}
	 */
	static @Nonnull AgentRefusal ended() {
		return new AgentRefusal(AgentRefusal.CONVERSATION_ENDED, "The conversation has ended: open the record again");
	}
}
