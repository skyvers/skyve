package org.skyve.cache;

import jakarta.annotation.Nonnull;

/**
 * Configures the cache of the conversations agents drive through the agent service ({@code agentConversations}),
 * kept apart from the browser's {@link ConversationCacheConfig conversations} cache.
 *
 * <p>Entries are serialised conversations keyed by conversation identifier, and expire using time-to-idle semantics.
 * The {@code state.agentConversations} section of the application's JSON configuration sizes it.
 */
public class AgentConversationCacheConfig extends EHCacheConfig<String, byte[]> {
	/** The cache's name. */
	private static final String AGENT_CONVERSATIONS_CACHE_NAME = "agentConversations";

	/**
	 * Creates a heap-only agent conversation cache configuration.
	 *
	 * @param heapSizeEntries maximum heap entry count
	 * @param expiryInMinutes time-to-idle duration in minutes
	 */
	public AgentConversationCacheConfig(long heapSizeEntries, long expiryInMinutes) {
		super(AGENT_CONVERSATIONS_CACHE_NAME, heapSizeEntries, CacheExpiryPolicy.timeToIdle, expiryInMinutes, String.class, byte[].class);
	}

	/**
	 * Creates a heap-plus-disk agent conversation cache configuration.
	 *
	 * @param heapSizeEntries maximum heap entry count
	 * @param diskSizeInMB disk tier size in megabytes
	 * @param expiryInMinutes time-to-idle duration in minutes
	 */
	public AgentConversationCacheConfig(long heapSizeEntries,
											long diskSizeInMB,
											long expiryInMinutes) {
		super(AGENT_CONVERSATIONS_CACHE_NAME, heapSizeEntries, CacheExpiryPolicy.timeToIdle, expiryInMinutes, String.class, byte[].class, diskSizeInMB);
	}

	/**
	 * Creates a heap/off-heap/disk agent conversation cache configuration.
	 *
	 * @param heapSizeEntries maximum heap entry count
	 * @param offHeapSizeInMB off-heap tier size in megabytes
	 * @param diskSizeInMB disk tier size in megabytes
	 * @param expiryInMinutes time-to-idle duration in minutes
	 */
	public AgentConversationCacheConfig(long heapSizeEntries,
											long offHeapSizeInMB,
											long diskSizeInMB,
											long expiryInMinutes) {
		super(AGENT_CONVERSATIONS_CACHE_NAME, heapSizeEntries, offHeapSizeInMB, CacheExpiryPolicy.timeToIdle, expiryInMinutes, String.class, byte[].class, diskSizeInMB);
	}

	/**
	 * Returns a diagnostic representation of this configuration.
	 *
	 * @return config details in JSON-like form
	 */
	@Override
	public @Nonnull String toString() {
		StringBuilder sb = new StringBuilder(128);
		sb.append("{heapSizeEntries:").append(getHeapSizeEntries());
		sb.append(",offHeapSizeInMB:").append(getOffHeapSizeInMB());
		sb.append(",diskSizeInMB:").append(getDiskSizeInMB());
		sb.append(",expiryInMinutes:").append(getExpiryInMinutes()).append('}');
		return sb.toString();
	}
}
