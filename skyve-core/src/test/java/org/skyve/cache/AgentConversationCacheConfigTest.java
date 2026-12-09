package org.skyve.cache;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

/**
 * Tests the agent conversation cache's configuration: its name, key and value types, time-to-idle expiry, and the
 * tiers each constructor sets.
 */
@SuppressWarnings("static-method")
class AgentConversationCacheConfigTest {
	/** The heap-only constructor names the cache agentConversations, of serialised conversations by key, idle expiry. */
	@Test
	void heapOnlyIsANamedTimeToIdleCacheOfBytesByKey() {
		AgentConversationCacheConfig config = new AgentConversationCacheConfig(1000L, 30L);
		assertAll(() -> assertEquals("agentConversations", config.getName()),
					() -> assertEquals(String.class, config.getKeyClass()),
					() -> assertEquals(byte[].class, config.getValueClass()),
					() -> assertEquals(CacheExpiryPolicy.timeToIdle, config.getExpiryPolicy()),
					() -> assertEquals(1000L, config.getHeapSizeEntries()),
					() -> assertEquals(0L, config.getOffHeapSizeInMB()),
					() -> assertEquals(0L, config.getDiskSizeInMB()),
					() -> assertEquals(30L, config.getExpiryInMinutes()));
	}

	/** The three-argument constructor adds a disk tier. */
	@Test
	void withDiskSetsTheDiskTier() {
		AgentConversationCacheConfig config = new AgentConversationCacheConfig(1000L, 256L, 30L);
		assertAll(() -> assertEquals("agentConversations", config.getName()),
					() -> assertEquals(0L, config.getOffHeapSizeInMB()),
					() -> assertEquals(256L, config.getDiskSizeInMB()),
					() -> assertEquals(30L, config.getExpiryInMinutes()));
	}

	/** The four-argument constructor sets heap, off-heap and disk tiers. */
	@Test
	void withOffHeapSetsEveryTier() {
		AgentConversationCacheConfig config = new AgentConversationCacheConfig(1000L, 64L, 256L, 30L);
		assertAll(() -> assertEquals("agentConversations", config.getName()),
					() -> assertEquals(CacheExpiryPolicy.timeToIdle, config.getExpiryPolicy()),
					() -> assertEquals(64L, config.getOffHeapSizeInMB()),
					() -> assertEquals(256L, config.getDiskSizeInMB()),
					() -> assertEquals(30L, config.getExpiryInMinutes()));
	}

	/** The diagnostic text lists each tier and the expiry. */
	@Test
	void toStringListsTheTiersAndExpiry() {
		assertEquals("{heapSizeEntries:1000,offHeapSizeInMB:0,diskSizeInMB:0,expiryInMinutes:30}",
						new AgentConversationCacheConfig(1000L, 0L, 0L, 30L).toString());
	}
}
