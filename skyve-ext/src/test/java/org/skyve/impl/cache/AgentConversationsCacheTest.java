package org.skyve.impl.cache;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.file.Path;

import org.ehcache.Cache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.quartz.JobExecutionException;
import org.skyve.cache.AgentConversationCacheConfig;
import org.skyve.cache.ConversationCacheConfig;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.job.EvictStateJob;
import org.skyve.impl.util.UtilImpl;

/**
 * Tests the agents' conversations cache: {@link DefaultCaching#startup()} creates it, apart from the browser's
 * conversations cache, only when it is configured; and the eviction of expired state
 * ({@link StateUtil#evictExpiredAgentConversations()}, run by {@link EvictStateJob} after the browser's) walks it,
 * keeping the entries that have not expired, and fails loudly when it is not configured.
 */
// Global configuration snapshots must remain per-test-instance.
@SuppressWarnings({"static-method", "java:S1170"})
class AgentConversationsCacheTest {
	/** The agent cache's name. */
	private static final String AGENT_CONVERSATIONS = "agentConversations";

	@TempDir
	private Path cacheDirectory;

	private final boolean originalForceNonPersistentCaching = UtilImpl.FORCE_NON_PERSISTENT_CACHING;
	private final String originalCacheDirectory = UtilImpl.CACHE_DIRECTORY;
	private final ConversationCacheConfig originalConversationCache = UtilImpl.CONVERSATION_CACHE;
	private final AgentConversationCacheConfig originalAgentConversationCache = UtilImpl.AGENT_CONVERSATION_CACHE;

	@BeforeEach
	void configure() {
		DefaultCaching.get().shutdown();
		UtilImpl.FORCE_NON_PERSISTENT_CACHING = true;
		UtilImpl.CACHE_DIRECTORY = cacheDirectory.toString() + '/';
		UtilImpl.CONVERSATION_CACHE = new ConversationCacheConfig(10L, 60L);
		UtilImpl.AGENT_CONVERSATION_CACHE = new AgentConversationCacheConfig(10L, 30L);
	}

	@AfterEach
	void restore() {
		DefaultCaching.get().shutdown();
		UtilImpl.FORCE_NON_PERSISTENT_CACHING = originalForceNonPersistentCaching;
		UtilImpl.CACHE_DIRECTORY = originalCacheDirectory;
		UtilImpl.CONVERSATION_CACHE = originalConversationCache;
		UtilImpl.AGENT_CONVERSATION_CACHE = originalAgentConversationCache;
	}

	@Test
	void startupCreatesTheAgentCacheApartFromTheBrowsersConversations() {
		DefaultCaching caching = DefaultCaching.get();
		caching.startup();
		Cache<String, byte[]> agents = caching.getEHCache(AGENT_CONVERSATIONS, String.class, byte[].class);
		Cache<String, byte[]> browsers = caching.getEHCache(UtilImpl.CONVERSATION_CACHE.getName(), String.class, byte[].class);

		agents.put("agent-conversation", new byte[] {1, 2, 3});

		assertAll(() -> assertArrayEquals(new byte[] {1, 2, 3}, agents.get("agent-conversation")),
					() -> assertNull(browsers.get("agent-conversation"), "the agent's conversation is in the browser's cache"),
					() -> assertTrue(caching.isEHCache(AGENT_CONVERSATIONS)));
	}

	@Test
	void startupCreatesNoAgentCacheWhenItIsNotConfigured() {
		UtilImpl.AGENT_CONVERSATION_CACHE = null;
		DefaultCaching caching = DefaultCaching.get();
		caching.startup();

		assertAll(() -> assertFalse(caching.isEHCache(AGENT_CONVERSATIONS)),
					() -> assertThrows(DomainException.class, () -> caching.getEHCache(AGENT_CONVERSATIONS, String.class, byte[].class)));
	}

	@Test
	void theEvictionJobWalksBothCachesAndKeepsWhatHasNotExpired() throws Exception {
		DefaultCaching caching = DefaultCaching.get();
		caching.startup();
		Cache<String, byte[]> agents = caching.getEHCache(AGENT_CONVERSATIONS, String.class, byte[].class);
		Cache<String, byte[]> browsers = caching.getEHCache(UtilImpl.CONVERSATION_CACHE.getName(), String.class, byte[].class);
		agents.put("agent-conversation", new byte[] {1});
		browsers.put("browser-conversation", new byte[] {2});

		StateUtil.evictExpiredAgentConversations();
		new EvictStateJob().execute(null);

		assertAll(() -> assertArrayEquals(new byte[] {1}, agents.get("agent-conversation")),
					() -> assertArrayEquals(new byte[] {2}, browsers.get("browser-conversation")));
	}

	@Test
	void evictingWithoutAnAgentCacheFailsLoudly() {
		UtilImpl.AGENT_CONVERSATION_CACHE = null;
		DefaultCaching.get().startup();

		IllegalStateException direct = assertThrows(IllegalStateException.class, StateUtil::evictExpiredAgentConversations);
		EvictStateJob job = new EvictStateJob();
		JobExecutionException fromJob = assertThrows(JobExecutionException.class, () -> job.execute(null));

		assertAll(() -> assertEquals("The agent conversations cache (state.agentConversations) is not configured", direct.getMessage()),
					() -> assertTrue(fromJob.getCause() instanceof IllegalStateException, String.valueOf(fromJob.getCause())));
	}
}
