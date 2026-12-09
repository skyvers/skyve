package org.skyve.impl.job;

import org.quartz.Job;
import org.quartz.JobExecutionContext;
import org.quartz.JobExecutionException;
import org.skyve.impl.cache.StateUtil;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nullable;

/**
 * This job evicts expired conversations from the browser's and the agents' conversations caches.
 * 
 * @author sandsm01
 */
public class EvictStateJob implements Job {

    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(EvictStateJob.class);

	/**
	 * Evicts the expired entries of the browser's conversations cache, then of the agents'.
	 *
	 * @param context	The job's context, not used.
	 * @throws JobExecutionException	When either eviction fails (a cache not configured, say).
	 */
	@Override
	public void execute(@Nullable JobExecutionContext context)
	throws JobExecutionException {
		try {
			LOGGER.info("Evict expired conversations");
			StateUtil.evictExpiredConversations();
			StateUtil.evictExpiredAgentConversations();
			LOGGER.info("Successfully evicted expired conversations");
		}
		catch (Exception e) {
			throw new JobExecutionException("Error encountered whilst evicting expired web state", e);
		}
	}
}