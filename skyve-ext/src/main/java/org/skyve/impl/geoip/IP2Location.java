package org.skyve.impl.geoip;

import java.io.IOException;

import org.skyve.impl.util.UtilImpl;
import org.skyve.util.IPGeolocation;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import com.ip2location.IPResult;

import jakarta.annotation.Nonnull;

/**
 * Resolves the country of an IP address from a local IP2Location BIN database,
 * either LITE (for example DB1) or a commercial database, with no outbound network call.
 *
 * <p>The BIN file path is read from {@code api.geoIPDatabasePath} in the JSON configuration.
 * The database is opened lazily on the first lookup, memory mapped, which the
 * IP2Location Java library documents as safe for multi-threaded use.
 *
 * <p>Only the country code is populated, which is all {@link IPGeolocation#isBlocked()} needs.
 *
 * <p>The IP2Location Java library is an optional dependency of {@code skyve-ext}.
 * Applications that use this offline service must add {@code com.ip2location:ip2location-java}
 * to their own {@code pom.xml}:
 * <pre>{@code
 * <dependency>
 *     <groupId>com.ip2location</groupId>
 *     <artifactId>ip2location-java</artifactId>
 *     <version>8.13.0</version>
 * </dependency>
 * }</pre>
 * The online {@link IP2LocationIo} service does not need this dependency.
 */
public class IP2Location extends AbstractCachingGeoIPService {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(IP2Location.class);

	private final com.ip2location.IP2Location locator = new com.ip2location.IP2Location();
	private volatile boolean opened = false;

	/**
	 * Looks up the country for the given IP address in the local BIN file.
	 *
	 * @param ipAddress the IPv4 or IPv6 address to resolve
	 * @return the geolocation with the country code, or {@link IPGeolocation#EMPTY} when no
	 *         database path is configured, the database cannot be read, or no country is found
	 */
	@Override
	protected @Nonnull IPGeolocation doGeolocation(@Nonnull String ipAddress) {
		IPGeolocation result = IPGeolocation.EMPTY;
		
		String path = UtilImpl.processStringValue(UtilImpl.GEO_IP_DATABASE_PATH);
		if (path == null) {
			LOGGER.error("No IP2Location BIN database path configured in api.geoIPDatabasePath");
			return result;
		}
		
		try {
			ensureOpen(path);
			IPResult record = query(ipAddress);
			if ("OK".equals(record.getStatus())) {
				String countryCode = UtilImpl.processStringValue(record.getCountryShort());
				if ((countryCode != null) && (! "-".equals(countryCode))) {
					result = new IPGeolocation(null, null, countryCode, null);
				}
			}
			else {
				LOGGER.debug("IP2Location lookup for IP {} returned status {}", ipAddress, record.getStatus());
			}
		}
		catch (Exception e) {
			LOGGER.error("Error looking up data: IP {}", ipAddress, e);
		}
		
		return result;
	}

	private synchronized void ensureOpen(@Nonnull String path) throws IOException {
		if (! opened) {
			open(path);
			opened = true;
		}
	}

	/**
	 * Opens the BIN database at the given path, memory mapped.
	 *
	 * <p>Exposed as a test seam so tests can avoid a real BIN file.
	 *
	 * @param path the path to the IP2Location BIN database file
	 * @throws IOException if the database cannot be opened
	 */
	protected void open(@Nonnull String path) throws IOException {
		locator.Open(path, true);
	}

	/**
	 * Queries the opened BIN database for the given IP address.
	 *
	 * <p>Exposed as a test seam so tests can stub database results deterministically.
	 *
	 * @param ipAddress the IPv4 or IPv6 address to resolve
	 * @return the IP2Location result record
	 * @throws IOException if the database cannot be read
	 */
	protected @Nonnull IPResult query(@Nonnull String ipAddress) throws IOException {
		return locator.IPQuery(ipAddress);
	}
}
