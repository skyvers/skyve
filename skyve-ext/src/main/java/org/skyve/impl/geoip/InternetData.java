package org.skyve.impl.geoip;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.util.Map;

import org.locationtech.jts.geom.Coordinate;
import org.locationtech.jts.geom.GeometryFactory;
import org.locationtech.jts.geom.Point;
import org.skyve.impl.util.UtilImpl;
import org.skyve.util.IPGeolocation;
import org.skyve.util.JSON;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;

/**
 * Resolves IP geolocation data via the internetdata.io API.
 *
 * <p>Selected by naming this class in <code>factories.geoIPServiceClass</code>. The country
 * code is resolved with or without <code>api.geoIPKey</code>; the city, region and point are
 * only present in the answers of a key whose plan includes them.
 *
 * <p>Threading: instances hold no mutable state, so one instance can serve concurrent lookups.
 */
public class InternetData extends AbstractCachingGeoIPService {
	private static final String INTERNETDATA_DOMAIN = "https://api.internetdata.io/";

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(InternetData.class);

	/**
	 * Looks up geolocation metadata for the given IP address.
	 *
	 * <p>Side effects: performs an outbound HTTPS call to api.internetdata.io when the value
	 * is not already present in the inherited cache.
	 *
	 * @param ipAddress the IPv4 or IPv6 address to resolve
	 * @return the resolved geolocation, or {@link IPGeolocation#EMPTY} when lookup
	 *         fails or no usable location is returned
	 */
	@Override
	protected @Nonnull IPGeolocation doGeolocation(@Nonnull String ipAddress) {
		IPGeolocation result = IPGeolocation.EMPTY;

		try {
			HttpRequest.Builder request = HttpRequest.newBuilder().uri(URI.create(INTERNETDATA_DOMAIN + ipAddress)).GET();
			if (UtilImpl.GEO_IP_KEY != null) {
				request.header("Authorization", "Bearer " + UtilImpl.GEO_IP_KEY);
			}

			HttpResponse<String> response = send(HttpClient.newHttpClient(), request.build());
			if (response.statusCode() == 200) {
				@SuppressWarnings("unchecked")
				Map<String, Object> json = (Map<String, Object>) JSON.unmarshall(response.body());
				@SuppressWarnings("unchecked")
				Map<String, Object> location = (Map<String, Object>) json.get("location");
				if (location != null) {
					result = toGeolocation(location);
				}
			}
			else {
				LOGGER.error("Error fetching data IP : {} : HTTP Error - {}", ipAddress, Integer.valueOf(response.statusCode()));
			}
		}
		catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			LOGGER.error("Error fetching data: IP {}", ipAddress, e);
		}
		catch (Exception e) {
			LOGGER.error("Error fetching data: IP {}", ipAddress, e);
		}

		return result;
	}

	private static @Nonnull IPGeolocation toGeolocation(@Nonnull Map<String, Object> location) {
		String city = UtilImpl.processStringValue((String) location.get("city"));
		String region = UtilImpl.processStringValue((String) location.get("region"));
		String countryCode = UtilImpl.processStringValue((String) location.get("country"));
		if ((city == null) && (region == null) && (countryCode == null)) {
			return IPGeolocation.EMPTY;
		}

		Point point = null;
		if ((location.get("latitude") instanceof Number latitude) && (location.get("longitude") instanceof Number longitude)) {
			point = new GeometryFactory().createPoint(new Coordinate(longitude.doubleValue(), latitude.doubleValue()));
		}
		return new IPGeolocation(city, region, countryCode, point);
	}

	/**
	 * Sends the given request using the provided HTTP client.
	 *
	 * <p>Exposed as a test seam so tests can stub network behaviour deterministically.
	 *
	 * @param client the HTTP client used to execute the request
	 * @param request the prepared request to send
	 * @return the HTTP response containing the internetdata.io payload
	 * @throws IOException if request execution fails due to I/O errors
	 * @throws InterruptedException if the calling thread is interrupted while waiting
	 *         for the response
	 */
	@SuppressWarnings("static-method")
	protected @Nonnull HttpResponse<String> send(@Nonnull HttpClient client, @Nonnull HttpRequest request) throws IOException, InterruptedException {
		return client.send(request, HttpResponse.BodyHandlers.ofString());
	}
}
