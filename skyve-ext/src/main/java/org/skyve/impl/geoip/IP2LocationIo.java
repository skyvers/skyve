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
 * Resolves IP geolocation data via the IP2Location.io API.
 *
 * <p>Works without a key (up to 1,000 lookups per day). When {@code api.geoIPKey} is set,
 * it is sent as an {@code Authorization: Bearer} header, which raises the allowance with a free key.
 *
 * <p>Not thread-safe by design: request execution is stateless but uses a per-call
 * {@link HttpClient} and does not share mutable state.
 */
public class IP2LocationIo extends AbstractCachingGeoIPService {
	private static final String IP2LOCATION_IO_URL = "https://api.ip2location.io/?ip=";

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(IP2LocationIo.class);

	/**
	 * Looks up geolocation metadata for the given IP address.
	 *
	 * <p>Side effects: performs an outbound HTTPS call to api.ip2location.io when the value
	 * is not already present in the inherited cache.
	 *
	 * @param ipAddress the IPv4 or IPv6 address to resolve
	 * @return the resolved geolocation, or {@link IPGeolocation#EMPTY} when lookup
	 *         fails or no usable location is returned
	 */
	@Override
	protected @Nonnull IPGeolocation doGeolocation(@Nonnull String ipAddress) {
		IPGeolocation result = IPGeolocation.EMPTY;
		
		HttpClient client = HttpClient.newHttpClient();
		String requestUrl = new StringBuilder(96).append(IP2LOCATION_IO_URL).append(ipAddress).toString();

		HttpRequest.Builder builder = HttpRequest.newBuilder().uri(URI.create(requestUrl)).GET();
		String key = UtilImpl.processStringValue(UtilImpl.GEO_IP_KEY);
		if (key != null) {
			builder.header("Authorization", "Bearer " + key);
		}
		HttpRequest request = builder.build();

		try {
			HttpResponse<String> response = send(client, request);
			if (response.statusCode() == 200) {
				String body = response.body();
				@SuppressWarnings("unchecked")
				Map<String, Object> json = (Map<String, Object>) JSON.unmarshall(body);
				String city = UtilImpl.processStringValue((String) json.get("city_name"));
				String region = UtilImpl.processStringValue((String) json.get("region_name"));
				String countryCode = UtilImpl.processStringValue((String) json.get("country_code"));
				if ("-".equals(countryCode)) {
					countryCode = null;
				}
				Point location = null;
				Object latitude = json.get("latitude");
				Object longitude = json.get("longitude");
				if ((latitude instanceof Number) && (longitude instanceof Number)) {
					location = new GeometryFactory().createPoint(new Coordinate(((Number) longitude).doubleValue(),
																					((Number) latitude).doubleValue()));
				}
				result = new IPGeolocation(city, region, countryCode, location);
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

	/**
	 * Sends the given request using the provided HTTP client.
	 *
	 * <p>Exposed as a test seam so tests can stub network behaviour deterministically.
	 *
	 * @param client the HTTP client used to execute the request
	 * @param request the prepared request to send
	 * @return the HTTP response containing the IP2Location.io payload
	 * @throws IOException if request execution fails due to I/O errors
	 * @throws InterruptedException if the calling thread is interrupted while waiting
	 *         for the response
	 */
	@SuppressWarnings("static-method")
	protected @Nonnull HttpResponse<String> send(@Nonnull HttpClient client, @Nonnull HttpRequest request) throws IOException, InterruptedException {
		return client.send(request, HttpResponse.BodyHandlers.ofString());
	}
}
