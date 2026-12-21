package org.skyve.impl.geoip;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.verify;
import static org.mockito.ArgumentMatchers.any;

import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.net.URI;
import java.io.IOException;
import java.util.Objects;
import java.util.Optional;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.util.UtilImpl;
import org.skyve.util.IPGeolocation;

class IP2LocationIoTest {
	private String savedKey;

	@BeforeEach
	void saveKey() {
		savedKey = UtilImpl.GEO_IP_KEY;
		UtilImpl.GEO_IP_KEY = null;
	}

	@AfterEach
	void restoreKey() {
		UtilImpl.GEO_IP_KEY = savedKey;
	}

	private static final class CapturingService extends IP2LocationIo {
		private final HttpResponse<String> response;
		private HttpRequest captured;

		CapturingService(HttpResponse<String> response) {
			this.response = response;
		}

		@Override
		protected HttpResponse<String> send(HttpClient client, HttpRequest request) throws IOException, InterruptedException {
			captured = request;
			return response;
		}
	}

	@SuppressWarnings("boxing")
	private static HttpResponse<String> response(int status, String body) {
		final HttpResponse<String> response = mock(HttpResponse.class);
		when(response.statusCode()).thenReturn(Integer.valueOf(status));
		when(response.body()).thenReturn(body);
		return response;
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyAndReinterruptsOnInterruptedException() {
		IP2LocationIo service = new IP2LocationIo() {
			@Override
			protected HttpResponse<String> send(HttpClient client, HttpRequest request) throws IOException, InterruptedException {
				throw new InterruptedException("interrupted");
			}
		};

		try {
			Thread.interrupted();
			IPGeolocation geolocation = service.doGeolocation("203.0.113.10");
			assertSame(IPGeolocation.EMPTY, geolocation);
			assertTrue(Thread.currentThread().isInterrupted());
		}
		finally {
			Thread.interrupted();
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyOnSendFailure() {
		IP2LocationIo service = new IP2LocationIo() {
			@Override
			protected HttpResponse<String> send(HttpClient client, HttpRequest request) throws IOException, InterruptedException {
				throw new IllegalStateException("boom");
			}
		};

		IPGeolocation geolocation = service.doGeolocation("203.0.113.11");
		assertSame(IPGeolocation.EMPTY, geolocation);
	}

	@Test
	@SuppressWarnings({ "static-method", "boxing" })
	void doGeolocationParsesSuccessfulPayloadWithLocation() {
		CapturingService service = new CapturingService(response(200, "{\"ip\":\"8.8.8.8\",\"country_code\":\"US\",\"region_name\":\"California\",\"city_name\":\"Mountain View\",\"latitude\":37.38605,\"longitude\":-122.08385}"));

		IPGeolocation geolocation = service.doGeolocation("8.8.8.8");
		assertEquals("Mountain View", geolocation.city());
		assertEquals("California", geolocation.region());
		assertEquals("US", geolocation.countryCode());
		assertNotNull(geolocation.location());
		var location = Objects.requireNonNull(geolocation.location());
		assertEquals(Double.valueOf(-122.08385d), Double.valueOf(location.getX()));
		assertEquals(Double.valueOf(37.38605d), Double.valueOf(location.getY()));

		assertEquals("https://api.ip2location.io/?ip=8.8.8.8", service.captured.uri().toString());
		assertFalse(service.captured.headers().firstValue("Authorization").isPresent());
	}

	@Test
	@SuppressWarnings({ "static-method", "boxing" })
	void doGeolocationSendsBearerHeaderWhenKeyIsSet() {
		UtilImpl.GEO_IP_KEY = "test-key";
		CapturingService service = new CapturingService(response(200, "{\"country_code\":\"AU\",\"region_name\":\"South Australia\",\"city_name\":\"Adelaide\",\"latitude\":-34.9285,\"longitude\":138.6007}"));

		IPGeolocation geolocation = service.doGeolocation("203.0.113.12");
		assertEquals("AU", geolocation.countryCode());

		Optional<String> authorization = service.captured.headers().firstValue("Authorization");
		assertTrue(authorization.isPresent());
		assertEquals("Bearer test-key", authorization.orElse(null));
		assertFalse(service.captured.uri().toString().contains("key="));
	}

	@Test
	@SuppressWarnings({ "static-method", "boxing" })
	void doGeolocationReturnsEmptyOnNon200Response() {
		CapturingService service = new CapturingService(response(503, "{}"));

		IPGeolocation geolocation = service.doGeolocation("203.0.113.13");
		assertSame(IPGeolocation.EMPTY, geolocation);
		assertNull(geolocation.location());
	}

	@Test
	@SuppressWarnings({ "static-method", "boxing" })
	void doGeolocationReturnsEmptyOn429LimitReached() {
		CapturingService service = new CapturingService(response(429, "{\"error\":{\"error_code\":10007,\"error_message\":\"Insufficient credit.\"}}"));

		IPGeolocation geolocation = service.doGeolocation("203.0.113.16");
		assertSame(IPGeolocation.EMPTY, geolocation);
	}

	@Test
	@SuppressWarnings({ "static-method", "boxing" })
	void doGeolocationParsesSuccessfulPayloadWithoutLocation() {
		CapturingService service = new CapturingService(response(200, "{\"country_code\":\"AU\",\"region_name\":\"South Australia\",\"city_name\":\"Adelaide\"}"));

		IPGeolocation geolocation = service.doGeolocation("203.0.113.14");
		assertEquals("Adelaide", geolocation.city());
		assertEquals("South Australia", geolocation.region());
		assertEquals("AU", geolocation.countryCode());
		assertNull(geolocation.location());
	}

	@Test
	@SuppressWarnings({ "static-method", "boxing" })
	void doGeolocationTreatsDashCountryCodeAsUnknown() {
		CapturingService service = new CapturingService(response(200, "{\"country_code\":\"-\",\"region_name\":\"-\",\"city_name\":\"-\"}"));

		IPGeolocation geolocation = service.doGeolocation("203.0.113.15");
		assertNull(geolocation.countryCode());
		assertNull(geolocation.location());
	}

	@Test
	@SuppressWarnings({ "static-method", "unchecked" })
	void sendDelegatesToHttpClient() throws Exception {
		HttpClient client = mock(HttpClient.class);
		HttpRequest request = HttpRequest.newBuilder().uri(URI.create("https://example.com")).GET().build();
		HttpResponse<String> expected = mock(HttpResponse.class);
		when(client.send(any(HttpRequest.class), any(HttpResponse.BodyHandler.class))).thenReturn(expected);

		IP2LocationIo service = new IP2LocationIo();
		HttpResponse<String> actual = service.send(client, request);

		assertSame(expected, actual);
		verify(client).send(any(HttpRequest.class), any(HttpResponse.BodyHandler.class));
	}
}
