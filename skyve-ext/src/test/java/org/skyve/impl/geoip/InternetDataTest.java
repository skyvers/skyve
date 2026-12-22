package org.skyve.impl.geoip;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.util.UtilImpl;
import org.skyve.util.IPGeolocation;

@SuppressWarnings("static-method")
class InternetDataTest {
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

	@Test
	void doGeolocationReadsTheCountryWithoutAKey() {
		StubbedInternetData service = new StubbedInternetData(200,
				"{\"ip\":\"1.1.1.1\",\"location\":{\"continent\":\"OC\",\"country\":\"AU\",\"country_name\":\"Australia\"}}");

		IPGeolocation geolocation = service.doGeolocation("1.1.1.1");

		assertEquals("AU", geolocation.countryCode());
		assertNull(geolocation.city());
		assertNull(geolocation.region());
		assertNull(geolocation.location());
		assertEquals("https://api.internetdata.io/1.1.1.1", service.sent.uri().toString());
		assertFalse(service.sent.headers().firstValue("Authorization").isPresent());
	}

	@Test
	void doGeolocationSendsTheKeyAndReadsTheFullLocation() {
		UtilImpl.GEO_IP_KEY = "test-key";
		StubbedInternetData service = new StubbedInternetData(200,
				"{\"location\":{\"country\":\"AU\",\"region\":\"Queensland\",\"city\":\"Brisbane\",\"latitude\":-27.46794,\"longitude\":153.02809}}");

		IPGeolocation geolocation = service.doGeolocation("203.0.113.12");

		assertEquals("Bearer test-key", service.sent.headers().firstValue("Authorization").orElse(null));
		assertEquals("AU", geolocation.countryCode());
		assertEquals("Queensland", geolocation.region());
		assertEquals("Brisbane", geolocation.city());
		assertNotNull(geolocation.location());
		var location = Objects.requireNonNull(geolocation.location());
		assertEquals(153.02809d, location.getX());
		assertEquals(-27.46794d, location.getY());
	}

	@Test
	void doGeolocationReturnsEmptyForAnAddressWithNoLocation() {
		// a private address answers every location field as an empty string
		assertSame(IPGeolocation.EMPTY,
				new StubbedInternetData(200, "{\"is_bogon\":true,\"location\":{\"country\":\"\"}}").doGeolocation("10.0.0.1"));
		assertSame(IPGeolocation.EMPTY, new StubbedInternetData(200, "{\"ip\":\"10.0.0.1\"}").doGeolocation("10.0.0.1"));
	}

	@Test
	void doGeolocationReturnsEmptyOnNon200Response() {
		assertSame(IPGeolocation.EMPTY,
				new StubbedInternetData(401, "{\"error\":\"invalid API key\"}").doGeolocation("203.0.113.13"));
	}

	@Test
	void doGeolocationReturnsEmptyOnAnInvalidAddress() {
		assertSame(IPGeolocation.EMPTY, new StubbedInternetData(200, "{}").doGeolocation("not an address"));
	}

	@Test
	void doGeolocationReturnsEmptyOnSendFailure() {
		InternetData service = new InternetData() {
			@Override
			protected HttpResponse<String> send(HttpClient client, HttpRequest request) throws IOException, InterruptedException {
				throw new IOException("boom");
			}
		};

		assertSame(IPGeolocation.EMPTY, service.doGeolocation("203.0.113.11"));
	}

	@Test
	void doGeolocationReturnsEmptyAndReinterruptsOnInterruptedException() {
		InternetData service = new InternetData() {
			@Override
			protected HttpResponse<String> send(HttpClient client, HttpRequest request) throws IOException, InterruptedException {
				throw new InterruptedException("interrupted");
			}
		};

		try {
			Thread.interrupted();
			assertSame(IPGeolocation.EMPTY, service.doGeolocation("203.0.113.10"));
			assertTrue(Thread.currentThread().isInterrupted());
		}
		finally {
			Thread.interrupted();
		}
	}

	@Test
	@SuppressWarnings("unchecked")
	void sendDelegatesToHttpClient() throws Exception {
		HttpClient client = mock(HttpClient.class);
		HttpRequest request = HttpRequest.newBuilder().uri(URI.create("https://example.com")).GET().build();
		HttpResponse<String> expected = mock(HttpResponse.class);
		when(client.send(any(HttpRequest.class), any(HttpResponse.BodyHandler.class))).thenReturn(expected);

		assertSame(expected, new InternetData().send(client, request));
		verify(client).send(any(HttpRequest.class), any(HttpResponse.BodyHandler.class));
	}

	/** Answers every lookup with one saved response and keeps the request it was sent. */
	private static class StubbedInternetData extends InternetData {
		private final HttpResponse<String> response;
		private HttpRequest sent;

		@SuppressWarnings({ "unchecked", "boxing" })
		StubbedInternetData(int status, String body) {
			response = mock(HttpResponse.class);
			when(response.statusCode()).thenReturn(status);
			when(response.body()).thenReturn(body);
		}

		@Override
		protected HttpResponse<String> send(HttpClient client, HttpRequest request) throws IOException, InterruptedException {
			sent = request;
			return response;
		}
	}
}
