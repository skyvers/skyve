package org.skyve.impl.geoip;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.IOException;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.util.UtilImpl;
import org.skyve.util.IPGeolocation;

import com.ip2location.IPResult;

class IP2LocationTest {
	private String savedPath;
	private int openCount;

	@BeforeEach
	void savePath() {
		savedPath = UtilImpl.GEO_IP_DATABASE_PATH;
		UtilImpl.GEO_IP_DATABASE_PATH = "/tmp/IP2LOCATION-LITE-DB1.IPV6.BIN";
		openCount = 0;
	}

	@AfterEach
	void restorePath() {
		UtilImpl.GEO_IP_DATABASE_PATH = savedPath;
	}

	private IP2Location service(IPResult record) {
		return new IP2Location() {
			@Override
			protected void open(String path) throws IOException {
				openCount++;
			}

			@Override
			protected IPResult query(String ipAddress) throws IOException {
				return record;
			}
		};
	}

	private static IPResult record(String status, String countryShort) {
		IPResult record = mock(IPResult.class);
		when(record.getStatus()).thenReturn(status);
		when(record.getCountryShort()).thenReturn(countryShort);
		return record;
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsCountryCodeOnly() {
		IPGeolocation geolocation = service(record("OK", "AU")).doGeolocation("203.0.113.10");
		assertEquals("AU", geolocation.countryCode());
		assertNull(geolocation.city());
		assertNull(geolocation.region());
		assertNull(geolocation.location());
		assertEquals(1, openCount);
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationOpensDatabaseOnce() {
		IP2Location service = service(record("OK", "US"));
		assertEquals("US", service.doGeolocation("8.8.8.8").countryCode());
		assertEquals("US", service.doGeolocation("8.8.4.4").countryCode());
		assertEquals(1, openCount);
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyForDashCountry() {
		IPGeolocation geolocation = service(record("OK", "-")).doGeolocation("203.0.113.11");
		assertSame(IPGeolocation.EMPTY, geolocation);
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyForMissingCountry() {
		IPGeolocation geolocation = service(record("OK", null)).doGeolocation("203.0.113.12");
		assertSame(IPGeolocation.EMPTY, geolocation);
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyForNonOkStatus() {
		IPGeolocation geolocation = service(record("INVALID_IP_ADDRESS", null)).doGeolocation("not-an-ip");
		assertSame(IPGeolocation.EMPTY, geolocation);
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyWhenNoPathConfigured() {
		UtilImpl.GEO_IP_DATABASE_PATH = null;
		IPGeolocation geolocation = service(record("OK", "AU")).doGeolocation("203.0.113.13");
		assertSame(IPGeolocation.EMPTY, geolocation);
		assertEquals(0, openCount);
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyWhenOpenFails() {
		IP2Location service = new IP2Location() {
			@Override
			protected void open(String path) throws IOException {
				throw new IOException("missing file");
			}
		};

		IPGeolocation geolocation = service.doGeolocation("203.0.113.14");
		assertSame(IPGeolocation.EMPTY, geolocation);
	}

	@Test
	@SuppressWarnings("static-method")
	void doGeolocationReturnsEmptyWhenQueryFails() {
		IP2Location service = new IP2Location() {
			@Override
			protected void open(String path) throws IOException {
				// nothing to open in this test
			}

			@Override
			protected IPResult query(String ipAddress) throws IOException {
				throw new IOException("read failure");
			}
		};

		IPGeolocation geolocation = service.doGeolocation("203.0.113.15");
		assertSame(IPGeolocation.EMPTY, geolocation);
	}
}
