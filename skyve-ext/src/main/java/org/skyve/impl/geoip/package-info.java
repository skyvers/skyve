/**
 * GeoIP service implementations for resolving IP addresses to geographic locations.
 *
 * <p>{@code AbstractCachingGeoIPService} provides a caching base layer.
 * {@code IPInfoIo} calls the ipinfo.io REST API. {@code IP2LocationIo} calls the
 * IP2Location.io REST API and {@code IP2Location} reads a local IP2Location
 * BIN database, either LITE or commercial. {@code NoOpGeoIPService}
 * is a no-operation stub. {@code GeoIPServiceStaticSingleton} holds the
 * configured runtime instance.
 */
package org.skyve.impl.geoip;
