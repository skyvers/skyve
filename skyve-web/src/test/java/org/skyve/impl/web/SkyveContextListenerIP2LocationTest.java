package org.skyve.impl.web;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.net.MalformedURLException;
import java.net.URL;
import java.net.URLClassLoader;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.impl.geoip.GeoIPServiceStaticSingleton;
import org.skyve.impl.util.UtilImpl;

@SuppressWarnings("static-method")
class SkyveContextListenerIP2LocationTest {
	private static final String OFFLINE = "org.skyve.impl.geoip.IP2Location";
	private static final String ONLINE = "org.skyve.impl.geoip.IP2LocationIo";

	private static final class IsolatedLoader extends URLClassLoader {
		private final List<String> requested = new ArrayList<>();

		private IsolatedLoader() throws MalformedURLException {
			super(classpath(), SkyveContextListenerIP2LocationTest.class.getClassLoader());
		}

		@Override
		protected Class<?> loadClass(String name, boolean resolve) throws ClassNotFoundException {
			synchronized (getClassLoadingLock(name)) {
				if (OFFLINE.equals(name) || name.startsWith(OFFLINE + "$") || name.startsWith("com.ip2location.")) {
					requested.add(name);
				}
				if (name.startsWith("com.ip2location.")) {
					throw new ClassNotFoundException(name);
				}
				if (name.startsWith("org.skyve.")) {
					Class<?> loaded = findLoadedClass(name);
					if (loaded == null) {
						loaded = findClass(name);
					}
					if (resolve) {
						resolveClass(loaded);
					}
					return loaded;
				}
				return super.loadClass(name, resolve);
			}
		}
	}

	private static URL[] classpath() throws MalformedURLException {
		Set<URL> urls = new LinkedHashSet<>();
		urls.add(SkyveContextListener.class.getProtectionDomain().getCodeSource().getLocation());
		urls.add(GeoIPServiceStaticSingleton.class.getProtectionDomain().getCodeSource().getLocation());
		urls.add(UtilImpl.class.getProtectionDomain().getCodeSource().getLocation());
		for (String entry : System.getProperty("java.class.path").split(File.pathSeparator)) {
			urls.add(new File(entry).toURI().toURL());
		}
		return urls.toArray(new URL[0]);
	}

	private static void configure(IsolatedLoader loader, Map<String, Object> factories) throws Exception {
		Class<?> listener = loader.loadClass("org.skyve.impl.web.SkyveContextListener");
		Method method = listener.getDeclaredMethod("configureServiceFactories", Map.class);
		method.setAccessible(true);
		method.invoke(null, factories);
	}

	private static String currentService(IsolatedLoader loader) throws Exception {
		Class<?> singleton = loader.loadClass("org.skyve.impl.geoip.GeoIPServiceStaticSingleton");
		return singleton.getMethod("get").invoke(null).getClass().getName();
	}

	private static void withLoader(LoaderAction action) throws Exception {
		ClassLoader original = Thread.currentThread().getContextClassLoader();
		try (IsolatedLoader loader = new IsolatedLoader()) {
			Thread.currentThread().setContextClassLoader(loader);
			action.run(loader);
		}
		finally {
			Thread.currentThread().setContextClassLoader(original);
		}
	}

	@FunctionalInterface
	private interface LoaderAction {
		void run(IsolatedLoader loader) throws Exception;
	}

	@Test
	void defaultAndOnlineServicesWorkWithoutIP2LocationLibrary() throws Exception {
		withLoader(loader -> {
			configure(loader, Map.of());
			assertEquals("org.skyve.impl.geoip.NoOpGeoIPService", currentService(loader));

			loader.loadClass("org.skyve.impl.util.UtilImpl").getField("GEO_IP_KEY").set(null, "test-key");
			configure(loader, Map.of());
			assertEquals("org.skyve.impl.geoip.IPInfoIo", currentService(loader));

			configure(loader, Map.of("geoIPServiceClass", ONLINE));
			assertEquals(ONLINE, currentService(loader));
			assertTrue(loader.requested.isEmpty(), "Other services must not load the offline IP2Location service");

			InvocationTargetException error = assertThrows(InvocationTargetException.class,
					() -> configure(loader, Map.of("geoIPServiceClass", "org.skyve.impl.geoip.DoesNotExist")));
			assertEquals("Could not find factories.geoIPServiceClass org.skyve.impl.geoip.DoesNotExist",
							error.getCause().getMessage());
		});
	}

	@Test
	void offlineServiceWithoutLibraryReportsRequiredDependency() throws Exception {
		withLoader(loader -> {
			InvocationTargetException error = assertThrows(InvocationTargetException.class,
					() -> configure(loader, Map.of("geoIPServiceClass", OFFLINE)));
			Throwable cause = error.getCause();
			assertEquals(IllegalStateException.class, cause.getClass());
			assertTrue(cause.getMessage().contains("com.ip2location:ip2location-java:8.13.0"));
			assertTrue(cause.getMessage().contains("pom.xml"));
			assertFalse(loader.requested.isEmpty());
		});
	}
}
