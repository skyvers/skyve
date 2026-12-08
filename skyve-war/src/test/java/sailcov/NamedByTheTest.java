package sailcov;

import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.function.Supplier;

/**
 * A test class outside Skyve's packages, so that SAIL media names a run for it: the first caller outside the harness,
 * Skyve, JUnit and the JDK. It lives outside {@code org.skyve} on purpose.
 */
public final class NamedByTheTest {
	private NamedByTheTest() {
		// static only
	}

	/**
	 * Starts the media of a run, as a test method here would, by reflection so that the caller's own frames (inside
	 * Skyve) come after this one's.
	 *
	 * @param mediaClass	{@code SailMedia}, whose {@code start} is package-private
	 * @param selenide	the browser
	 * @param automation	the automation
	 * @param settings	the settings
	 * @return the media
	 * @throws ReflectiveOperationException	if {@code start} cannot be called
	 */
	public static Object start(Class<?> mediaClass, Object selenide, Object automation, Object settings) throws ReflectiveOperationException {
		Method start = startMethod(mediaClass);
		Method found = start;
		// the lambda is named for the method it is in: start
		Supplier<Object> run = () -> {
			try {
				return found.invoke(null, selenide, automation, settings);
			}
			catch (IllegalAccessException | InvocationTargetException e) {
				throw new IllegalStateException(e);
			}
		};
		return run.get();
	}

	/**
	 * Starts the media of a run from a method that is named as a lambda that has no name of its own is: {@code lambda$odd},
	 * with no second {@code $}, so that the run is named for what follows the first.
	 *
	 * @param mediaClass	{@code SailMedia}, whose {@code start} is package-private
	 * @param selenide	the browser
	 * @param automation	the automation
	 * @param settings	the settings
	 * @return the media
	 * @throws ReflectiveOperationException	if {@code start} cannot be called
	 */
	@SuppressWarnings("java:S100") // the name is the point
	public static Object lambda$odd(Class<?> mediaClass, Object selenide, Object automation, Object settings) throws ReflectiveOperationException {
		Method start = startMethod(mediaClass);
		return start.invoke(null, selenide, automation, settings);
	}

	/**
	 * Finds the media's {@code start} with three parameters, and makes it callable.
	 *
	 * @param mediaClass	{@code SailMedia}
	 * @return the method
	 * @throws NoSuchMethodException	if there is none
	 */
	private static Method startMethod(Class<?> mediaClass) throws NoSuchMethodException {
		Method start = null;
		for (Method method : mediaClass.getDeclaredMethods()) {
			if (method.getName().equals("start") && (method.getParameterCount() == 3)) {
				start = method;
			}
		}
		if (start == null) {
			throw new NoSuchMethodException("start");
		}
		start.setAccessible(true);
		return start;
	}
}
