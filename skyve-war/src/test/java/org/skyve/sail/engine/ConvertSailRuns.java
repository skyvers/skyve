package org.skyve.sail.engine;

import java.io.PrintStream;

import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;

/**
 * A JVM of its own for {@code ConvertSailH2Test}: runs the command line twice over a script, then once into an output
 * that cannot be written, in one JVM, as a build's JVM goes on after the goal, and prints each exit code with what the
 * run left behind: whether a persistence is bound to the thread, whether a session factory is built, and the data store
 * and persistence classes.
 */
final class ConvertSailRuns {
	/**
	 * Prevents instances.
	 */
	private ConvertSailRuns() {
	}

	/**
	 * Runs the conversions and prints, before them and after each, a line of what is left.
	 *
	 * @param args the customer, the first output folder, the second, a file where an output folder cannot be made, and
	 * 			the script
	 */
	@SuppressWarnings("java:S106") // the test reads this JVM's output
	public static void main(String[] args) {
		PrintStream out = System.out;
		PrintStream err = System.err;
		out.println("before: " + left());
		for (int i = 1; i <= 2; i++) {
			int code = ConvertSail.run(new String[] {args[0], args[i], args[4]}, out, err);
			out.println("run " + i + ": " + code + ' ' + left());
		}
		int code = ConvertSail.run(new String[] {args[0], args[3], args[4]}, out, err);
		out.println("unwritable: " + code + ' ' + left());
	}

	/**
	 * Returns what a run leaves behind that a later one in the JVM would find.
	 *
	 * @return the text
	 */
	private static String left() {
		return "persistence " + AbstractPersistence.isPresent() + ", factory " + AbstractHibernatePersistence.Factory.isBuilt() +
				", data store " + UtilImpl.DATA_STORE +
				", persistence class " + AbstractPersistence.IMPLEMENTATION_CLASS + ", dynamic class " +
				AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS + ", DDL sync " + UtilImpl.DDL_SYNC;
	}
}
