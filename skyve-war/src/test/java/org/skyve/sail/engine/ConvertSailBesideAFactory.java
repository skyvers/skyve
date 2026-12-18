package org.skyve.sail.engine;

import java.io.PrintStream;

import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.persistence.DataStore;

/**
 * A JVM of its own for {@code ConvertSailH2Test}: builds a Skyve session factory over a database of its own, as an
 * earlier goal of a build can, runs the command line beside it, closes the factory, and runs the command line again,
 * printing whether a factory is built at each step and each exit code.
 */
final class ConvertSailBesideAFactory {
	/**
	 * Prevents instances.
	 */
	private ConvertSailBesideAFactory() {
	}

	/**
	 * Builds a factory, converts beside it, closes it and converts again, printing a line for each step.
	 *
	 * @param args the customer, the output folder and the script
	 */
	@SuppressWarnings("java:S106") // the test reads this JVM's output
	public static void main(String[] args) {
		PrintStream out = System.out;
		PrintStream err = System.err;
		out.println("start: factory " + AbstractHibernatePersistence.Factory.isBuilt());
		AbstractHibernatePersistence.Factory.close();
		out.println("closed before built: factory " + AbstractHibernatePersistence.Factory.isBuilt());

		ProvidedRepositoryFactory.set(new LocalDesignRepository());
		UtilImpl.DATA_STORE = new DataStore("org.h2.Driver", "jdbc:h2:mem:anotherGoal", "user", "password", "org.skyve.impl.persistence.hibernate.dialect.H2SpatialDialect");
		UtilImpl.DDL_SYNC = false;
		AbstractHibernatePersistence.Factory.build();
		AbstractHibernatePersistence.Factory.build();
		out.println("built twice: factory " + AbstractHibernatePersistence.Factory.isBuilt());

		int beside = ConvertSail.run(args, out, err);
		out.println("beside: " + beside + " factory " + AbstractHibernatePersistence.Factory.isBuilt());

		AbstractHibernatePersistence.Factory.close();
		AbstractHibernatePersistence.Factory.close();
		out.println("closed twice: factory " + AbstractHibernatePersistence.Factory.isBuilt());

		int after = ConvertSail.run(args, out, err);
		out.println("after: " + after + " factory " + AbstractHibernatePersistence.Factory.isBuilt());
	}
}
