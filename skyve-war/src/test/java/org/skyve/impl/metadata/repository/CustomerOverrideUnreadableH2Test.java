package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.abort;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;

import util.AbstractH2Test;

/**
 * Tests that a customer's version of a module is never silently taken to be the module itself, whose roles can give more:
 * the test customer is given a version of the admin module whose {@code BasicUser} cannot read {@code Contact}.
 */
class CustomerOverrideUnreadableH2Test extends AbstractH2Test {
	private static final String CONTACT_PRIVILEGE = "<document name=\"Contact\" permission=\"_RU_C\" />";

	@TempDir
	Path temp;

	private ProvidedRepository original;
	private Path override;

	@BeforeEach
	void makeTheTree() throws IOException {
		original = ProvidedRepositoryFactory.getNullSafe();
		String real = Objects.requireNonNull(UtilImpl.getAbsoluteBasePath());
		try {
			Files.createSymbolicLink(temp.resolve("modules"), Path.of(real, "modules"));
			for (File customer : Objects.requireNonNull(new File(real + "customers").listFiles())) {
				if (! "test".equals(customer.getName())) {
					Files.createDirectories(temp.resolve("customers"));
					Files.createSymbolicLink(temp.resolve("customers/" + customer.getName()), customer.toPath());
				}
			}
			Path customer = Files.createDirectories(temp.resolve("customers/test/modules")).getParent();
			Files.copy(Path.of(real, "customers/test/test.xml"), customer.resolve("test.xml"));
			Files.createSymbolicLink(customer.resolve("modules/test"), Path.of(real, "customers/test/modules/test"));
			override = Files.createDirectory(customer.resolve("modules/admin"));
		}
		catch (@SuppressWarnings("unused") UnsupportedOperationException e) {
			abort("no symbolic links on this file system");
		}
		String admin = Files.readString(Path.of(real, "modules/admin/admin.xml"), StandardCharsets.UTF_8);
		assertTrue(admin.contains(CONTACT_PRIVILEGE));
		Files.writeString(override.resolve("admin.xml"), admin.replace(CONTACT_PRIVILEGE, ""), StandardCharsets.UTF_8);
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(original);
	}

	@Test
	void theCustomersVersionDecidesWhatItsUsersMayRead() {
		assertFalse(canReadContact(repository()));
	}

	@Test
	void theApplicationDoesNotStartWhenTheCustomersVersionCannotBeRead() throws IOException {
		makeUnreadable();

		boolean gained = false;
		String message = null;
		try {
			gained = canReadContact(repository());
		}
		catch (MetaDataException e) {
			message = e.getMessage();
		}

		boolean read = gained;
		String refusal = String.valueOf(message);
		assertAll(() -> assertFalse(read, "the user gained a privilege that the customer's version does not give"),
					() -> assertTrue(refusal.startsWith("Cannot read " + override), refusal));
	}

	@Test
	void anEvictionIsRefusedWhenTheCustomersVersionCannotBeRead() throws IOException {
		LocalDesignRepository repository = repository();
		assertFalse(canReadContact(repository));
		makeUnreadable();

		assertAll(() -> assertThrows(MetaDataException.class, () -> evict(repository)),
					() -> assertFalse(canReadContact(repository), "the user gained a privilege that the customer's version does not give"));
	}

	@Test
	void anEvictionIsRefusedWhenTheCustomersVersionHasGone() throws IOException {
		LocalDesignRepository repository = repository();
		assertFalse(canReadContact(repository));
		Files.delete(override.resolve("admin.xml"));

		assertAll(() -> {
						MetaDataException e = assertThrows(MetaDataException.class, () -> evict(repository));
						assertEquals("The modules [customers/test/modules/admin] are no longer in " + temp +
										"/. Put them back, or restart Skyve to run without them.", e.getMessage());
					},
					() -> assertFalse(canReadContact(repository), "the user gained a privilege that the customer's version does not give"));
	}

	/** Evicts the metadata of the test customer. */
	private static void evict(LocalDesignRepository repository) {
		repository.evictCachedMetaData(Objects.requireNonNull(repository.getCustomer("test")));
	}

	/** Makes the directory of the customer's version a link to itself, which no user can read. */
	private void makeUnreadable() throws IOException {
		Files.delete(override.resolve("admin.xml"));
		Files.delete(override);
		Files.createSymbolicLink(override, override);
	}

	/** Makes the repository of the tree and installs it. */
	private LocalDesignRepository repository() {
		LocalDesignRepository result = new LocalDesignRepository(temp.toString() + '/', false);
		ProvidedRepositoryFactory.set(result);
		return result;
	}

	/** Determines whether a basic user of the test customer may read contacts. */
	private static boolean canReadContact(ProvidedRepository repository) {
		Customer customer = Objects.requireNonNull(repository.getCustomer("test"));
		Module admin = Objects.requireNonNull(repository.getModule(customer, "admin"));
		UserImpl user = new UserImpl();
		user.setCustomerName("test");
		user.setName("basic");
		user.addRole((RoleImpl) Objects.requireNonNull(admin.getRole("BasicUser")));
		return user.canReadDocument(admin.getDocument(customer, "Contact"));
	}
}
