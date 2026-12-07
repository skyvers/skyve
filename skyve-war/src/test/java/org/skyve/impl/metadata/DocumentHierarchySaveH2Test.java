package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.metadata.AbstractDocumentHierarchyH2Test.MIDDLE;
import static org.skyve.impl.metadata.AbstractDocumentHierarchyH2Test.TOP;
import static org.skyve.impl.metadata.AbstractDocumentHierarchyH2Test.document;
import static org.skyve.impl.metadata.AbstractDocumentHierarchyH2Test.textAttribute;
import static org.skyve.impl.metadata.repository.TestRepository.refer;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.metadata.AbstractDocumentHierarchyH2Test.Names;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentPersistent;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;

import modules.admin.domain.Contact;
import modules.whosin.domain.Staff;
import util.AbstractH2Test;

/**
 * Tests that a bean of a hierarchy of documents over three modules is validated, saved and deleted, when the document at the
 * top has the association: {@code whosin.Staff}, which is really mapped, is made to extend {@code kitchensink.HierarchyMiddle},
 * which extends {@code admin.HierarchyTop}, and to inherit its {@code contact}, which is to {@code admin.Contact}.
 */
class DocumentHierarchySaveH2Test extends AbstractH2Test {
	private static final String DEMO = "demo";

	private ProvidedRepository original;
	private User superUser;
	private AbstractPersistence persistence;
	private Document document;

	@BeforeEach
	void keepTheRepository() {
		original = ProvidedRepositoryFactory.getNullSafe();
		persistence = AbstractPersistence.get();
		superUser = persistence.getUser();

		SuperUser user = new SuperUser();
		user.setCustomerName(DEMO);
		user.setName(USER);
		user.setId(USER);
		persistence.setUser(user);
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(original);
		persistence.setUser(superUser);
	}

	/** The contact is validated as the document that it is of, and the message is bound to the bean saved. */
	@Test
	void aBeanOfAnInheritedAssociationIsValidatedByASave() {
		withEachOfTheNames((names, staff) -> {
			staff.getContact().setName(null);

			ValidationException e = assertThrows(ValidationException.class, () -> persistence.save(document, staff));

			assertEquals(List.of("contact.name"), bindings(e));
			assertNull(persistence.retrieve(document, staff.getBizId()));
		});
	}

	/** All that a save does before it merges the bean, and after it has. */
	@Test
	void aBeanOfAnInheritedAssociationIsVisitedByASave() {
		withEachOfTheNames((names, staff) -> {
			persistence.preMerge(document, staff);

			assertEquals("Fred", staff.getContact().getBizKey());
			assertNotNull(staff.getContact().getBizLock());

			staff.setBizVersion(Integer.valueOf(0));
			staff.getContact().setBizVersion(Integer.valueOf(0));
			assertFalse(staff.getContact().originalValues().isEmpty());
			persistence.postMerge(document, staff);

			assertTrue(staff.getContact().originalValues().isEmpty());
		});
	}

	@Test
	void aBeanWithAnInheritedAssociationIsSaved() {
		withEachOfTheNames((names, staff) -> {
			Staff saved = persistence.save(document, staff);
			persistence.evictAllCached();

			Staff retrieved = Objects.requireNonNull(persistence.retrieve(document, saved.getBizId()));
			assertEquals("code", retrieved.getStaffCode());
			assertEquals("Fred", retrieved.getContact().getName());
		});
	}

	@Test
	void aBeanWithAnInheritedAssociationIsDeleted() {
		withEachOfTheNames((names, staff) -> {
			ProvidedRepository hierarchy = ProvidedRepositoryFactory.getNullSafe();
			ProvidedRepositoryFactory.set(original);
			Staff saved = persistence.save(staff);
			ProvidedRepositoryFactory.set(hierarchy);

			persistence.delete(document, saved);

			persistence.evictAllCached();
			assertNull(persistence.retrieve(document, saved.getBizId()));
			assertNotNull(persistence.retrieve(Contact.MODULE_NAME, Contact.DOCUMENT_NAME, staff.getContact().getBizId()));
		});
	}

	private static List<String> bindings(ValidationException e) {
		List<String> result = new ArrayList<>();
		for (Message message : e.getMessages()) {
			message.getBindings().forEach(result::add);
		}
		return result;
	}

	/** Makes the checks on a new bean for each of the things the module can make of the name, in a new repository. */
	private void withEachOfTheNames(Checks checks) {
		assertAll(Stream.of(Names.values()).map(names -> () -> assertAll(names.name(), () -> {
			ProvidedRepositoryFactory.set(original);
			Staff staff = Staff.newInstance();
			staff.setStaffCode("code");
			staff.setContact(Contact.newInstance());
			staff.getContact().setName("Fred");
			hierarchy(names);
			checks.accept(names, staff);
		})));
	}

	/** Puts the hierarchy into a new repository, which becomes the one in use. */
	private void hierarchy(Names names) {
		LocalDataStoreRepository repository = new LocalDataStoreRepository();
		DefaultRepository chain = new DefaultRepository();
		chain.removeDelegate(1);
		chain.addDelegate(repository);
		ProvidedRepositoryFactory.set(chain);

		Customer customer = Objects.requireNonNull(chain.getCustomer(DEMO));
		chain.getRouter(); // loads every customer, some of which have not the modules of the hierarchy
		Module whosin = customer.getModule(Staff.MODULE_NAME);
		Module kitchensink = customer.getModule("kitchensink");
		Module admin = customer.getModule(Contact.MODULE_NAME);

		FluentPersistent mapped = new FluentPersistent().strategy(ExtensionStrategy.mapped);
		repository.putDocument(admin, document(TOP, mapped).addAssociation(new FluentAssociation().name(Staff.contactPropertyName)
																									.displayName("Contact")
																									.documentName(Contact.DOCUMENT_NAME)
																									.type(AssociationType.aggregation)).get());
		refer(admin, TOP, null);
		repository.putDocument(kitchensink, document(MIDDLE, mapped).extendsDocument(TOP).get());
		refer(kitchensink, MIDDLE, null);
		refer(kitchensink, TOP, Contact.MODULE_NAME);
		document = repository.putDocument(whosin, document(Staff.DOCUMENT_NAME, new FluentPersistent().name("WHO_Staff"))
															.extendsDocument(MIDDLE)
															.addText(textAttribute(Staff.staffCodePropertyName, 50)).get());
		refer(whosin, MIDDLE, "kitchensink");

		if (names == Names.UNKNOWN) {
			whosin.getDocumentRefs().remove(Contact.DOCUMENT_NAME);
		}
		else if (names == Names.ITS_OWN) {
			repository.putDocument(whosin, document(Contact.DOCUMENT_NAME, new FluentPersistent().name("WHO_Contact")).addText(textAttribute("own", 50)).get());
			refer(whosin, Contact.DOCUMENT_NAME, null);
		}
	}

	/** Checks to make on a bean. */
	@FunctionalInterface
	private interface Checks {
		void accept(Names names, Staff staff) throws Exception;
	}
}
