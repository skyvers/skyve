package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertAll;

import java.util.Objects;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.function.ThrowingConsumer;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentCollection;
import org.skyve.metadata.model.document.fluent.FluentDocument;
import org.skyve.metadata.model.document.fluent.FluentInverseMany;
import org.skyve.metadata.model.document.fluent.FluentInverseOne;
import org.skyve.metadata.model.document.fluent.FluentParentDocument;
import org.skyve.metadata.model.document.fluent.FluentPersistent;
import org.skyve.metadata.model.document.fluent.FluentText;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.repository.ProvidedRepository;

import util.AbstractH2Test;

/**
 * A hierarchy of documents over three modules: {@code test.HierarchyBottom} extends {@code kitchensink.HierarchyMiddle},
 * which extends {@code admin.HierarchyTop}. Each module refers to the document that its own document extends, and no further.
 * The documents and the references are put into the repository of each test.
 */
abstract class AbstractDocumentHierarchyH2Test extends AbstractH2Test {
	static final String BOTTOM = "HierarchyBottom";
	static final String MIDDLE = "HierarchyMiddle";
	static final String TOP = "HierarchyTop";
	static final String TARGET = "HierarchyTarget";
	static final String PARENT = "HierarchyParent";

	/** What a module makes of the names of documents further up the hierarchy than the one its own document extends. */
	enum Names {
		/** It knows none of them. */
		UNKNOWN,
		/** It has documents of its own of those names, which are other documents. */
		ITS_OWN,
		/** It refers to the documents of the hierarchy too, as an application had to for some of this to work. */
		REFERRED_TO
	}

	ProvidedRepository original;
	LocalDataStoreRepository repository;
	Customer customer;
	Module test;
	Module kitchensink;
	Module admin;
	Document bottom;

	@BeforeEach
	void keepTheRepository() {
		original = ProvidedRepositoryFactory.getNullSafe();
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(original);
	}

	/** Makes a new repository, whose modules know nothing of the hierarchy, the repository in use. */
	void makeTheRepository() {
		repository = new LocalDataStoreRepository();
		DefaultRepository chain = new DefaultRepository();
		chain.removeDelegate(1);
		chain.addDelegate(repository);
		ProvidedRepositoryFactory.set(chain);

		customer = Objects.requireNonNull(chain.getCustomer(CUSTOMER));
		chain.getRouter(); // loads every customer, some of which have not the modules of the hierarchy
		test = customer.getModule("test");
		kitchensink = customer.getModule("kitchensink");
		admin = customer.getModule("admin");
	}

	/** Makes the checks for each of the things a module can make of the names, in a new repository. */
	void withEachOfTheNames(ThrowingConsumer<Names> checks) {
		assertAll(Stream.of(Names.values()).map(names -> () -> assertAll(names.name(), () -> {
			makeTheRepository();
			checks.accept(names);
		})));
	}

	/** Puts the hierarchy into the repository. */
	void hierarchy(Names names) {
		repository.putDocument(admin, text(document(PARENT, "ADM"), "parentText").get());
		refer(admin, PARENT, null);
		repository.putDocument(admin, text(document(TARGET, "ADM"), "targetText").get());
		refer(admin, TARGET, null);
		repository.putDocument(admin, text(document(TOP, "ADM").parentDocument(new FluentParentDocument().parentDocumentName(PARENT)), "topText").addAssociation(
				new FluentAssociation().name("topLink").displayName("Top Link").documentName(TARGET).type(AssociationType.aggregation)).get());
		refer(admin, TOP, null);

		repository.putDocument(kitchensink, text(document(MIDDLE, "KIT").extendsDocument(TOP), "middleText").get());
		refer(kitchensink, MIDDLE, null);
		refer(kitchensink, TOP, "admin");

		bottom = repository.putDocument(test, text(document(BOTTOM, "TEST").extendsDocument(MIDDLE), "bottomText").get());
		refer(test, BOTTOM, null);
		refer(test, MIDDLE, "kitchensink");

		for (String documentName : new String[] {TOP, TARGET, PARENT}) {
			know(names, test, documentName, "admin");
		}
	}

	/** Makes the name of a document of another module known in a module, or not. */
	void know(Names names, Module module, String documentName, String owningModuleName) {
		if (names == Names.ITS_OWN) {
			repository.putDocument(module, text(document(documentName, "OWN"), "ownText").get());
			refer(module, documentName, null);
		}
		else if (names == Names.REFERRED_TO) {
			refer(module, documentName, owningModuleName);
		}
	}

	/** Refers to a document in a module: one of its own, or another module's. */
	static void refer(Module module, String documentName, String referencedModuleName) {
		DocumentRef ref = new DocumentRef();
		ref.setReferencedModuleName(referencedModuleName);
		ref.setOwningModuleName((referencedModuleName == null) ? module.getName() : referencedModuleName);
		module.getDocumentRefs().put(documentName, ref);
	}

	static FluentDocument document(String name, String tablePrefix) {
		return new FluentDocument().name(name)
									.singularAlias(name)
									.pluralAlias(name)
									.bizKeyExpression(name)
									.persistent(new FluentPersistent().name(tablePrefix + '_' + name).strategy(ExtensionStrategy.joined));
	}

	/** Adds a relation of each kind to a document. */
	static FluentDocument relations(FluentDocument document, String relatedDocumentName) {
		FluentInverseOne inverseOne = new FluentInverseOne().name("topInverse").documentName(relatedDocumentName);
		inverseOne.get().setReferenceName("top");
		FluentInverseMany inverseMany = new FluentInverseMany().name("topInverses").documentName(relatedDocumentName);
		inverseMany.get().setReferenceName("top");
		return document.addAssociation(new FluentAssociation().name("topLink")
																.displayName("Top Link")
																.documentName(relatedDocumentName)
																.type(AssociationType.aggregation))
						.addCollection(new FluentCollection().name("topLinks")
																.displayName("Top Links")
																.documentName(relatedDocumentName)
																.type(CollectionType.aggregation)
																.minCardinality(0))
						.addInverseOne(inverseOne.displayName("Top Inverse"))
						.addInverseMany(inverseMany.displayName("Top Inverses"));
	}

	static FluentDocument text(FluentDocument document, String name) {
		return document.addText(textAttribute(name));
	}

	static FluentText textAttribute(String name) {
		return new FluentText().name(name).displayName(name).length(10);
	}
}
