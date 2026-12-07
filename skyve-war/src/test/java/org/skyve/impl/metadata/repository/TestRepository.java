package org.skyve.impl.metadata.repository;

import java.util.function.Consumer;

import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;

/**
 * The application's repository, of one test only, that the test puts documents into, and whose directory it can read
 * the documents of the test module from. Tests with a repository of their own that does more extend it.
 */
public class TestRepository extends LocalDataStoreRepository {
	/** Returns the directory that the repository reads the application from, which ends in a separator. */
	public String path() {
		return absolutePath;
	}

	/**
	 * Reads a document of the test module from the application's metadata.
	 * 
	 * @param documentName	the name of the document
	 * @return	a new copy of the document's metadata, for the caller to change
	 */
	public DocumentMetaData testDocument(String documentName) {
		return XMLMetaData.unmarshalDocumentFile(path() + "modules/test/" + documentName + '/' + documentName + ".xml");
	}

	/**
	 * Puts an override of a document of the test module's into the repository for a customer.
	 * 
	 * @param customer	the customer to override for
	 * @param module	the customer's module to put the override into
	 * @param documentName	the name of the document of the test module to override
	 * @param change	what to change in the document's copy
	 * @return	the override
	 */
	public Document override(Customer customer, Module module, String documentName, Consumer<DocumentMetaData> change) {
		DocumentMetaData document = testDocument(documentName);
		change.accept(document);
		return putDocument(customer, module, document);
	}

	/**
	 * Refers to a document of the module's own, or of another module's, as the module does.
	 * 
	 * @param module	the module to refer in
	 * @param documentName	the name of the document
	 * @param referencedModuleName	the module that the document is in, or null for the module's own
	 */
	public static void refer(Module module, String documentName, String referencedModuleName) {
		DocumentRef ref = new DocumentRef();
		ref.setReferencedModuleName(referencedModuleName);
		ref.setOwningModuleName((referencedModuleName == null) ? module.getName() : referencedModuleName);
		module.getDocumentRefs().put(documentName, ref);
	}
}
