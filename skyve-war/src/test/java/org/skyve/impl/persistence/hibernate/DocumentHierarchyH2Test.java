package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.lang.reflect.Method;
import java.util.Objects;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;

import modules.test.domain.OverrideLinkTarget;
import util.AbstractH2Test;

/**
 * Tests a hierarchy of documents over more than one module: {@code test.OverrideLinkTarget} extends a document of admin's,
 * which extends another of admin's that the test module does not refer to. The documents and references are put into the
 * repository of the test.
 */
class DocumentHierarchyH2Test extends AbstractH2Test {
	private static final String MIDDLE = "HierarchyMiddle";

	private ProvidedRepository original;
	private HierarchyRepository repository;
	private User superUser;
	private Customer customer;
	private Module test;
	private Module admin;

	@BeforeEach
	void makeTheRepository() {
		original = ProvidedRepositoryFactory.getNullSafe();
		repository = new HierarchyRepository();
		DefaultRepository chain = new DefaultRepository();
		chain.removeDelegate(1);
		chain.addDelegate(repository);
		ProvidedRepositoryFactory.set(chain);

		superUser = CORE.getPersistence().getUser();
		customer = Objects.requireNonNull(chain.getCustomer("test"));
		test = customer.getModule("test");
		admin = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(original);
		AbstractPersistence.get().setUser(superUser);
	}

	/** The test module has a document of its own with the name of the one at the top, which is another document. */
	@Test
	void theFiltersOfADocumentOfTheSameNameInTheFirstModuleAreNotChanged() throws Exception {
		CORE.getPersistence().newSQL("insert into TEST_DeleteDuringPostDelete (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId) " +
										"values (:id, 0, '20200101000000000x', 'k', 'test', 'bob')")
								.putParameter("id", UUID.randomUUID().toString(), false)
								.execute();
		AbstractPersistence.get().setUser(user());
		assertEquals(0, deleteDuringPostDeletes());
		Document bottom = hierarchy("DeleteDuringPostDelete", ExtensionStrategy.joined);
		refer(test, "DeleteDuringPostDelete", null);

		Method setFilters = AbstractHibernatePersistence.class.getDeclaredMethod("setFilters", Document.class, DocumentPermissionScope.class);
		setFilters.setAccessible(true);
		setFilters.invoke(AbstractPersistence.get(), bottom, DocumentPermissionScope.global);

		assertEquals(0, deleteDuringPostDeletes());
	}

	@Test
	void aBeanIsUpsertedThroughTheModuleOfEachDocument() {
		AbstractPersistence.get().setUser(new SuperUser(user()));
		hierarchy("HierarchyTop", ExtensionStrategy.mapped);
		OverrideLinkTarget bean = new OverrideLinkTarget();
		bean.setText("upserted");
		bean.setBizCustomer("test");
		bean.setBizUserId("alice");

		CORE.getPersistence().upsertBeanTuple(bean);

		assertEquals("upserted", CORE.getPersistence().newSQL("select text from TEST_OverrideLinkTarget where bizId = :id")
															.putParameter("id", bean.getBizId(), false)
															.scalarResult(String.class));
	}

	/** Makes a user of the test customer with no role. */
	private static UserImpl user() {
		UserImpl result = new UserImpl();
		result.setCustomerName("test");
		result.setName("alice");
		result.setId("alice");
		return result;
	}

	/** Puts the hierarchy into the repository and returns the document at the bottom. */
	private Document hierarchy(String topName, ExtensionStrategy strategy) {
		Module[] owners = {admin, admin, test};
		String[] names = {topName, MIDDLE, "OverrideLinkTarget"};
		refer(admin, topName, null);
		refer(admin, MIDDLE, null);
		refer(test, MIDDLE, AppConstants.ADMIN_MODULE_NAME);
		Document result = null;
		for (int i = 0; i < names.length; i++) {
			DocumentMetaData document = XMLMetaData.unmarshalDocumentFile(repository.path() + "modules/test/OverrideLinkTarget/OverrideLinkTarget.xml");
			document.setName(names[i]);
			if (i > 0) {
				Extends inherits = new Extends();
				inherits.setDocumentName(names[i - 1]);
				document.setExtends(inherits);
			}
			if (i < 2) { // not the table of the document at the bottom
				document.getAttributes().clear();
				Persistent persistent = new Persistent();
				persistent.setStrategy(strategy);
				if (strategy != ExtensionStrategy.mapped) {
					persistent.setName("TEST_" + names[i]);
				}
				document.setPersistent(persistent);
			}
			result = repository.putDocument(customer, owners[i], document);
		}
		return Objects.requireNonNull(result);
	}

	/** Refers to a document in a module: one of its own, or another module's. */
	private static void refer(Module module, String documentName, String referencedModuleName) {
		DocumentRef ref = new DocumentRef();
		ref.setReferencedModuleName(referencedModuleName);
		ref.setOwningModuleName((referencedModuleName == null) ? module.getName() : referencedModuleName);
		module.getDocumentRefs().put(documentName, ref);
	}

	/** Counts the rows of the test module's document that the persistence's user reads. */
	private static int deleteDuringPostDeletes() {
		return CORE.getPersistence().newBizQL("select bean.bizId from {test.DeleteDuringPostDelete} as bean").scalarResults(String.class).size();
	}

	/** The application's repository, of this test only. */
	private static final class HierarchyRepository extends LocalDataStoreRepository {
		private String path() {
			return absolutePath;
		}
	}
}
