package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;

import modules.test.domain.OverrideJoinedBase;
import modules.test.domain.OverrideJoinedSub;
import util.AbstractH2Test;

/**
 * Tests that the checks made as a bean of an ORM sub-class is saved leave the filters of the document it extends, which
 * are the sub-class's too, as they were.
 */
@SuppressWarnings("static-method")
class SubclassScopeResetH2Test extends AbstractH2Test {
	@Test
	void savingABeanOfASubclassLeavesTheScopeOfTheDocumentItExtends() {
		User superUser = CORE.getPersistence().getUser();
		CORE.getPersistence().newSQL("insert into TEST_OverrideJoinedBase (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId) " +
										"values ('other', 0, '20200101000000000x', 'k', 'other', 'bob')").execute();
		UserImpl alice = new UserImpl() {
			private static final long serialVersionUID = 1L;

			@Override
			public DocumentPermissionScope getScope(String moduleName, String documentName) {
				return OverrideJoinedBase.DOCUMENT_NAME.equals(documentName) ? DocumentPermissionScope.none : DocumentPermissionScope.global;
			}
		};
		alice.setCustomerName(CUSTOMER);
		alice.setName("alice");
		alice.setId("alice");
		AbstractPersistence.get().setUser(alice);
		try {
			assertEquals(List.of(), bases());

			CORE.getPersistence().save(OverrideJoinedSub.newInstance());

			assertEquals(List.of(), bases(), "no privilege on the document it extends");
		}
		finally {
			AbstractPersistence.get().setUser(superUser);
		}
	}

	private static List<String> bases() {
		return CORE.getPersistence().newBizQL("select bean.bizId from {test.OverrideJoinedBase} as bean").scalarResults(String.class);
	}
}
