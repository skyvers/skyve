package org.skyve.impl.web.service.smartclient;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.smartclient.ListServletCriteria.criterion;

import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.snapshot.CompoundFilterOperator;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.module.Module;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.annotation.Nonnull;
import modules.admin.domain.AdminDocument;
import modules.admin.User.UserExtension;
import modules.admin.domain.DataGroup;
import modules.admin.domain.User;
import modules.admin.domain.UserProxy;
import modules.kitchensink.domain.ListAttributes;
import util.AbstractH2Test;

/**
 * A variant domain column on an association or a number, whose filter is text in the Vue list grid and in SmartClient
 * (SmartClientQueryColumnDefinition): the typed text is matched against the values' descriptions, whose codes (bean
 * ids, or numbers) are what the database compares. The Vue list grid sends iContains and iNotContains, and a filter
 * saved before it offered only those can send iStartsWith, equals, iNotEqual or notEqual; the positive ones mean
 * contains and the negative ones not contains. SmartClientListServletOperatorsH2Test covers a variant text attribute.
 */
@SuppressWarnings("static-method")
class SmartClientListServletVariantDomainsH2Test extends AbstractH2Test {
	private static final String TEXT = ListAttributes.textPropertyName;
	private static final String NUMBER = ListAttributes.normalIntegerPropertyName;

	@Test
	void anAssociationFiltersByItsValuesDescriptions() throws Exception {
		Customer customer = CORE.getCustomer();
		Module module = customer.getModule(User.MODULE_NAME);
		org.skyve.metadata.model.document.Document document = module.getDocument(customer, User.DOCUMENT_NAME);
		Persistence persistence = CORE.getPersistence();
		DataGroup north = persistence.save(dataGroup("VD North Region"));
		DataGroup south = persistence.save(dataGroup("VD South Region"));
		String northUser = saveUser(persistence, north);
		String southUser = saveUser(persistence, south);
		String noGroupUser = saveUser(persistence, null);
		persistence.flush();
		Set<String> mine = Set.of(northUser, southUser, noGroupUser);

		String field = User.dataGroupPropertyName;
		assertEquals(Set.of(northUser), users(module, document, mine, criterion(field, "iContains", "north")));
		assertEquals(Set.of(northUser, southUser), users(module, document, mine, criterion(field, "iContains", "region")));
		assertEquals(Set.of(), users(module, document, mine, criterion(field, "iContains", "VD West")));
		assertEquals(Set.of(northUser), users(module, document, mine, criterion(field, "iStartsWith", "north")));
		assertEquals(Set.of(northUser), users(module, document, mine, criterion(field, "equals", "north")));
		// a user with no data group is not one whose data group matches
		assertEquals(Set.of(southUser, noGroupUser), users(module, document, mine, criterion(field, "iNotContains", "north")));
		assertEquals(Set.of(southUser, noGroupUser), users(module, document, mine, criterion(field, "iNotEqual", "north")));
		assertEquals(Set.of(southUser, noGroupUser), users(module, document, mine, criterion(field, "notEqual", "north")));
		assertEquals(mine, users(module, document, mine, criterion(field, "iNotContains", "VD West")));
	}

	/**
	 * No document has a variant domain on a number, so the number of one that has no domain is given one here: 1 is Low,
	 * 5 Lower middle and 10 High.
	 */
	@Test
	void aNumberFiltersByItsValuesDescriptions() throws Exception {
		Customer customer = CORE.getCustomer();
		Module module = customer.getModule(ListAttributes.MODULE_NAME);
		Persistence persistence = CORE.getPersistence();
		persistence.save(row("VD low", Integer.valueOf(1)));
		persistence.save(row("VD middle", Integer.valueOf(5)));
		persistence.save(row("VD high", Integer.valueOf(10)));
		persistence.save(row("VD none", null));
		persistence.flush();

		org.skyve.impl.metadata.model.document.field.Integer number = new org.skyve.impl.metadata.model.document.field.Integer();
		number.setName(NUMBER);
		number.setDomainType(DomainType.variant);
		DocumentImpl document = spy((DocumentImpl) module.getDocument(customer, ListAttributes.DOCUMENT_NAME));
		doReturn(number).when(document).getAttribute(NUMBER);
		doReturn(number).when(document).getPolymorphicAttribute(any(), eq(NUMBER));
		doReturn(List.of(new DomainValue("1", "Low"), new DomainValue("5", "Lower middle"), new DomainValue("10", "High")))
				.when(document)
				.getDomainValues(any(), eq(DomainType.variant), eq(number), any(), anyBoolean());

		assertEquals(Set.of("VD low", "VD middle"), rows(module, document, criterion(NUMBER, "iContains", "low")));
		assertEquals(Set.of("VD high"), rows(module, document, criterion(NUMBER, "iContains", "HIGH")));
		assertEquals(Set.of(), rows(module, document, criterion(NUMBER, "iContains", "zzz")));
		// the text is matched against the descriptions: never the numbers themselves
		assertEquals(Set.of(), rows(module, document, criterion(NUMBER, "iContains", "10")));
		assertEquals(Set.of("VD high"), rows(module, document, criterion(NUMBER, "equals", "high")));
		assertEquals(Set.of("VD high", "VD none"), rows(module, document, criterion(NUMBER, "iNotContains", "low")));
		assertEquals(Set.of("VD low", "VD middle", "VD none"), rows(module, document, criterion(NUMBER, "notEqual", "high")));
	}

	/** The user names, of the test's users, that the criterion keeps in the User document's default query. */
	private static @Nonnull Set<String> users(@Nonnull Module module,
												@Nonnull org.skyve.metadata.model.document.Document document,
												@Nonnull Set<String> mine,
												@Nonnull Map<String, Object> criterion)
	throws Exception {
		Map<String, Object> onlyMine = criterion(UserProxy.userNamePropertyName, "inSet", null, mine.toArray(new String[0]));
		return ListServletCriteria.fetch(module, document, null, UserProxy.userNamePropertyName, CompoundFilterOperator.and, List.of(onlyMine, criterion));
	}

	private static @Nonnull Set<String> rows(@Nonnull Module module,
												@Nonnull DocumentImpl document,
												@Nonnull Map<String, Object> criterion)
	throws Exception {
		return ListServletCriteria.fetch(module,
											document,
											"qListGridFixtureVueAttributes",
											TEXT,
											CompoundFilterOperator.and,
											List.of(criterion(TEXT, "iStartsWith", "VD "), criterion));
	}

	private static @Nonnull DataGroup dataGroup(@Nonnull String name) {
		DataGroup result = DataGroup.newInstance();
		result.setName(name);
		return result;
	}

	private static @Nonnull String saveUser(@Nonnull Persistence persistence, DataGroup dataGroup) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setDataGroup(dataGroup);
		UserExtension saved = persistence.save(user);
		return saved.getUserName();
	}

	private static @Nonnull ListAttributes row(@Nonnull String text, Integer number) {
		ListAttributes result = ListAttributes.newInstance();
		result.setText(text);
		result.setNormalInteger(number);
		return result;
	}
}
