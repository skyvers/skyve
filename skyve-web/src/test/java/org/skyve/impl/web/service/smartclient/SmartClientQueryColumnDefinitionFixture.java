package org.skyve.impl.web.service.smartclient;

import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.Objects;

import org.skyve.impl.metadata.controller.CustomisationsStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.AssociationImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.HorizontalAlignment;
import org.skyve.metadata.controller.Customisations;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;

/**
 * Builds a real {@link SmartClientQueryColumnDefinition} for a list column bound to one attribute of a
 * {@code sales.Contact} document, so a test asserts against the definition's own decisions (its filter operators,
 * its type) rather than stubbed ones. A constant domain or enumeration has the values A (Alpha) and B (Beta); the
 * document has no Bizlet.
 * <p>
 * The definition reads Skyve's customisations and provided repository singletons, and so does code that uses it
 * (such as the Vue list grid's column metadata reading constant domain values), so the test's code runs inside
 * {@link #withDefinition(Attribute, Use)} while they are set, and they are put back afterwards.
 */
@SuppressWarnings("boxing") // Mockito stubs of boolean accessors, as in SmartClientQueryColumnDefinitionTest
public final class SmartClientQueryColumnDefinitionFixture {
	/**
	 * What a test does with the definition, while the singletons it reads are set.
	 *
	 * @param <T> what the test takes from it
	 */
	@FunctionalInterface
	public interface Use<T> {
		/**
		 * @param definition the definition of the column bound to the attribute
		 * @param customer the customer the definition was built for
		 * @param document the document holding the attribute
		 * @return what the test takes from the definition
		 * @throws Exception if the test's code fails
		 */
		@Nonnull T apply(@Nonnull SmartClientQueryColumnDefinition definition,
							@Nonnull CustomerImpl customer,
							@Nonnull DocumentImpl document)
		throws Exception;
	}

	private SmartClientQueryColumnDefinitionFixture() {
		// static helpers only
	}

	/**
	 * An association (to DataGroup) or a number attribute with the given domain, for the cases SmartClient and the
	 * Vue list grid both check: a variant or dynamic domain on an attribute that isn't text.
	 *
	 * @param attributeType {@code association} or {@code integer}
	 * @param domainType the domain type to give it
	 * @return the attribute
	 */
	public static @Nonnull Attribute domainAttribute(@Nonnull String attributeType, @Nonnull DomainType domainType) {
		if ("association".equals(attributeType)) {
			AssociationImpl association = new AssociationImpl();
			association.setName("dataGroup");
			association.setDisplayName("Data Group");
			association.setDocumentName("DataGroup");
			association.setDomainType(domainType);
			return association;
		}
		if ("integer".equals(attributeType)) {
			org.skyve.impl.metadata.model.document.field.Integer number =
					new org.skyve.impl.metadata.model.document.field.Integer();
			number.setName("rank");
			number.setDisplayName("Rank");
			number.setDomainType(domainType);
			return number;
		}
		throw new IllegalArgumentException("No domain attribute of type " + attributeType);
	}

	/**
	 * Builds the definition of a filterable, sortable, editable desktop list column bound to the attribute and
	 * hands it to the test's code.
	 *
	 * @param <T> what the test takes from it
	 * @param attribute the attribute the column binds to (added to the fixture's document)
	 * @param use what the test does with the definition
	 * @return what {@code use} returns
	 * @throws Exception if building the definition or the test's code fails
	 */
	public static @Nonnull <T> T withDefinition(@Nonnull Attribute attribute, @Nonnull Use<T> use) throws Exception {
		User user = mock(User.class);
		CustomerImpl customer = spy(new CustomerImpl());
		Module module = mock(Module.class);
		DocumentImpl document = new DocumentImpl();
		document.setName("Contact");
		document.setOwningModuleName("sales");
		if (attribute instanceof Enumeration enumeration) {
			enumeration.setOwningDocument(document);
		}
		document.putAttribute(attribute);

		doReturn(module).when(customer).getModule("sales");
		when(module.getDocument(customer, "Contact")).thenReturn(document);
		doReturn(List.of(new DomainValue("A", "Alpha"), new DomainValue("B", "Beta")))
				.when(customer).getConstantDomainValues(null, "sales", "Contact", attribute);
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.getBizlet(customer, document, false)).thenReturn(null);
		when(repository.getBizlet(customer, document, true)).thenReturn(null);
		when(repository.getMetaDataBizlet(customer, document)).thenReturn(null);

		Customisations customisations = mock(Customisations.class);
		when(customisations.determineDefaultColumnTextAlignment("desktop", attribute.getAttributeType()))
				.thenReturn(HorizontalAlignment.left);
		when(customisations.determineDefaultColumnWidth("desktop", attribute.getAttributeType()))
				.thenReturn(Integer.valueOf(100));

		MetaDataQueryProjectedColumn column = mock(MetaDataQueryProjectedColumn.class);
		when(column.getBinding()).thenReturn(attribute.getName());
		when(column.getName()).thenReturn(attribute.getName());
		when(column.getLocalisedDisplayName()).thenReturn(null);
		when(column.getAlignment()).thenReturn(null);
		when(column.getPixelWidth()).thenReturn(null);
		when(column.isEscape()).thenReturn(true);
		when(column.isHidden()).thenReturn(false);
		when(column.getFormatterName()).thenReturn(null);
		when(column.getCustomFormatterName()).thenReturn(null);
		when(column.isFilterable()).thenReturn(true);
		when(column.isSortable()).thenReturn(true);
		when(column.isEditable()).thenReturn(true);

		Customisations previousCustomisations = CustomisationsStaticSingleton.get();
		boolean hadRepository = ProvidedRepositoryFactory.isConfigured();
		ProvidedRepository previousRepository = hadRepository ? ProvidedRepositoryFactory.get() : null;
		try {
			CustomisationsStaticSingleton.set(customisations);
			ProvidedRepositoryFactory.set(repository);
			SmartClientQueryColumnDefinition definition =
					new SmartClientQueryColumnDefinition(user, customer, module, document, column, false, "desktop");
			verify(customisations, never()).determineDefaultEditableColumnWidth("desktop", attribute.getAttributeType());
			return use.apply(definition, customer, document);
		}
		finally {
			CustomisationsStaticSingleton.set(previousCustomisations);
			if (hadRepository) {
				ProvidedRepositoryFactory.set(Objects.requireNonNull(previousRepository));
			}
			else {
				ProvidedRepositoryFactory.clear();
			}
		}
	}
}
