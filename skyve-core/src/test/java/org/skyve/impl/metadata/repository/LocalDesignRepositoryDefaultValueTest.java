package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Integer;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;

import jakarta.annotation.Nonnull;

/**
 * {@code generateDomain}'s validation of an attribute's default value: the attribute each refusal names, and the check
 * the EL gate's warnings make of an enumeration default whose type is not generated yet.
 */
class LocalDesignRepositoryDefaultValueTest {
	/** The customer. */
	private final CustomerImpl customer = mock(CustomerImpl.class);
	/** The document's module. */
	private final Module module = mock(Module.class);

	/**
	 * Makes a document of one attribute, in a module the repository resolves.
	 *
	 * @param repository the repository
	 * @param field the attribute
	 * @return the document
	 */
	private @Nonnull Document document(@Nonnull LocalDesignRepository repository, @Nonnull Field field) {
		Document document = mock(Document.class);
		when(document.getOwningModuleName()).thenReturn("admin");
		when(document.getName()).thenReturn("Owner");
		when(document.getConditionNames()).thenReturn(Set.of());
		doReturn(List.of(field)).when(document).getAttributes();
		when(document.getUniqueConstraints()).thenReturn(List.of());
		when(module.getName()).thenReturn("admin");
		when(customer.getName()).thenReturn("testCustomer");
		doReturn(module).when(repository).getModule(customer, "admin");
		return document;
	}

	/**
	 * A text default whose expression does not validate names the attribute.
	 */
	@Test
	void anInvalidTextDefaultNamesTheAttribute() {
		LocalDesignRepository repository = spy(new LocalDesignRepository());
		Text text = new Text();
		text.setName("label");
		text.setDefaultValue("Named {el:bean.}");
		Document document = document(repository, text);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repository.validateDocumentForGenerateDomain(customer, document));
		assertTrue(e.getMessage().contains(" is not a valid expression for attribute admin.Owner.label: "), e.getMessage());
	}

	/**
	 * A typed default whose expression does not validate names the attribute.
	 */
	@Test
	void anInvalidTypedDefaultExpressionNamesTheAttribute() {
		LocalDesignRepository repository = spy(new LocalDesignRepository());
		Integer count = new Integer();
		count.setName("count");
		count.setDefaultValue("{el:bean.}");
		Document document = document(repository, count);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repository.validateDocumentForGenerateDomain(customer, document));
		assertTrue(e.getMessage().contains(" is not a valid expression for attribute admin.Owner.count: "), e.getMessage());
	}

	/**
	 * A typed default that is no value of its type names the attribute.
	 */
	@Test
	void aTypedDefaultOfAnotherTypeNamesTheAttribute() {
		LocalDesignRepository repository = spy(new LocalDesignRepository());
		Integer count = new Integer();
		count.setName("count");
		count.setDefaultValue("many");
		Document document = document(repository, count);

		MetaDataException e = assertThrows(MetaDataException.class, () -> repository.validateDocumentForGenerateDomain(customer, document));
		assertTrue(e.getMessage().contains(" for attribute admin.Owner.count is not coercible to type "), e.getMessage());
	}

	/**
	 * An enumeration default expression, before the enumeration is generated, validates with no type, and the EL gate's
	 * warnings check it with no target.
	 */
	@Test
	void anUngeneratedEnumerationDefaultIsCheckedWithNoTarget() {
		LocalDesignRepository repository = spy(new LocalDesignRepository());
		Enumeration status = mock(Enumeration.class);
		when(status.getName()).thenReturn("status");
		when(status.getDefaultValue()).thenReturn("{el:'open'}");
		when(status.getImplementingType()).thenThrow(new MetaDataException("not generated"));
		Document document = document(repository, status);
		List<GateContext> contexts = new ArrayList<>();
		ExpressionGate gate = new ExpressionGate() {
			@Override
			public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
				contexts.add(context);
				return GateResult.accept(GateType.UNKNOWN);
			}

			@Override
			public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
				return List.of();
			}

			@Override
			public @Nonnull Set<String> functions() {
				return Set.of();
			}
		};
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("testCustomer", gate);
		warnings.start();
		try {
			repository.validateDocumentForGenerateDomain(customer, document);
		}
		finally {
			warnings.stop();
		}

		assertAll(() -> assertEquals(1, contexts.size(), "checked once"),
					() -> assertNull(contexts.get(0).target(), "no target"),
					() -> assertEquals(List.of("EL gate warnings in customer testCustomer: none in 1 metadata expressions checked"),
										warnings.lines(),
										"checked, with no warning"));
	}
}
