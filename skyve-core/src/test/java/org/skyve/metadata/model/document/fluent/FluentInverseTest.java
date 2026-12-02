package org.skyve.metadata.model.document.fluent;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.model.document.InverseMany;
import org.skyve.impl.metadata.model.document.InverseOne;

/**
 * Tests that the fluent inverse builders set the inverse's document and reference names each on its own.
 */
@SuppressWarnings("static-method")
class FluentInverseTest {
	@Test
	void inverseOneReferenceNameSetsTheReferenceNameAndKeepsTheDocumentName() {
		InverseOne inverse = new FluentInverseOne().documentName("Order").referenceName("customer").get();

		assertThat(inverse.getDocumentName(), is("Order"));
		assertThat(inverse.getReferenceName(), is("customer"));
	}

	@Test
	void inverseManyReferenceNameSetsTheReferenceNameAndKeepsTheDocumentName() {
		InverseMany inverse = new FluentInverseMany().documentName("Invoice").referenceName("customer").get();

		assertThat(inverse.getDocumentName(), is("Invoice"));
		assertThat(inverse.getReferenceName(), is("customer"));
	}

	@Test
	void inverseOneFromCopiesTheDocumentAndReferenceNames() {
		InverseOne source = new InverseOne();
		source.setDocumentName("Order");
		source.setReferenceName("customer");

		InverseOne inverse = new FluentInverseOne().from(source).get();

		assertThat(inverse.getDocumentName(), is("Order"));
		assertThat(inverse.getReferenceName(), is("customer"));
	}

	@Test
	void inverseManyFromCopiesTheDocumentAndReferenceNames() {
		InverseMany source = new InverseMany();
		source.setDocumentName("Invoice");
		source.setReferenceName("customer");

		InverseMany inverse = new FluentInverseMany().from(source).get();

		assertThat(inverse.getDocumentName(), is("Invoice"));
		assertThat(inverse.getReferenceName(), is("customer"));
	}
}
