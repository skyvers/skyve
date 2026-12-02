package org.skyve.metadata.model.document.fluent;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.InverseMany;
import org.skyve.impl.metadata.model.document.InverseOne;

/**
 * Tests that the fluent inverse builders set the inverse's document and reference names independently.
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

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void documentFromCopiesTheNamesOfItsInverses() {
		InverseOne order = new InverseOne();
		order.setName("order");
		order.setDocumentName("Order");
		order.setReferenceName("customer");
		InverseMany invoices = new InverseMany();
		invoices.setName("invoices");
		invoices.setDocumentName("Invoice");
		invoices.setReferenceName("billedTo");
		DocumentImpl document = new DocumentImpl();
		document.setName("Customer");
		document.putAttribute(order);
		document.putAttribute(invoices);

		FluentDocument fluent = new FluentDocument().from(document);
		InverseOne copiedOrder = fluent.findInverseOne("order").get();
		InverseMany copiedInvoices = fluent.findInverseMany("invoices").get();

		assertThat(copiedOrder.getDocumentName(), is("Order"));
		assertThat(copiedOrder.getReferenceName(), is("customer"));
		assertThat(copiedInvoices.getDocumentName(), is("Invoice"));
		assertThat(copiedInvoices.getReferenceName(), is("billedTo"));
	}
}
