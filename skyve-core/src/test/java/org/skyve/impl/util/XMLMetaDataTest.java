package org.skyve.impl.util;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.notNullValue;
import static org.hamcrest.CoreMatchers.nullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.io.IOException;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.dom4j.DocumentHelper;
import org.dom4j.Element;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.domain.types.converters.Format.TextCase;
import org.skyve.impl.metadata.OrderingImpl;
import org.skyve.impl.metadata.model.document.AssociationImpl;
import org.skyve.impl.metadata.model.document.CollectionImpl;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Field.GeneratedType;
import org.skyve.impl.metadata.model.document.field.LongInteger;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.model.document.field.TextFormat;
import org.skyve.impl.metadata.model.document.field.validator.IntegerValidator;
import org.skyve.impl.metadata.model.document.field.validator.LongValidator;
import org.skyve.impl.metadata.model.document.field.validator.TextValidator;
import org.skyve.impl.metadata.model.document.field.validator.TextValidator.ValidatorType;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerFeatureRoleMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerMetaData;
import org.skyve.impl.metadata.repository.customer.HTMLResourcesMetaData;
import org.skyve.impl.metadata.repository.document.BizKey;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.repository.document.ParentDocument;
import org.skyve.impl.metadata.repository.module.CalendarItemMetaData;
import org.skyve.impl.metadata.repository.module.EditItemMetaData;
import org.skyve.impl.metadata.repository.module.GrantedTo;
import org.skyve.impl.metadata.repository.module.ListItemMetaData;
import org.skyve.impl.metadata.repository.module.MenuMetaData;
import org.skyve.impl.metadata.repository.module.ModuleDocumentMetaData;
import org.skyve.impl.metadata.repository.module.ModuleMetaData;
import org.skyve.impl.metadata.repository.router.Direct;
import org.skyve.impl.metadata.repository.router.Direct.DirectMatch;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.metadata.view.container.VBox;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormColumn;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.widget.bound.input.TextArea;
import org.skyve.metadata.ConverterName;
import org.skyve.impl.metadata.view.component.Component;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.fluent.FluentButton;
import org.skyve.metadata.view.fluent.FluentListGrid;
import org.skyve.metadata.view.fluent.FluentView;
import org.skyve.web.UserAgentType;

/**
 * This test depends on the schemas being up to date from skyve-war/src/main/java/schemas into skyve-core/src/test/resources/schemas.
 */
@SuppressWarnings({"static-method", "java:S3011"})
class XMLMetaDataTest {
	@Test
	void testMarshalDocumentAndModuleUseConsistentAttributeOrder() {
		DocumentMetaData document = createDocument();
		Text field = createTextAttribute();
		field.setRequired(true);
		field.setPersistent(false);
		document.getAttributes().add(field);
		String documentXml = XMLMetaData.marshalDocument(document, false);
		assertTrue(documentXml.contains("<text name=\"att1\" required=\"true\" persistent=\"false\""));

		ModuleMetaData module = createModule();
		MenuMetaData menu = new MenuMetaData();
		EditItemMetaData edit = new EditItemMetaData();
		edit.setName("Edit document");
		edit.setDocumentName("TestDocument");
		menu.getActions().add(edit);
		ListItemMetaData list = new ListItemMetaData();
		list.setName("List documents");
		list.setDocumentName("TestDocument");
		list.setQueryName("qTestDocuments");
		menu.getActions().add(list);
		module.setMenu(menu);
		String moduleXml = XMLMetaData.marshalModule(module, false);
		assertTrue(moduleXml.contains("<edit name=\"Edit document\" document=\"TestDocument\""));
		assertTrue(moduleXml.contains("<list name=\"List documents\" document=\"TestDocument\" query=\"qTestDocuments\""));
	}

	@Test
	void testMarshalViewUsesPreferredAttributeOrder() {
		String input = "<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'>"
				+ "<form borderTitle='Details' border='true' responsiveWidth='12'>"
				+ "<column percentageWidth='100' responsiveWidth='12'/>"
				+ "<row><item showLabel='false' required='true'>"
				+ "<lookupDescription disableEdit='true' model='OwnerLookup' descriptionBinding='description' disabled='true' binding='owner'/>"
				+ "</item></row></form></view>";
		String xml = XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(input), false, false);

		assertTrue(xml.contains("<view name=\"edit\" title=\"Test\" xmlns="));
		assertTrue(xml.contains("<form border=\"true\" borderTitle=\"Details\" responsiveWidth=\"12\">"));
		assertTrue(xml.contains("<column responsiveWidth=\"12\" percentageWidth=\"100\"/>"));
		assertTrue(xml.contains("<item required=\"true\" showLabel=\"false\">"));
		assertTrue(xml.contains("<lookupDescription binding=\"owner\" descriptionBinding=\"description\" model=\"OwnerLookup\" disableEdit=\"true\" disabled=\"true\"/>"));
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
	}

	/**
	 * A view that uses the positive attribute of every condition pair, with condition names and inline expressions.
	 */
	private static final String POSITIVE_CONDITIONS_VIEW = "<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'>"
			+ "<vbox visible='v02'>"
			+ "<hbox visible='{el:bean.flag}'>"
			+ "<form visible='v03' enabled='e03'><column/><row>"
			+ "<item><textField binding='t1' visible='v04' enabled='{role:admin.BasicUser}'>"
			+ "<onChangedHandlers><setDisabled binding='t2' enabled='e05'/><setInvisible binding='t2' visible='v05'/></onChangedHandlers>"
			+ "</textField></item>"
			+ "<item><lookupDescription binding='l1' descriptionBinding='bizKey' enablePick='p06' enableEdit='e06' enableAdd='a06' enableClear='c06'/></item>"
			+ "<item><spacer visible='v07'/></item>"
			+ "<item><label value='x' visible='v08'/></item>"
			+ "<item><blurb visible='v09'>text</blurb></item>"
			+ "<item><link value='x' visible='v10'><actionReference action='A'/></link></item>"
			+ "<item><staticImage relativeFile='a.png' visible='v11'/></item>"
			+ "<item><progressBar binding='p1' visible='v13'/></item>"
			+ "<item><zoomIn binding='z1' visible='v14' enabled='e14'/></item>"
			+ "<item><dialogButton displayName='d' dialogName='edit' visible='v15' enabled='e15'/></item>"
			+ "</row></form>"
			+ "</hbox>"
			+ "<tabPane visible='v16' enabled='e16'><tab title='t' visible='v17' enabled='e17'><spacer/></tab></tabPane>"
			+ "<dataGrid binding='d1' visible='v18' enabled='e18' enableAdd='a18' enableZoom='z18' enableEdit='d18' enableRemove='r18'><boundColumn binding='x'/></dataGrid>"
			+ "<dataRepeater binding='d2' visible='v19'><boundColumn binding='x'/></dataRepeater>"
			+ "<listGrid continueConversation='true' query='q' visible='v20' enabled='e20' enableAdd='a20' enableZoom='z20' enableEdit='d20' enableRemove='r20'/>"
			+ "<listRepeater query='q' visible='v21'/>"
			+ "<treeGrid continueConversation='true' query='q' rootIdBinding='bizId' visible='v22'/>"
			+ "<dynamicImage name='img' visible='v12'/>"
			+ "<chart type='line' modelName='M' visible='v23'/>"
			+ "<map modelName='M' visible='v24'/>"
			+ "<component name='c' visible='v25'/>"
			+ "</vbox>"
			+ "<sidebar visible='v01' floatingPixelWidthBreakpoint='1024' pixelWidth='300'><spacer/></sidebar>"
			+ "<actions><save visible='v26' enabled='e26'/><action className='X' displayName='x' visible='{el:bean.flag and bean.text eq &apos;a&apos;}' enabled='e27'/></actions>"
			+ "</view>";

	@Test
	void testMarshalViewKeepsEachPositiveConditionAttributeAsAuthored() {
		String xml = XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(POSITIVE_CONDITIONS_VIEW), false, false);

		// every authored attribute is written back with its value
		Matcher authored = Pattern.compile(" ((?:visible|enabled|enable[A-Z][a-z]+)='[^']*')").matcher(POSITIVE_CONDITIONS_VIEW);
		int count = 0;
		while (authored.find()) {
			// the marshaller double quotes attribute values, leaving an apostrophe within one as it is
			String attribute = authored.group(1).replace('\'', '"').replace("&apos;", "'");
			assertTrue(xml.contains(' ' + attribute), attribute + " missing from " + xml);
			count++;
		}
		assertEquals(50, count);

		// nothing is rewritten into the opposite attribute, for names or expressions
		assertFalse(xml.contains("invisible="));
		assertFalse(xml.contains("disabled="));
		assertFalse(Pattern.compile(" disable[A-Z][a-z]+=").matcher(xml).find());
		assertFalse(xml.contains("\"not"));
	}

	@Test
	void testMarshalViewKeepsEachNegativeConditionAttributeAsAuthored() {
		String input = POSITIVE_CONDITIONS_VIEW.replace(" visible=", " invisible=")
												.replace(" enabled=", " disabled=")
												.replace(" enable", " disable");
		String xml = XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(input), false, false);

		assertFalse(Pattern.compile(" (visible|enabled|enable[A-Z][a-z]+)=").matcher(xml).find());
		assertEquals(27, xml.split(" invisible=", -1).length - 1);
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
	}

	@Test
	void testUnmarshalViewDerivesTheOppositeSenseOfAnInlineCondition() {
		ViewMetaData view = XMLMetaData.unmarshalViewString("<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'>"
																+ "<vbox visible='{el:bean.flag}'/></view>");
		VBox vbox = (VBox) view.getContained().get(0);
		assertEquals("{el:bean.flag}", vbox.getXmlVisibleCondition());
		assertEquals("not{el:bean.flag}", vbox.getInvisibleCondition());
	}

	@Test
	void testMarshalDocumentScalarAttribute() {
		// setup the test data
		DocumentMetaData document = createDocument();
		Field field = createAttribute();

		document.getAttributes().add(field);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
	}

	@Test
	void testMarshalDocumentDeclaresCommonNamespaceOnlyOnRoot() throws Exception {
		DocumentMetaData document = createDocument();
		Field field = createAttribute();
		field.getProperties().put("first", "one");
		field.getProperties().put("second", "two");
		document.getAttributes().add(field);

		String xml = XMLMetaData.marshalDocument(document, false);
		Element root = DocumentHelper.parseText(xml).getRootElement();
		assertEquals(XMLMetaData.DOCUMENT_NAMESPACE, root.getNamespaceURI());
		assertEquals("", root.getNamespacePrefix());
		assertEquals(XMLMetaData.COMMON_NAMESPACE, root.getNamespaceForPrefix("c").getURI());
		Element properties = root.element("attributes").elements().get(0).element("properties");
		assertEquals(2, properties.elements().size());
		for (Element property : properties.elements()) {
			assertEquals("c", property.getNamespacePrefix());
			assertEquals(XMLMetaData.COMMON_NAMESPACE, property.getNamespaceURI());
		}
		assertEquals(xml.indexOf("xmlns:c="), xml.lastIndexOf("xmlns:c="));
		DocumentMetaData restored = XMLMetaData.unmarshalDocumentString(xml);
		assertEquals(field.getProperties(), restored.getAttributes().get(0).getProperties());
		assertEquals(xml, XMLMetaData.marshalDocument(restored, false));
	}

	@Test
	void testMarshalCollectionOmitsEmptyOrderingAndPreservesRules() {
		DocumentMetaData document = createDocument();
		CollectionImpl collection = createCollection();
		collection.setType(CollectionType.aggregation);
		collection.setMinCardinality(0);
		document.getAttributes().add(collection);

		String xml = XMLMetaData.marshalDocument(document, false);
		assertFalse(xml.contains("<ordering"));
		CollectionImpl restored = (CollectionImpl) XMLMetaData.unmarshalDocumentString(xml).getAttributes().get(0);
		assertTrue(restored.getOrdering().isEmpty());

		collection.getOrdering().add(new OrderingImpl("name", SortDirection.ascending));
		collection.getOrdering().add(new OrderingImpl("createdDate", SortDirection.descending));
		xml = XMLMetaData.marshalDocument(document, false);
		restored = (CollectionImpl) XMLMetaData.unmarshalDocumentString(xml).getAttributes().get(0);
		assertEquals(2, restored.getOrdering().size());
		assertEquals("name", restored.getOrdering().get(0).getBy());
		assertEquals(SortDirection.ascending, restored.getOrdering().get(0).getSort());
		assertEquals("createdDate", restored.getOrdering().get(1).getBy());
		assertEquals(SortDirection.descending, restored.getOrdering().get(1).getSort());
	}

	@Test
	void testUnmarshalCollectionOrderingBindsByThroughItsSetter() {
		DocumentMetaData document = createDocument();
		CollectionImpl collection = createCollection();
		collection.setType(CollectionType.aggregation);
		collection.setMinCardinality(0);
		collection.getOrdering().add(new OrderingImpl("name", SortDirection.ascending));
		document.getAttributes().add(collection);
		String xml = XMLMetaData.marshalDocument(document, false);
		assertTrue(xml.contains(" by=\"name\""), xml);

		// a padded value is trimmed
		CollectionImpl restored = (CollectionImpl) XMLMetaData.unmarshalDocumentString(xml.replace(" by=\"name\"", " by=\"  name  \"")).getAttributes().get(0);
		assertEquals("name", restored.getOrdering().get(0).getBy());

		// a blank value is null
		restored = (CollectionImpl) XMLMetaData.unmarshalDocumentString(xml.replace(" by=\"name\"", " by=\"  \"")).getAttributes().get(0);
		assertThat(restored.getOrdering().get(0).getBy(), is(nullValue()));
		assertEquals(SortDirection.ascending, restored.getOrdering().get(0).getSort());
	}

	@Test
	void testMarshalDocumentIntegerAttributeValidator() {
		// setup the test data
		DocumentMetaData document = createDocument();
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		IntegerValidator v = new IntegerValidator();
		v.setXmlMin("0");
		v.setXmlMax("10");
		v.setValidationMessage("Value must be between 0 and 10");

		field.setValidator(v);

		document.getAttributes().add(field);

		document.convert("Test Document");
		
		assertEquals(0, v.getMin());
		assertEquals(10, v.getMax());

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<validator min=\"0\" max=\"10\" validationMessage=\"Value must be between 0 and 10\"/>"));
	}

	@Test
	void testMarshalDocumentLongIntegerAttributeValidator() {
		// setup the test data
		DocumentMetaData document = createDocument();
		LongInteger field = createLongIntegerAttribute();
		LongValidator v = new LongValidator();
		v.setXmlMax("10");
		v.setXmlMin("0");

		field.setValidator(v);

		document.getAttributes().add(field);

		document.convert("TestMetaData");

		assertEquals(0L, v.getMin());
		assertEquals(10L, v.getMax());

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<validator min=\"0\" max=\"10\"/>"));
	}

	@Test
	void testMarshalDocumentDateAttributeConverter() {
		// setup the test data
		DocumentMetaData document = createDocument();
		org.skyve.impl.metadata.model.document.field.Date field = createDateAttribute();

		field.setConverterName(ConverterName.DD_MM_YYYY);

		document.getAttributes().add(field);

		document.convert("TestDocument");
		
		assertThat(field.getConverter(), is(notNullValue()));

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<converterName>DD_MM_YYYY</converterName>"));
	}

	@Test
	void testMarshalDocumentTextAttributeFormatCase() {
		// setup the test data
		DocumentMetaData document = createDocument();
		Text field = createTextAttribute();
		TextFormat f = new TextFormat();
		f.setCase(TextCase.capital);

		field.setFormat(f);

		document.getAttributes().add(field);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<format case=\"capital\"/>"));
	}

	@Test
	void testMarshalDocumentTextAttributeFormatMask() {
		// setup the test data
		DocumentMetaData document = createDocument();
		Text field = createTextAttribute();
		TextFormat f = new TextFormat();
		f.setMask("AAA");

		field.setFormat(f);

		document.getAttributes().add(field);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<format mask=\"AAA\"/>"));
	}

	@Test
	void testMarshalDocumentTextAttributeRegularExpressionValidator() {
		// setup the test data
		DocumentMetaData document = createDocument();
		Text field = createTextAttribute();
		TextValidator v = new TextValidator();
		v.setRegularExpression("\\d");

		field.setValidator(v);

		document.getAttributes().add(field);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<validator regularExpression=\"\\d\"/>"));
	}

	@Test
	void testMarshalDocumentTextAttributeTypeValidator() {
		// setup the test data
		DocumentMetaData document = createDocument();
		Text field = createTextAttribute();
		TextValidator v = new TextValidator();
		v.setType(ValidatorType.creditCard);

		field.setValidator(v);

		document.getAttributes().add(field);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<validator type=\"creditCard\" regularExpression=\"^\\d{15,16}$\"/>"));
	}

	@Test
	void testMarshalDocumentTextAttributeValidationMessageValidator() {
		// setup the test data
		DocumentMetaData document = createDocument();
		Text field = createTextAttribute();
		TextValidator v = new TextValidator();
		v.setValidationMessage("This is required");

		field.setValidator(v);

		document.getAttributes().add(field);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("<displayName>Attribute 1</displayName>"));
		assertTrue(result.contains("<validator validationMessage=\"This is required\"/>"));
	}

	@Test
	void testMarshalDocumentAggregatedAssociation() {
		// setup the test data
		DocumentMetaData document = createDocument();
		AssociationImpl association = createAssociation();

		document.getAttributes().add(association);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("type=\"aggregation\""));
		assertTrue(result.contains("<displayName>Association 1</displayName>"));
	}

	@Test
	void testMarshalDocumentComposedAssociation() {
		// setup the test data
		DocumentMetaData document = createDocument();

		AssociationImpl association = createAssociation();
		association.setType(AssociationType.composition);

		document.getAttributes().add(association);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertTrue(result.contains("type=\"composition\""));
		assertTrue(result.contains("<displayName>Association 1</displayName>"));
	}

	@Test
	void testMarshalDocumentChildCollection() {
		// setup the test data
		DocumentMetaData document = new DocumentMetaData();
		document.setName("Test");

		CollectionImpl collection = createCollection();
		collection.setType(CollectionType.child);

		document.getAttributes().add(collection);

		// validate the test data
		assertEquals(1, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"Test\""));
		assertTrue(result.contains("type=\"child\""));
		assertTrue(result.contains("<displayName>Collection 1</displayName>"));
	}

	@Test
	void testMarshalDocumentParentDocument() {
		// setup the test data
		DocumentMetaData document = new DocumentMetaData();
		document.setName("Test");

		ParentDocument parent = new ParentDocument();
		parent.setParentDocumentName("Parent");

		document.setParentDocument(parent);

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"Test\""));
		assertTrue(result.contains("<parentDocument>Parent</parentDocument>"));
	}

	@Test
	void testMarshalDocumentRemovesEmptyChildElements() {
		// setup the test data
		DocumentMetaData document = createDocument();
		Field field = createAttribute();

		document.getAttributes().add(field);
		document.getAttributes().add(createAssociation());

		// validate the test data
		assertEquals(2, document.getAttributes().size());

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"TestDocument\""));
		assertFalse(result.contains("conditions"), "XML should not contain 'conditions'");
		assertFalse(result.contains("implements"), "XML should not contain 'implements'");
		assertFalse(result.contains("uniqueConstraints"), "XML should not contain 'uniqueConstraints'");
	}

	@Test
	void testMarshalDocumentRemovesDefaultAttributeAndElements() {
		// setup the test data
		DocumentMetaData document = new DocumentMetaData();
		document.setName("Test");

		Field field = createAttribute();

		document.getAttributes().add(field);

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"Test\""));

		// transient element should have been removed as it is the default value of false
		assertFalse(result.contains("<transient>"));

		Pattern p1 = Pattern.compile("<boolean.*persistent");
		Matcher m1 = p1.matcher(result);

		Pattern p2 = Pattern.compile("<boolean.*deprecated");
		Matcher m2 = p2.matcher(result);

		Pattern p3 = Pattern.compile("<boolean.*required");
		Matcher m3 = p3.matcher(result);

		assertFalse(m1.find(), "The persistent attribute should not be present");
		assertFalse(m2.find(), "The deprecated attribute should not be present");
		assertFalse(m3.find(), "The required attribute should not be present");
	}

	@Test
	void testMarshalDocumentKeepsNonDefaultAttributeAndElements() {
		// setup the test data
		DocumentMetaData document = new DocumentMetaData();
		document.setName("Test");

		Field field = createAttribute();
		field.setRequired(true);
		field.setPersistent(false);
		field.setDeprecated(true);
		field.setTransient(true);

		document.getAttributes().add(field);

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"Test\""));

		// transient element should not have been removed as it is not the default value of false
		assertTrue(result.contains("<transient>true</transient>"));

		Pattern p1 = Pattern.compile("<boolean.*persistent");
		Matcher m1 = p1.matcher(result);

		Pattern p2 = Pattern.compile("<boolean.*deprecated");
		Matcher m2 = p2.matcher(result);

		Pattern p3 = Pattern.compile("<boolean.*required");
		Matcher m3 = p3.matcher(result);

		assertTrue(m1.find(), "The persistent attribute should be present");
		assertTrue(m2.find(), "The deprecated attribute should be present");
		assertTrue(m3.find(), "The required attribute should be present");
	}

	@Test
	void testMarshalViewListGrid() {
		// setup the test data
		FluentView v = new FluentView().title("Test").name(ViewType.edit.toString());
		v.addListGrid(new FluentListGrid().queryName("qQuery"));
		ViewMetaData view = v.get();

		// call the method under test
		String result = XMLMetaData.marshalView(view, false, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"edit\""));
		assertFalse(result.contains("onEditedHandlers"));
		assertFalse(result.contains("onDeletedHandlers"));
		assertFalse(result.contains("onSelectedHandlers"));
		assertFalse(result.contains("newParameters"));
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void testMarshalTextAreaRemovesEmptyHandlersAndPreservesActions() {
		ViewMetaData view = new FluentView().title("Test").name(ViewType.edit.toString()).get();
		TextArea textArea = new TextArea();
		textArea.setBinding("notes");
		FormItem item = new FormItem();
		item.setWidget(textArea);
		FormRow row = new FormRow();
		row.getItems().add(item);
		Form form = new Form();
		form.getColumns().add(new FormColumn());
		form.getRows().add(row);
		view.getContained().add(form);

		String xml = XMLMetaData.marshalView(view, false, false);
		assertFalse(xml.contains("onFocusHandlers"));
		assertFalse(xml.contains("onBlurHandlers"));
		assertFalse(xml.contains("onChangedHandlers"));

		textArea.getFocusActions().add(new RerenderEventAction());
		textArea.getBlurActions().add(new RerenderEventAction());
		textArea.getChangedActions().add(new RerenderEventAction());
		xml = XMLMetaData.marshalView(view, false, false);
		assertTrue(xml.contains("onFocusHandlers"));
		assertTrue(xml.contains("onBlurHandlers"));
		assertTrue(xml.contains("onChangedHandlers"));
		ViewMetaData restored = XMLMetaData.unmarshalViewString(xml);
		Form restoredForm = (Form) restored.getContained().get(0);
		TextArea restoredTextArea = (TextArea) restoredForm.getRows().get(0).getItems().get(0).getWidget();
		assertEquals(1, restoredTextArea.getFocusActions().size());
		assertEquals(1, restoredTextArea.getBlurActions().size());
		assertEquals(1, restoredTextArea.getChangedActions().size());
	}

	private static final String COMPONENT_MAPPINGS_VIEW = "<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'>"
			+ "<component name='_shared' binding='contact'>"
			+ "<actions>"
			+ "<action fromComponent='Check' mappedTo='Verify'/>"
			+ "<action fromComponent='New' mappedTo='New'/>"
			+ "</actions>"
			+ "<conditions>"
			+ "<condition fromComponent='editable' mappedTo='canEditContact'/>"
			+ "<condition fromComponent=\"{el:bean.status eq 'open' and bean.count lt 3}\" mappedTo='{el:bean.unlocked}'/>"
			+ "</conditions>"
			+ "</component>"
			+ "<actions><save/></actions>"
			+ "</view>";

	private static Component onlyComponent(ViewMetaData view) {
		return (Component) view.getContained().get(0);
	}

	@Test
	void testUnmarshalViewReadsComponentActionAndConditionMappings() {
		Component component = onlyComponent(XMLMetaData.unmarshalViewString(COMPONENT_MAPPINGS_VIEW));
		assertEquals(2, component.getActions().size());
		assertEquals("Check", component.getActions().get(0).getFromComponent());
		assertEquals("Verify", component.getActions().get(0).getMappedTo());
		assertEquals("New", component.getActions().get(1).getFromComponent());
		assertEquals(2, component.getConditions().size());
		assertEquals("editable", component.getConditions().get(0).getFromComponent());
		assertEquals("canEditContact", component.getConditions().get(0).getMappedTo());
		assertEquals("{el:bean.status eq 'open' and bean.count lt 3}", component.getConditions().get(1).getFromComponent());
		assertEquals("{el:bean.unlocked}", component.getConditions().get(1).getMappedTo());
	}

	@Test
	void testMarshalViewRoundTripsComponentActionAndConditionMappings() {
		String xml = XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(COMPONENT_MAPPINGS_VIEW), false, false);
		assertTrue(xml.contains("<action fromComponent=\"Check\" mappedTo=\"Verify\"/>"), xml);
		assertTrue(xml.contains("<condition fromComponent=\"editable\" mappedTo=\"canEditContact\"/>"), xml);
		assertTrue(xml.contains("<condition fromComponent=\"{el:bean.status eq 'open' and bean.count lt 3}\" mappedTo=\"{el:bean.unlocked}\"/>"), xml);
		// the action mappings come before the condition mappings, within the component
		int component = xml.indexOf("<component");
		int actions = xml.indexOf("<actions>", component);
		int conditions = xml.indexOf("<conditions>", component);
		int componentEnd = xml.indexOf("</component>");
		assertTrue((component < actions) && (actions < conditions) && (conditions < componentEnd), xml);
		assertFalse(xml.contains("names"), xml);
		// stable
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));

		Component component2 = onlyComponent(XMLMetaData.unmarshalViewString(xml));
		assertEquals(2, component2.getActions().size());
		assertEquals(2, component2.getConditions().size());
	}

	@Test
	void testMarshalViewOmitsEmptyComponentMappingsButKeepsTheViewsActions() {
		ViewMetaData view = XMLMetaData.unmarshalViewString("<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'>"
				+ "<component name='_shared'/>"
				+ "<actions/>"
				+ "</view>");
		assertTrue(onlyComponent(view).getActions().isEmpty());
		assertTrue(onlyComponent(view).getConditions().isEmpty());
		String xml = XMLMetaData.marshalView(view, false, false);
		assertTrue(xml.contains("<component name=\"_shared\"/>"), xml);
		assertFalse(xml.contains("conditions"), xml);
		// the only actions element left is the view's own
		assertEquals(xml.indexOf("<actions"), xml.lastIndexOf("<actions"), xml);
		assertTrue(xml.indexOf("<actions") > xml.indexOf("<component"), xml);
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
	}

	@Test
	void testMarshalViewKeepsOneKindOfComponentMappingWithoutTheOther() {
		ViewMetaData view = XMLMetaData.unmarshalViewString("<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'>"
				+ "<component name='_shared'>"
				+ "<conditions><condition fromComponent='{flag}' mappedTo='notLocked'/></conditions>"
				+ "</component>"
				+ "</view>");
		assertTrue(onlyComponent(view).getActions().isEmpty());
		String xml = XMLMetaData.marshalView(view, false, false);
		assertTrue(xml.contains("<condition fromComponent=\"{flag}\" mappedTo=\"notLocked\"/>"), xml);
		assertFalse(xml.contains("<actions"), xml);
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
	}

	@Test
	void testUnmarshalViewRejectsTheRemovedComponentNamesElement() {
		String xml = "<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'>"
				+ "<component name='_shared'>"
				+ "<names><name fromComponent='Check' mappedTo='Verify'/></names>"
				+ "</component>"
				+ "</view>";
		assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalViewString(xml));
	}

	@Test
	void testUnmarshalViewRejectsAComponentMappingWithoutBothSides() {
		String prefix = "<view xmlns='" + XMLMetaData.VIEW_NAMESPACE + "' title='Test' name='edit'><component name='_shared'>";
		String suffix = "</component></view>";
		assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalViewString(prefix + "<conditions><condition fromComponent='a'/></conditions>" + suffix));
		assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalViewString(prefix + "<actions><action mappedTo='a'/></actions>" + suffix));
		// and the mappings have to be in the declared order
		assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalViewString(prefix
				+ "<conditions><condition fromComponent='a' mappedTo='b'/></conditions>"
				+ "<actions><action fromComponent='a' mappedTo='b'/></actions>" + suffix));
	}

	@Test
	void testMarshalViewFormatsAfterCleanupAndPreservesText() {
		String text = "first line\n\n\tsecond line";
		ViewMetaData view = XMLMetaData.unmarshalViewString(
				"<view xmlns=\"http://www.skyve.org/xml/view\" name=\"edit\" title=\"Test\">"
				+ "<blurb><![CDATA[" + text + "]]></blurb></view>");
		String propertyText = "  preserve leading and trailing whitespace  ";
		view.getProperties().put("formatting", propertyText);
		String xml = XMLMetaData.marshalView(view, false, false);
		assertTrue(xml.contains(propertyText));
		assertTrue(xml.contains("\n\t<blurb>"));
		assertTrue(xml.contains(text));
		assertFalse(xml.contains("newParameters"));
		String structuralXml = xml.replace(text, "content");
		assertTrue(structuralXml.lines().noneMatch(String::isBlank), xml);
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
	}

	@Test
	void testCdataIsOmittedOnlyWhenTextNeedsNoMarkupEscaping() throws Exception {
		for (String text : new String[] { "Created date", "first line\n\n\tsecond line", "5 > 3", "He said \"hello\"",
				"<b>Important</b>", "Research & development", "x < 10 && y > 5", "<b>First</b>\n\n\tsecond line" }) {
			ViewMetaData view = XMLMetaData.unmarshalViewString(
					"<view xmlns='http://www.skyve.org/xml/view' name='edit' title='Test'>"
					+ "<blurb><![CDATA[" + text + "]]></blurb></view>");
			String xml = XMLMetaData.marshalView(view, false, false);
			boolean needsCdata = text.contains("<") || text.contains("&");
			assertEquals(Boolean.valueOf(needsCdata), Boolean.valueOf(xml.contains("<![CDATA[")), text);
			String actual = DocumentHelper.parseText(xml).getRootElement().element("blurb").getText();
			assertEquals(text, needsCdata ? actual.trim() : actual);
			if (needsCdata) {
				assertTrue(xml.contains("<blurb>\n\t\t<![CDATA[\n\t\t\t" + text + "\n\t\t]]>\n\t</blurb>"));
			}
			assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
		}
	}

	@Test
	void testMarshalViewKeepsFluentPropertyOrder() {
		FluentView v = new FluentView().name("edit").title("Test").putProperty("z", "1").putProperty("a", "2");
		v.addButton(new FluentButton().actionName("Save").putProperty("y", "1").putProperty("b", "2"));

		String xml = XMLMetaData.marshalView(v.get(), false, false);

		int first = xml.indexOf("key=\"y\"");
		assertTrue((first >= 0) && (first < xml.indexOf("key=\"b\"")));
		first = xml.indexOf("key=\"z\"");
		assertTrue((first >= 0) && (first < xml.indexOf("key=\"a\"")));
		ViewMetaData roundTripped = XMLMetaData.unmarshalViewString(xml);
		assertEquals(List.of("z", "a"), List.copyOf(roundTripped.getProperties().keySet()));
		assertEquals(xml, XMLMetaData.marshalView(roundTripped, false, false));
	}

	@Test
	void testRootMetadataAttributesPrecedeNamespaceDeclarations() throws Exception {
		ViewMetaData view = new FluentView().name("edit").title("Names & \"quotes\"").get();
		view.getProperties().put("first", "one");
		view.getProperties().put("second", "two");
		String xml = XMLMetaData.marshalView(view, false, false);
		int namespaces = xml.indexOf("xmlns=");
		assertTrue(xml.indexOf("name=\"edit\"") < namespaces);
		assertTrue(xml.indexOf("title=") < namespaces);
		assertTrue(namespaces < xml.indexOf("xsi:schemaLocation="));
		assertEquals(xml.indexOf("xmlns:c="), xml.lastIndexOf("xmlns:c="));
		Element root = DocumentHelper.parseText(xml).getRootElement();
		assertEquals("Names & \"quotes\"", root.attributeValue("title"));
		assertEquals(XMLMetaData.VIEW_NAMESPACE, root.getNamespaceURI());
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
	}

	@Test
	void testEmptyWrapperCleanupPreservesContentAndExtensions() throws Exception {
		for (String wrapper : new String[] { "<ordering/>", "<ordering>  </ordering>",
			"<ordering enabled=\"true\"/>", "<ordering>meaningful</ordering>",
			"<spacer/>", "<ordering><?keep value?></ordering>", "<ordering xml:space=\"preserve\"> </ordering>",
			"<ordering><!--keep--></ordering>", "<ordering><![CDATA[  ]]></ordering>",
			"<ordering><order by=\"name\"/></ordering>", "<ordering xmlns=\"urn:extension\"/>" }) {
			Element parent = DocumentHelper.parseText("<collection xmlns=\"" + XMLMetaData.DOCUMENT_NAMESPACE
					+ "\">parent text" + wrapper + "</collection>").getRootElement();
			Class<?> visitor = Class.forName(XMLMetaData.class.getName() + "$JAXBFixingVisitor");
			Method cleanup = visitor.getDeclaredMethod("removeEmptyChildElements", Element.class, String[].class);
			cleanup.setAccessible(true);
			String originalChild = parent.elements().get(0).asXML();
			cleanup.invoke(null, parent, new String[] { "ordering" });
			boolean empty = wrapper.equals("<ordering/>") || wrapper.equals("<ordering>  </ordering>");
			assertEquals(empty ? 0 : 1, parent.elements().size(), wrapper);
			if (!empty) {
				assertEquals(originalChild, parent.elements().get(0).asXML());
			}
			assertEquals("parent text", parent.getText());
		}
	}

	@Test
	void testRemovedChildrenLeaveSelfClosingParent() throws Exception {
		for (String declaration : new String[] { "", " enabled=\"true\"" }) {
			org.dom4j.Document document = DocumentHelper.parseText(
					"<textArea binding=\"notes\"" + declaration
					+ ">\n\t<onFocusHandlers/>\n\t<onBlurHandlers/>\n</textArea>");
			Class<?> visitor = Class.forName(XMLMetaData.class.getName() + "$JAXBFixingVisitor");
			Method cleanup = visitor.getDeclaredMethod("removeEmptyChildElements", Element.class, String[].class);
			cleanup.setAccessible(true);
			cleanup.invoke(null, document.getRootElement(), new String[] { "onFocusHandlers", "onBlurHandlers" });
			Method format = XMLMetaData.class.getDeclaredMethod("format", org.dom4j.Document.class);
			format.setAccessible(true);
			String xml = (String) format.invoke(null, document);
			assertTrue(xml.contains("<textArea binding=\"notes\"" + declaration + "/>"), xml);
		}
	}

	@Test
	void testRemovedChildrenPreserveOtherParentContent() throws Exception {
		for (String content : new String[] { "meaningful", "<![CDATA[ ]]>", "<!--keep-->",
				"<?keep value?>", "<other/>", "<onFocusHandlers>meaningful</onFocusHandlers>" }) {
			Element parent = DocumentHelper.parseText("<textArea>\n" + content
					+ "\n<onBlurHandlers/>\n</textArea>").getRootElement();
			Class<?> visitor = Class.forName(XMLMetaData.class.getName() + "$JAXBFixingVisitor");
			Method cleanup = visitor.getDeclaredMethod("removeEmptyChildElements", Element.class, String[].class);
			cleanup.setAccessible(true);
			String expected = parent.asXML().replace("<onBlurHandlers/>", "");
			cleanup.invoke(null, parent, new String[] { "onFocusHandlers", "onBlurHandlers" });
			assertEquals(expected, parent.asXML());
		}
	}

	@Test
	void testRemovedChildrenHonourInheritedXmlSpace() throws Exception {
		for (String attributes : new String[] { "", " xml:space=\"preserve\"", " xml:space=\"default\"" }) {
			Element root = DocumentHelper.parseText("<root xml:space=\"preserve\"><textArea"
					+ attributes + ">\n\t<onFocusHandlers/>\n</textArea></root>").getRootElement();
			Element parent = root.element("textArea");
			Class<?> visitor = Class.forName(XMLMetaData.class.getName() + "$JAXBFixingVisitor");
			Method cleanup = visitor.getDeclaredMethod("removeEmptyChildElements", Element.class, String[].class);
			cleanup.setAccessible(true);
			cleanup.invoke(null, parent, new String[] { "onFocusHandlers" });
			assertEquals(attributes.contains("default") ? "" : "\n\t\n", parent.getText());
		}
	}

	@Test
	void testMarshalOtherInputsOmitsEmptyHandlers() {
		ViewMetaData view = XMLMetaData.unmarshalViewString(
				"<view xmlns=\"http://www.skyve.org/xml/view\" name=\"edit\" title=\"Test\">"
				+ "<form><column/><row><item><textField binding=\"name\"/></item></row>"
				+ "<row><item><lookupDescription binding=\"owner\" descriptionBinding=\"name\"/></item></row></form>"
				+ "<dataGrid binding=\"children\"><boundColumn binding=\"name\"/></dataGrid><listMembership binding=\"members\"/>"
				+ "<component name=\"details\"/></view>");
		String xml = XMLMetaData.marshalView(view, false, false);
		assertFalse(xml.contains("Handlers"));
		assertFalse(xml.contains("<dropDown"));
		assertFalse(xml.contains("<actions"));
		assertFalse(xml.contains("<conditions"));
		assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
	}

	@Test
	@SuppressWarnings("java:S9142") // regex compilation cost is irrelevant in a test
	void testOptionalViewWrappersRoundTripEmptyAndPopulated() {
		for (boolean populated : new boolean[] { false, true }) {
			String parameters = populated ? "<parameters><parameter name='id' value='123'/></parameters>" : "";
			String mappings = populated ?
								"<actions><action fromComponent='old' mappedTo='new'/></actions>"
										+ "<conditions><condition fromComponent='old' mappedTo='new'/></conditions>" :
								"";
			String input = "<view xmlns='http://www.skyve.org/xml/view' name='edit' title='Test'>"
					+ "<dialogButton displayName='Open'>" + parameters + "</dialogButton>"
					+ "<dynamicImage name='photo'>" + parameters + "</dynamicImage>"
					+ "<link><reportReference moduleName='test' documentName='Test' reportName='report'>"
					+ parameters + "</reportReference></link>"
					+ "<component name='details'>" + mappings + "</component>"
					+ "<spacer/><actions><defaults/></actions></view>";
			String xml = XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(input), false, false);
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<parameters>")));
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<conditions>")));
			// the view's own actions are always there; the component's only when populated
			assertEquals(populated ? 2 : 1, xml.split("<actions>", -1).length - 1);
			assertTrue(xml.contains("<spacer/>"));
			assertTrue(xml.contains("<defaults/>"));
			if (populated) {
				assertTrue(xml.contains("123"));
				assertTrue(xml.contains("mappedTo"));
			}
			assertEquals(xml, XMLMetaData.marshalView(XMLMetaData.unmarshalViewString(xml), false, false));
		}
	}

	@Test
	void testBehaviourCleanupRetainsRequiredArgumentsAndPopulatedElse() {
		for (boolean populated : new boolean[] { false, true }) {
			String otherwise = populated ? "<else><set binding='name' expression='false'/></else>" : "<else/>";
			String input = "<action xmlns='http://www.skyve.org/xml/behaviour' name='test'>"
					+ "<if condition='true'><then><invoke method='refresh'><arguments/></invoke></then>"
					+ otherwise + "</if></action>";
			String xml = XMLMetaData.marshalAction(XMLMetaData.unmarshalActionString(input), false);
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<else>")));
			assertFalse(xml.contains("<else/>"));
			assertTrue(xml.contains("<arguments/>"));
			assertTrue(xml.contains("<then>"));
			assertEquals(xml, XMLMetaData.marshalAction(XMLMetaData.unmarshalActionString(xml), false));
		}
	}

	@Test
	void testInverseAndEnumWrappersRoundTripEmptyAndPopulated() {
		for (boolean populated : new boolean[] { false, true }) {
			String ordering = populated ? "<ordering><order by='name' sort='ascending'/></ordering>" : "";
			String values = populated ? "<values><value code='A' description='Active'/></values>" : "";
			String input = "<document xmlns='http://www.skyve.org/xml/document' name='Test'>"
					+ "<singularAlias>Test</singularAlias><pluralAlias>Tests</pluralAlias><bizKey expression='Test'/>"
					+ "<attributes><inverseMany name='children'><displayName>Children</displayName>"
					+ "<documentName>Child</documentName><referenceName>parent</referenceName>" + ordering + "</inverseMany>"
					+ "<enum name='status'><displayName>Status</displayName>" + values + "</enum></attributes></document>";
			String xml = XMLMetaData.marshalDocument(XMLMetaData.unmarshalDocumentString(input), false);
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<ordering>")));
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<values>")));
			assertFalse(xml.contains("<ordering/>"));
			assertFalse(xml.contains("<values/>"));
			assertEquals(xml, XMLMetaData.marshalDocument(XMLMetaData.unmarshalDocumentString(xml), false));
		}
	}

	@Test
	void testQueryColumnsRoundTripEmptyAndPopulated() {
		for (boolean populated : new boolean[] { false, true }) {
			String columns = populated ? "<columns><column binding='name'/></columns>" : "";
			String input = "<module xmlns='http://www.skyve.org/xml/module' name='test' title='Test'>"
					+ "<homeDocument>Test</homeDocument><menu/><queries><query name='qTest' documentName='Test'>"
					+ columns + "</query></queries></module>";
			String xml = XMLMetaData.marshalModule(XMLMetaData.unmarshalModuleString(input), false);
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<columns>")));
			assertFalse(xml.contains("<documents"));
			assertFalse(xml.contains("<roles"));
			assertEquals(xml, XMLMetaData.marshalModule(XMLMetaData.unmarshalModuleString(xml), false));
		}
	}

	@Test
	void testCustomerRoleMappingsRoundTripEmptyAndPopulated() {
		for (boolean populated : new boolean[] { false, true }) {
			String roles = populated ? "<roles><role module='test' name='Reader'/></roles>" : "";
			String input = "<customer xmlns='http://www.skyve.org/xml/customer' name='test'>"
					+ "<defaultDateConverter>DD_MMM_YYYY</defaultDateConverter>"
					+ "<defaultTimeConverter>HH24_MI</defaultTimeConverter>"
					+ "<defaultDateTimeConverter>DD_MMM_YYYY_HH24_MI</defaultDateTimeConverter>"
					+ "<defaultTimestampConverter>DD_MMM_YYYY_HH24_MI_SS</defaultTimestampConverter>"
					+ "<modules homeModule='test'><module name='test'/></modules>"
					+ "<roles allowModuleRoles='true'><role name='Reader'><description>Reader</description>"
					+ roles + "</role></roles></customer>";
			String xml = XMLMetaData.marshalCustomer(XMLMetaData.unmarshalCustomerString(input));
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<roles>")));
			assertFalse(xml.contains("<roles/>"));
			assertEquals(xml, XMLMetaData.marshalCustomer(XMLMetaData.unmarshalCustomerString(xml)));
		}
	}

	@Test
	void testCustomerCockpitRolesRoundTripBetweenSwitchModeRolesAndInterceptors() {
		String input = "<customer xmlns='http://www.skyve.org/xml/customer' name='test'>"
				+ "<defaultDateConverter>DD_MMM_YYYY</defaultDateConverter>"
				+ "<defaultTimeConverter>HH24_MI</defaultTimeConverter>"
				+ "<defaultDateTimeConverter>DD_MMM_YYYY_HH24_MI</defaultDateTimeConverter>"
				+ "<defaultTimestampConverter>DD_MMM_YYYY_HH24_MI_SS</defaultTimestampConverter>"
				+ "<modules homeModule='test'><module name='test'/></modules>"
				+ "<switchModeRoles><role module='test' name='Switcher'/></switchModeRoles>"
				+ "<cockpitRoles><role module='test' name='Pilot'/></cockpitRoles>"
				+ "<interceptors><interceptor className='test.Interceptor'/></interceptors>"
				+ "</customer>";

		CustomerMetaData customer = XMLMetaData.unmarshalCustomerString(input);

		assertEquals(1, customer.getCockpitRoles().size());
		assertEquals("test", customer.getCockpitRoles().get(0).getModuleName());
		assertEquals("Pilot", customer.getCockpitRoles().get(0).getName());
		String xml = XMLMetaData.marshalCustomer(customer);
		assertTrue(xml.contains("<cockpitRoles>"), xml);
		assertTrue(xml.indexOf("<switchModeRoles>") < xml.indexOf("<cockpitRoles>"), xml);
		assertTrue(xml.indexOf("<cockpitRoles>") < xml.indexOf("<interceptors>"), xml);
		assertEquals(xml, XMLMetaData.marshalCustomer(XMLMetaData.unmarshalCustomerString(xml)));
	}

	@Test
	void testCustomerAgentRolesRoundTripBetweenCockpitRolesAndInterceptors() {
		String input = "<customer xmlns='http://www.skyve.org/xml/customer' name='test'>"
				+ "<defaultDateConverter>DD_MMM_YYYY</defaultDateConverter>"
				+ "<defaultTimeConverter>HH24_MI</defaultTimeConverter>"
				+ "<defaultDateTimeConverter>DD_MMM_YYYY_HH24_MI</defaultDateTimeConverter>"
				+ "<defaultTimestampConverter>DD_MMM_YYYY_HH24_MI_SS</defaultTimestampConverter>"
				+ "<modules homeModule='test'><module name='test'/></modules>"
				+ "<cockpitRoles><role module='test' name='Pilot'/></cockpitRoles>"
				+ "<agentRoles><role module='test' name='Delegator'/></agentRoles>"
				+ "<interceptors><interceptor className='test.Interceptor'/></interceptors>"
				+ "</customer>";

		CustomerMetaData customer = XMLMetaData.unmarshalCustomerString(input);

		List<CustomerFeatureRoleMetaData> agentRoles = customer.getAgentRoles();
		CustomerFeatureRoleMetaData agentRole = agentRoles.get(0);
		assertEquals(1, agentRoles.size());
		assertEquals("test", agentRole.getModuleName());
		assertEquals("Delegator", agentRole.getName());
		String xml = XMLMetaData.marshalCustomer(customer);
		int agentRolesAt = xml.indexOf("<agentRoles>");
		assertTrue(agentRolesAt >= 0, xml);
		assertTrue(xml.indexOf("<cockpitRoles>") < agentRolesAt, xml);
		assertTrue(agentRolesAt < xml.indexOf("<interceptors>"), xml);
		assertEquals(xml, XMLMetaData.marshalCustomer(XMLMetaData.unmarshalCustomerString(xml)));
	}

	@Test
	void testConstraintFieldReferencesRoundTripEmptyAndPopulated() {
		for (boolean populated : new boolean[] { false, true }) {
			String fields = populated ? "<fieldReferences><ref>name</ref></fieldReferences>" : "";
			String input = "<document xmlns='http://www.skyve.org/xml/document' name='Test'>"
					+ "<singularAlias>Test</singularAlias><pluralAlias>Tests</pluralAlias><bizKey expression='Test'/>"
					+ "<attributes><collection name='children' type='aggregation'><displayName>Children</displayName>"
					+ "<documentName>Child</documentName><minCardinality>0</minCardinality>"
					+ "<unique name='uniqueChild'><message>Duplicate</message>" + fields + "</unique></collection></attributes>"
					+ "<uniqueConstraints><constraint name='uniqueName' scope='customer'><message>Duplicate</message>"
					+ fields + "</constraint></uniqueConstraints></document>";
			String xml = XMLMetaData.marshalDocument(XMLMetaData.unmarshalDocumentString(input), false);
			assertEquals(Boolean.valueOf(populated), Boolean.valueOf(xml.contains("<fieldReferences>")));
			assertFalse(xml.contains("<fieldReferences/>"));
			assertTrue(xml.contains("uniqueChild"));
			assertTrue(xml.contains("uniqueName"));
			assertEquals(xml, XMLMetaData.marshalDocument(XMLMetaData.unmarshalDocumentString(xml), false));
		}
	}

	@Test
	void testImportedNamespacesAreDeclaredOnceAndKeepElementIdentities() throws Exception {
		String input = "<customer xmlns='" + XMLMetaData.CUSTOMER_NAMESPACE + "' xmlns:c='" + XMLMetaData.COMMON_NAMESPACE
				+ "' xmlns:m='" + XMLMetaData.MODULE_NAMESPACE + "' xmlns:d='" + XMLMetaData.DOCUMENT_NAMESPACE
				+ "' xmlns:v='" + XMLMetaData.VIEW_NAMESPACE + "'>"
				+ "<c:property key='first'>one</c:property><c:property key='second'>two</c:property>"
				+ "<m:module/><m:module/><d:document/><d:document/><v:label/><v:label/></customer>";
		org.dom4j.Document document = DocumentHelper.parseText(input);
		Class<?> visitorType = Class.forName(XMLMetaData.class.getName() + "$JAXBFixingVisitor");
		java.lang.reflect.Constructor<?> constructor = visitorType.getDeclaredConstructor(String.class);
		constructor.setAccessible(true);
		document.accept((org.dom4j.Visitor) constructor.newInstance(XMLMetaData.CUSTOMER_NAMESPACE));
		Element root = document.getRootElement();
		assertEquals(XMLMetaData.CUSTOMER_NAMESPACE, root.getNamespaceURI());
		assertEquals("", root.getNamespacePrefix());
		String xml = document.asXML();
		for (String prefix : new String[] { "c", "m", "d", "v" }) {
			String declaration = "xmlns:" + prefix + "=";
			assertTrue(xml.contains(declaration));
			assertEquals(xml.indexOf(declaration), xml.lastIndexOf(declaration));
		}
		Element original = DocumentHelper.parseText(input).getRootElement();
		Element restored = DocumentHelper.parseText(xml).getRootElement();
		assertEquals(original.elements().size(), restored.elements().size());
		for (int i = 0; i < original.elements().size(); i++) {
			assertEquals(original.elements().get(i).getQName(), restored.elements().get(i).getQName());
			assertEquals(original.elements().get(i).getText(), restored.elements().get(i).getText());
		}
	}

	@SuppressWarnings("null") // uses a nullable result where the API expects non-null
	@Test
	void testMarshalModuleRemovesEmptyChildElements() {
		// setup the test data
		ModuleMetaData module = createModule();
		DocumentMetaData document = createDocument();

		ModuleDocumentMetaData md = new ModuleDocumentMetaData();
		md.setRef(document.getName());
		module.getDocuments().add(md);

		// validate the test data
		assertEquals(1, module.getDocuments().size());

		// call the method under test
		String result = XMLMetaData.marshalModule(module, false);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"test\""));
		assertTrue(result.contains("<documents"), "XML should contain 'documents'");
		assertFalse(result.contains("<roles"), "Empty roles should be omitted");

		assertFalse(result.contains("<jobs"), "XML should not contain 'jobs'");
		assertFalse(result.contains("<queries"), "XML should not contain 'queries'");
	}

	@Test
	void testMarshalCustomerRemovesEmptyChildElements() {
		// setup the test data
		CustomerMetaData customer = new CustomerMetaData();
		customer.setName("test");
		customer.setDefaultDateConverter(ConverterName.DD_MMM_YYYY);
		customer.setDefaultDateTimeConverter(ConverterName.DD_MMM_YYYY_HH24_MI);
		customer.setDefaultTimeConverter(ConverterName.HH24_MI);
		customer.setDefaultTimestampConverter(ConverterName.DD_MMM_YYYY_HH24_MI_SS);
		customer.setHtmlResources(new HTMLResourcesMetaData());
		
		// call the method under test
		String result = XMLMetaData.marshalCustomer(customer);

		// verify the result
		assertThat(result, is(notNullValue()));

		assertTrue(result.contains("name=\"test\""));
		assertFalse(result.contains("<textSearchRoles"), "XML should not contain 'textSearchRoles'");
		assertFalse(result.contains("<flagRoles"), "XML should not contain 'flagRoles'");
		assertFalse(result.contains("<switchModeRoles"), "XML should not contain 'switchModeRoles'");
		assertFalse(result.contains("<cockpitRoles"), "XML should not contain 'cockpitRoles'");
		assertFalse(result.contains("<agentRoles"), "XML should not contain 'agentRoles'");
		assertFalse(result.contains("<interceptors"), "XML should not contain 'interceptors'");
		assertFalse(result.contains("<observers"), "XML should not contain 'observers'");
	}

	@Test
	void testMarshalDocumentFieldWithGeneratedInsert() {
		// setup the test data
		DocumentMetaData document = createDocument();
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		field.setGenerated(GeneratedType.insert);

		document.getAttributes().add(field);

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));
		assertTrue(result.contains("<generated>insert</generated>"));
	}

	@Test
	void testMarshalDocumentFieldWithGeneratedAlways() {
		// setup the test data
		DocumentMetaData document = createDocument();
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		field.setGenerated(GeneratedType.always);

		document.getAttributes().add(field);

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));
		assertTrue(result.contains("<generated>always</generated>"));
	}

	@Test
	void testMarshalDocumentFieldWithoutGeneratedOmitsElement() {
		// setup the test data - no generated set
		DocumentMetaData document = createDocument();
		Field field = createAttribute();

		document.getAttributes().add(field);

		// call the method under test
		String result = XMLMetaData.marshalDocument(document, false);

		// verify the result
		assertThat(result, is(notNullValue()));
		assertFalse(result.contains("<generated>"), "generated element should be absent when not set");
	}

	@Test
	void testRoundTripFieldGeneratedInsert() {
		// setup the test data
		DocumentMetaData document = createDocument();
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		field.setGenerated(GeneratedType.insert);

		document.getAttributes().add(field);

		// marshal then unmarshal
		String xml = XMLMetaData.marshalDocument(document, false);
		DocumentMetaData roundTripped = XMLMetaData.unmarshalDocumentString(xml);

		// verify the result
		assertEquals(1, roundTripped.getAttributes().size());
		org.skyve.impl.metadata.model.document.field.Integer roundTrippedField =
				(org.skyve.impl.metadata.model.document.field.Integer) roundTripped.getAttributes().get(0);
		assertThat(roundTrippedField.getGenerated(), is(GeneratedType.insert));
	}

	@Test
	void testRoundTripFieldGeneratedAlways() {
		// setup the test data
		DocumentMetaData document = createDocument();
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		field.setGenerated(GeneratedType.always);

		document.getAttributes().add(field);

		// marshal then unmarshal
		String xml = XMLMetaData.marshalDocument(document, false);
		DocumentMetaData roundTripped = XMLMetaData.unmarshalDocumentString(xml);

		// verify the result
		assertEquals(1, roundTripped.getAttributes().size());
		org.skyve.impl.metadata.model.document.field.Integer roundTrippedField =
				(org.skyve.impl.metadata.model.document.field.Integer) roundTripped.getAttributes().get(0);
		assertThat(roundTrippedField.getGenerated(), is(GeneratedType.always));
	}

	@Test
	void testConvertThrowsWhenGeneratedSetOnNonPersistentDocument() {
		// setup the test data - document has no <persistent> element (transient document)
		DocumentMetaData document = createDocument();
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		field.setGenerated(GeneratedType.insert);
		document.getAttributes().add(field);

		// call the method under test and verify it throws
		Executable convert = () -> document.convert("TestDocument");
		MetaDataException ex = assertThrows(MetaDataException.class, convert);
		assertTrue(ex.getMessage().contains("[generated]"));
		assertTrue(ex.getMessage().contains("non-persistent"));
		assertTrue(ex.getMessage().contains(field.getName()));
	}

	@Test
	void testConvertThrowsWhenGeneratedSetOnNonPersistentField() {
		// setup the test data - document IS persistent, but the field has persistent="false"
		DocumentMetaData document = createDocument();
		Persistent persistent = new Persistent();
		persistent.setName("TST_TestDocument");
		document.setPersistent(persistent);
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		field.setPersistent(false);
		field.setGenerated(GeneratedType.always);
		document.getAttributes().add(field);

		// call the method under test and verify it throws
		Executable convert = () -> document.convert("TestDocument");
		MetaDataException ex = assertThrows(MetaDataException.class, convert);
		assertTrue(ex.getMessage().contains("[generated]"));
		assertTrue(ex.getMessage().contains("non-persistent"));
		assertTrue(ex.getMessage().contains(field.getName()));
	}

	@Test
	void testConvertSucceedsWhenGeneratedSetOnPersistentField() {
		// setup the test data - document IS persistent, field has default persistence
		DocumentMetaData document = createDocument();
		Persistent persistent = new Persistent();
		persistent.setName("TST_TestDocument");
		document.setPersistent(persistent);
		org.skyve.impl.metadata.model.document.field.Integer field = createIntegerAttribute();
		field.setGenerated(GeneratedType.insert);
		document.getAttributes().add(field);

		// convert should succeed without exception
		document.convert("TestDocument");

		assertThat(field.getGenerated(), is(GeneratedType.insert));
	}

	private static AssociationImpl createAssociation() {
		AssociationImpl association = new AssociationImpl();
		association.setName("att1");
		association.setDisplayName("Association 1");
		association.setDocumentName("TestDocument");
		association.setType(AssociationType.aggregation);
		return association;
	}

	private static Field createAttribute() {
		Field field = new org.skyve.impl.metadata.model.document.field.Boolean();
		field.setName("att1");
		field.setDisplayName("Attribute 1");
		return field;
	}

	private static org.skyve.impl.metadata.model.document.field.Date createDateAttribute() {
		org.skyve.impl.metadata.model.document.field.Date field = new org.skyve.impl.metadata.model.document.field.Date();
		field.setName("att1");
		field.setDisplayName("Attribute 1");
		return field;
	}

	private static LongInteger createLongIntegerAttribute() {
		LongInteger field = new org.skyve.impl.metadata.model.document.field.LongInteger();
		field.setName("att1");
		field.setDisplayName("Attribute 1");
		return field;
	}

	private static Text createTextAttribute() {
		Text field = new org.skyve.impl.metadata.model.document.field.Text();
		field.setName("att1");
		field.setDisplayName("Attribute 1");
		return field;
	}

	private static org.skyve.impl.metadata.model.document.field.Integer createIntegerAttribute() {
		org.skyve.impl.metadata.model.document.field.Integer field = new org.skyve.impl.metadata.model.document.field.Integer();
		field.setName("att1");
		field.setDisplayName("Attribute 1");
		return field;
	}

	private static CollectionImpl createCollection() {
		CollectionImpl collection = new CollectionImpl();
		collection.setName("att1");
		collection.setDisplayName("Collection 1");
		collection.setDocumentName("TestDocument");
		return collection;
	}

	private static DocumentMetaData createDocument() {
		DocumentMetaData document = new DocumentMetaData();
		document.setName("TestDocument");
		document.setDocumentation("<&\">");
		document.setSingularAlias("Test Document");
		document.setPluralAlias("Test Document");
		BizKey bizKey = new BizKey();
		bizKey.setExpression("Test Document");
		document.setBizKey(bizKey);

		return document;
	}

	private static ModuleMetaData createModule() {
		ModuleMetaData module = new ModuleMetaData();
		module.setName("test");
		module.setTitle("Test Module");

		return module;
	}

	@Test
	void testMarshalRouterRoundtrips() {
		Router router = new Router();
		router.setUxuiSelectorClassName("org.skyve.impl.metadata.repository.router.TaggingUxUiSelector");
		String xml = XMLMetaData.marshalRouter(router);
		assertThat(xml, is(notNullValue()));
		Router roundTripped = XMLMetaData.unmarshalRouterString(xml);
		assertThat(roundTripped, is(notNullValue()));
		assertThat(roundTripped.getUxuiSelectorClassName(), is("org.skyve.impl.metadata.repository.router.TaggingUxUiSelector"));
	}

	@Test
	void routerDirectRoundTripsEveryAttributeThroughSchema() {
		Router router = new Router();
		router.setUxuiSelectorClassName("router.Selector");
		Direct direct = new Direct();
		direct.setPath("/external/");
		direct.setUxui("external");
		direct.setMatch(DirectMatch.prefix);
		direct.setUserAgentType(UserAgentType.phone);
		router.getDirects().add(direct);

		Router roundTripped = XMLMetaData.unmarshalRouterString(XMLMetaData.marshalRouter(router));
		Direct result = roundTripped.getDirects().get(0);

		assertThat(result.getPath(), is("/external/"));
		assertThat(result.getUxui(), is("external"));
		assertThat(result.getMatch(), is(DirectMatch.prefix));
		assertThat(result.getUserAgentType(), is(UserAgentType.phone));
	}

	@Test
	void routerDirectLeavesDefaultExactMatchOutOfXml() {
		Router router = new Router();
		Direct direct = new Direct();
		direct.setPath("/external/home.xhtml");
		direct.setUxui("external");
		router.getDirects().add(direct);

		String xml = XMLMetaData.marshalRouter(router);
		assertFalse(xml.contains(" match="));

		Direct result = XMLMetaData.unmarshalRouterString(xml).getDirects().get(0);
		assertThat(result.getMatch(), nullValue());
	}

	@Test
	void routerSchemaRejectsInvalidDirectEnumValues() {
		String prefix = "<router xmlns=\"http://www.skyve.org/xml/router\">"
				+ "<uxui name=\"desktop\"><route outcome=\"/home.xhtml\"/></uxui>";
		String suffix = "</router>";

		assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalRouterString(prefix
				+ "<direct path=\"/x\" uxui=\"desktop\" match=\"contains\"/>" + suffix));
		assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalRouterString(prefix
				+ "<direct path=\"/x\" uxui=\"desktop\" userAgentType=\"watch\"/>" + suffix));
	}

	@Test
	void testMarshalRouterProducesXml() {
		Router router = new Router();
		String xml = XMLMetaData.marshalRouter(router);
		assertThat(xml, is(notNullValue()));
		assertThat(Boolean.valueOf(xml.contains("router")), is(Boolean.TRUE));
	}

	@Test
	void testUnmarshalRouterStringReturnsRouter() {
		String xml = XMLMetaData.marshalRouter(new Router());
		Router result = XMLMetaData.unmarshalRouterString(xml);
		assertThat(result, is(notNullValue()));
	}

	@Test
	void testMarshalBizletRoundtrips() {
		BizletMetaData bizlet = new BizletMetaData();
		bizlet.setDocumentation("Test bizlet");
		String xml = XMLMetaData.marshalBizlet(bizlet, false);
		assertThat(xml, is(notNullValue()));
		BizletMetaData roundTripped = XMLMetaData.unmarshalBizletString(xml);
		assertThat(roundTripped, is(notNullValue()));
	}

	@Test
	void testMarshalBizletCustomerOverriddenRoundtrips() {
		BizletMetaData bizlet = new BizletMetaData();
		String xml = XMLMetaData.marshalBizlet(bizlet, true);
		assertThat(xml, is(notNullValue()));
		BizletMetaData roundTripped = XMLMetaData.unmarshalBizletString(xml);
		assertThat(roundTripped, is(notNullValue()));
	}

	@Test
	void testMarshalActionRoundtrips() {
		ActionMetaData action = new ActionMetaData();
		action.setName("TestAction");
		String xml = XMLMetaData.marshalAction(action, false);
		assertThat(xml, is(notNullValue()));
		ActionMetaData roundTripped = XMLMetaData.unmarshalActionString(xml);
		assertThat(roundTripped, is(notNullValue()));
		assertThat(roundTripped.getName(), is("TestAction"));
	}

	@Test
	void testMarshalActionCustomerOverriddenRoundtrips() {
		ActionMetaData action = new ActionMetaData();
		action.setName("TestAction");
		String xml = XMLMetaData.marshalAction(action, true);
		assertThat(xml, is(notNullValue()));
		ActionMetaData roundTripped = XMLMetaData.unmarshalActionString(xml);
		assertThat(roundTripped, is(notNullValue()));
		assertThat(roundTripped.getName(), is("TestAction"));
	}

	/**
	 * An action's {@code agentPolicy} attribute holds exactly what the XML says: an action without it unmarshals with
	 * no policy and marshals back without it, and {@code allow}, {@code human} and {@code never} each round trip.
	 */
	@Test
	void testActionAgentPolicyRoundTripsOnlyWhenGiven() {
		String start = "<action xmlns='http://www.skyve.org/xml/behaviour' name='Policed'";
		ActionMetaData absent = XMLMetaData.unmarshalActionString(start + "/>");
		String absentXml = XMLMetaData.marshalAction(absent, false);
		assertThat(absent.getAgentPolicy(), is(nullValue()));
		assertFalse(absentXml.contains("agentPolicy"), absentXml);
		assertThat(XMLMetaData.unmarshalActionString(absentXml).getAgentPolicy(), is(nullValue()));
		for (AgentPolicy policy : AgentPolicy.values()) {
			ActionMetaData given = XMLMetaData.unmarshalActionString(start + " agentPolicy='" + policy + "'/>");
			String xml = XMLMetaData.marshalAction(given, false);
			assertThat(given.getAgentPolicy(), is(policy));
			assertTrue(xml.contains("agentPolicy=\"" + policy + "\""), xml);
			assertThat(XMLMetaData.unmarshalActionString(xml).getAgentPolicy(), is(policy));
		}
	}

	@Test
	void testMarshalCustomerRoundtrips() {
		CustomerMetaData customer = new CustomerMetaData();
		customer.setName("testcustomer");
		String xml = XMLMetaData.marshalCustomer(customer);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("testcustomer"));
	}

	@Test
	void testMarshalCustomerProducesXml() {
		CustomerMetaData customer = new CustomerMetaData();
		customer.setName("acme");
		String xml = XMLMetaData.marshalCustomer(customer);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("acme"));
	}

	@Test
	void testMarshalModuleRoundtrips() {
		ModuleMetaData module = new ModuleMetaData();
		module.setTitle("Test Module");
		module.setName("testmodule");
		String xml = XMLMetaData.marshalModule(module, false);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("Test Module"));
	}

	@Test
	void testMarshalModuleCustomerOverriddenProducesXml() {
		ModuleMetaData module = new ModuleMetaData();
		module.setTitle("Overridden Module");
		module.setName("overriddenmodule");
		String xml = XMLMetaData.marshalModule(module, true);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("Overridden Module"));
	}

	@Test
	void testMarshalModuleProducesNameInXml() {
		ModuleMetaData module = new ModuleMetaData();
		module.setTitle("MyModule");
		module.setName("mymodule");
		String xml = XMLMetaData.marshalModule(module, false);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("mymodule"));
	}

	@Test
	void testMarshalViewRoundtrips() {
		ViewMetaData view = new ViewMetaData();
		view.setName("edit");
		String xml = XMLMetaData.marshalView(view, false, false);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("edit"));
	}

	@Test
	void testMarshalViewCustomerOverriddenProducesXml() {
		ViewMetaData view = new ViewMetaData();
		view.setName("list");
		String xml = XMLMetaData.marshalView(view, true, false);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("list"));
	}

	@Test
	void testMarshalViewUxUiOverriddenProducesXml() {
		ViewMetaData view = new ViewMetaData();
		view.setName("edit");
		String xml = XMLMetaData.marshalView(view, false, true);
		assertThat(xml, is(notNullValue()));
		assertTrue(xml.contains("view"));
	}

	@Test
	void testUnmarshalCustomerStringRoundTrip() {
		CustomerMetaData customer = new CustomerMetaData();
		customer.setName("acme");
		customer.setDefaultDateConverter(ConverterName.DD_MMM_YYYY);
		customer.setDefaultTimeConverter(ConverterName.HH24_MI);
		customer.setDefaultDateTimeConverter(ConverterName.DD_MMM_YYYY_HH24_MI);
		customer.setDefaultTimestampConverter(ConverterName.DD_MMM_YYYY_HH24_MI_SS);
		org.skyve.impl.metadata.repository.customer.CustomerModulesMetaData modules = new org.skyve.impl.metadata.repository.customer.CustomerModulesMetaData();
		modules.setHomeModule("admin");
		org.skyve.impl.metadata.repository.customer.CustomerModuleMetaData mod = new org.skyve.impl.metadata.repository.customer.CustomerModuleMetaData();
		mod.setName("admin");
		modules.getModules().add(mod);
		customer.setModules(modules);
		String xml = XMLMetaData.marshalCustomer(customer);
		CustomerMetaData roundTripped = XMLMetaData.unmarshalCustomerString(xml);
		assertThat(roundTripped, is(notNullValue()));
		assertThat(roundTripped.getName(), is("acme"));
	}

	@Test
	void testUnmarshalModuleStringRoundTrip() {
		ModuleMetaData module = createModule();
		module.setHomeDocument("Dashboard");
		ModuleDocumentMetaData docRef = new ModuleDocumentMetaData();
		docRef.setRef("Dashboard");
		module.getDocuments().add(docRef);
		org.skyve.impl.metadata.repository.module.ModuleRoleMetaData role = new org.skyve.impl.metadata.repository.module.ModuleRoleMetaData();
		role.setName("Administrator");
		role.setDescription("Admin role");
		module.getRoles().add(role);
		module.setMenu(new org.skyve.impl.metadata.repository.module.MenuMetaData());
		String xml = XMLMetaData.marshalModule(module, false);
		ModuleMetaData roundTripped = XMLMetaData.unmarshalModuleString(xml);
		assertThat(roundTripped, is(notNullValue()));
		assertThat(roundTripped.getName(), is("test"));
	}

	@Test
	void testUnmarshalModuleStringAcceptsModelCalendarItemWithoutBindings() {
		ModuleMetaData module = createModule();
		module.setHomeDocument("Dashboard");
		ModuleDocumentMetaData docRef = new ModuleDocumentMetaData();
		docRef.setRef("Dashboard");
		module.getDocuments().add(docRef);
		org.skyve.impl.metadata.repository.module.ModuleRoleMetaData role = new org.skyve.impl.metadata.repository.module.ModuleRoleMetaData();
		role.setName("Administrator");
		role.setDescription("Admin role");
		module.getRoles().add(role);
		MenuMetaData menu = new MenuMetaData();
		CalendarItemMetaData calendar = new CalendarItemMetaData();
		calendar.setName("Appointments");
		calendar.setDocumentName("Dashboard");
		calendar.setModelName("AppointmentModel");
		GrantedTo grant = new GrantedTo();
		grant.setRoleName("Administrator");
		calendar.getRoles().add(grant);
		menu.getActions().add(calendar);
		module.setMenu(menu);

		String xml = XMLMetaData.marshalModule(module, false);
		assertFalse(xml.contains("startBinding"), xml);
		assertFalse(xml.contains("endBinding"), xml);

		// module.xsd no longer requires the calendar bindings
		ModuleMetaData roundTripped = XMLMetaData.unmarshalModuleString(xml);
		CalendarItemMetaData restored = (CalendarItemMetaData) roundTripped.getMenu().getActions().get(0);
		assertEquals("AppointmentModel", restored.getModelName());
		assertThat(restored.getStartBinding(), is(nullValue()));
		assertThat(restored.getEndBinding(), is(nullValue()));
	}

	@Test
	void testUnmarshalViewStringRoundTrip() {
		ViewMetaData view = new ViewMetaData();
		view.setName("edit");
		view.setTitle("Edit");
		String xml = XMLMetaData.marshalView(view, false, false);
		ViewMetaData roundTripped = XMLMetaData.unmarshalViewString(xml);
		assertThat(roundTripped, is(notNullValue()));
		assertThat(roundTripped.getName(), is("edit"));
	}

	@Test
	void testMarshalSailRoundTrip() {
		Automation automation = new Automation();
		automation.setUxui("desktop");
		automation.setUserAgentType(org.skyve.web.UserAgentType.desktop);
		org.skyve.metadata.sail.language.Interaction interaction = new org.skyve.metadata.sail.language.Interaction();
		interaction.setName("test");
		automation.getInteractions().add(interaction);
		String xml = XMLMetaData.marshalSAIL(automation);
		assertThat(xml, is(notNullValue()));
		Automation roundTripped = XMLMetaData.unmarshalSAILString(xml);
		assertThat(roundTripped, is(notNullValue()));
		assertThat(roundTripped.getUxui(), is("desktop"));
	}

	@Test
	void testMarshalCustomerFile(@TempDir Path tempDir) {
		CustomerMetaData customer = new CustomerMetaData();
		customer.setName("acme");
		customer.setDefaultDateConverter(ConverterName.DD_MMM_YYYY);
		customer.setDefaultTimeConverter(ConverterName.HH24_MI);
		customer.setDefaultDateTimeConverter(ConverterName.DD_MMM_YYYY_HH24_MI);
		customer.setDefaultTimestampConverter(ConverterName.DD_MMM_YYYY_HH24_MI_SS);
		org.skyve.impl.metadata.repository.customer.CustomerModulesMetaData modules = new org.skyve.impl.metadata.repository.customer.CustomerModulesMetaData();
		modules.setHomeModule("admin");
		org.skyve.impl.metadata.repository.customer.CustomerModuleMetaData mod = new org.skyve.impl.metadata.repository.customer.CustomerModuleMetaData();
		mod.setName("admin");
		modules.getModules().add(mod);
		customer.setModules(modules);
		XMLMetaData.marshalCustomer(customer, tempDir.toString());
		File expected = tempDir.resolve("customers/acme/acme.xml").toFile();
		assertTrue(expected.exists());
	}

	@Test
	void testUnmarshalCustomerFile(@TempDir Path tempDir) {
		CustomerMetaData customer = new CustomerMetaData();
		customer.setName("acme");
		customer.setDefaultDateConverter(ConverterName.DD_MMM_YYYY);
		customer.setDefaultTimeConverter(ConverterName.HH24_MI);
		customer.setDefaultDateTimeConverter(ConverterName.DD_MMM_YYYY_HH24_MI);
		customer.setDefaultTimestampConverter(ConverterName.DD_MMM_YYYY_HH24_MI_SS);
		org.skyve.impl.metadata.repository.customer.CustomerModulesMetaData modules = new org.skyve.impl.metadata.repository.customer.CustomerModulesMetaData();
		modules.setHomeModule("admin");
		org.skyve.impl.metadata.repository.customer.CustomerModuleMetaData mod = new org.skyve.impl.metadata.repository.customer.CustomerModuleMetaData();
		mod.setName("admin");
		modules.getModules().add(mod);
		customer.setModules(modules);
		XMLMetaData.marshalCustomer(customer, tempDir.toString());
		String filePath = tempDir.resolve("customers/acme/acme.xml").toString();
		CustomerMetaData result = XMLMetaData.unmarshalCustomerFile(filePath);
		assertThat(result, is(notNullValue()));
		assertThat(result.getName(), is("acme"));
	}

	@Test
	void testMarshalModuleFile(@TempDir Path tempDir) {
		ModuleMetaData module = createModule();
		module.setHomeDocument("Dashboard");
		ModuleDocumentMetaData docRef = new ModuleDocumentMetaData();
		docRef.setRef("Dashboard");
		module.getDocuments().add(docRef);
		org.skyve.impl.metadata.repository.module.ModuleRoleMetaData role = new org.skyve.impl.metadata.repository.module.ModuleRoleMetaData();
		role.setName("Administrator");
		role.setDescription("Admin role");
		module.getRoles().add(role);
		module.setMenu(new org.skyve.impl.metadata.repository.module.MenuMetaData());
		XMLMetaData.marshalModule(module, false, tempDir.toString());
		File expected = tempDir.resolve("test/test.xml").toFile();
		assertTrue(expected.exists());
	}

	@Test
	void testUnmarshalModuleFile(@TempDir Path tempDir) {
		ModuleMetaData module = createModule();
		module.setHomeDocument("Dashboard");
		ModuleDocumentMetaData docRef = new ModuleDocumentMetaData();
		docRef.setRef("Dashboard");
		module.getDocuments().add(docRef);
		org.skyve.impl.metadata.repository.module.ModuleRoleMetaData role = new org.skyve.impl.metadata.repository.module.ModuleRoleMetaData();
		role.setName("Administrator");
		role.setDescription("Admin role");
		module.getRoles().add(role);
		module.setMenu(new org.skyve.impl.metadata.repository.module.MenuMetaData());
		XMLMetaData.marshalModule(module, false, tempDir.toString());
		String filePath = tempDir.resolve("test/test.xml").toString();
		ModuleMetaData result = XMLMetaData.unmarshalModuleFile(filePath);
		assertThat(result, is(notNullValue()));
		assertThat(result.getName(), is("test"));
	}

	@Test
	void testMarshalDocumentFile(@TempDir Path tempDir) {
		DocumentMetaData document = createDocument();
		XMLMetaData.marshalDocument(document, false, tempDir.toString());
		File expected = tempDir.resolve("TestDocument/TestDocument.xml").toFile();
		assertTrue(expected.exists());
	}

	@Test
	void testUnmarshalDocumentFile(@TempDir Path tempDir) {
		DocumentMetaData document = createDocument();
		XMLMetaData.marshalDocument(document, false, tempDir.toString());
		String filePath = tempDir.resolve("TestDocument/TestDocument.xml").toString();
		DocumentMetaData result = XMLMetaData.unmarshalDocumentFile(filePath);
		assertThat(result, is(notNullValue()));
		assertThat(result.getName(), is("TestDocument"));
	}

	@Test
	void testMarshalBizletFile(@TempDir Path tempDir) {
		BizletMetaData bizlet = new BizletMetaData();
		Path docDir = tempDir.resolve("TestDocument");
		XMLMetaData.marshalBizlet(bizlet, false, docDir.toString());
		File expected = docDir.resolve("TestDocumentBizlet.xml").toFile();
		assertTrue(expected.exists());
	}

	@Test
	void testUnmarshalBizletFile(@TempDir Path tempDir) {
		BizletMetaData bizlet = new BizletMetaData();
		Path docDir = tempDir.resolve("TestDocument");
		XMLMetaData.marshalBizlet(bizlet, false, docDir.toString());
		String filePath = docDir.resolve("TestDocumentBizlet.xml").toString();
		BizletMetaData result = XMLMetaData.unmarshalBizletFile(filePath);
		assertThat(result, is(notNullValue()));
	}

	@Test
	void testMarshalActionFile(@TempDir Path tempDir) {
		ActionMetaData action = new ActionMetaData();
		action.setName("TestAction");
		XMLMetaData.marshalAction(action, false, tempDir.toString());
		File expected = tempDir.resolve("actions/TestAction.xml").toFile();
		assertTrue(expected.exists());
	}

	@Test
	void testUnmarshalActionFile(@TempDir Path tempDir) {
		ActionMetaData action = new ActionMetaData();
		action.setName("TestAction");
		XMLMetaData.marshalAction(action, false, tempDir.toString());
		String filePath = tempDir.resolve("actions/TestAction.xml").toString();
		ActionMetaData result = XMLMetaData.unmarshalActionFile(filePath);
		assertThat(result, is(notNullValue()));
		assertThat(result.getName(), is("TestAction"));
	}

	@Test
	void testMarshalViewFile(@TempDir Path tempDir) {
		ViewMetaData view = new ViewMetaData();
		view.setName("edit");
		XMLMetaData.marshalView(view, false, false, tempDir.toString());
		File expected = tempDir.resolve("views/edit.xml").toFile();
		assertTrue(expected.exists());
	}

	@Test
	void testUnmarshalViewFile(@TempDir Path tempDir) {
		ViewMetaData view = new ViewMetaData();
		view.setName("edit");
		view.setTitle("Edit");
		XMLMetaData.marshalView(view, false, false, tempDir.toString());
		String filePath = tempDir.resolve("views/edit.xml").toString();
		ViewMetaData result = XMLMetaData.unmarshalViewFile(filePath);
		assertThat(result, is(notNullValue()));
		assertThat(result.getName(), is("edit"));
	}

	@Test
	void testUnmarshalRouterFile(@TempDir Path tempDir) throws IOException {
		Router router = new Router();
		String xml = XMLMetaData.marshalRouter(router);
		Path tempFile = tempDir.resolve("router.xml");
		Files.writeString(tempFile, xml);
		Router result = XMLMetaData.unmarshalRouterFile(tempFile.toString());
		assertThat(result, is(notNullValue()));
	}

	@Test
	void testUnmarshalSAILFile(@TempDir Path tempDir) throws IOException {
		Automation automation = new Automation();
		automation.setUxui("desktop");
		automation.setUserAgentType(org.skyve.web.UserAgentType.desktop);
		org.skyve.metadata.sail.language.Interaction interaction = new org.skyve.metadata.sail.language.Interaction();
		interaction.setName("test");
		automation.getInteractions().add(interaction);
		String xml = XMLMetaData.marshalSAIL(automation);
		Path tempFile = tempDir.resolve("test.sail.xml");
		Files.writeString(tempFile, xml);
		Automation result = XMLMetaData.unmarshalSAILFile(tempFile.toString());
		assertThat(result, is(notNullValue()));
		assertThat(result.getUxui(), is("desktop"));
	}

	// ---- Exception path coverage for unmarshalXxxString methods ----

	@Test
	void unmarshalRouterStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalRouterString("not valid xml"));
	}

	@Test
	void unmarshalCustomerStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalCustomerString("not valid xml"));
	}

	@Test
	void unmarshalModuleStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalModuleString("not valid xml"));
	}

	@Test
	void unmarshalDocumentStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalDocumentString("not valid xml"));
	}

	@Test
	void unmarshalBizletStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalBizletString("not valid xml"));
	}

	@Test
	void unmarshalActionStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalActionString("not valid xml"));
	}

	@Test
	void unmarshalViewStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalViewString("not valid xml"));
	}

	@Test
	void unmarshalSAILStringThrowsOnInvalidXml() {
		assertThrows(org.skyve.metadata.MetaDataException.class,
				() -> XMLMetaData.unmarshalSAILString("not valid xml"));
	}

	// ---- File unmarshal exception-path tests (covers catch blocks) ----

	@Test
	void unmarshalRouterFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalRouterFile("/nonexistent/no_such_file_12345.xml"));
	}

	@Test
	void unmarshalCustomerFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalCustomerFile("/nonexistent/no_such_file_12345.xml"));
	}

	@Test
	void unmarshalModuleFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalModuleFile("/nonexistent/no_such_file_12345.xml"));
	}

	@Test
	void unmarshalDocumentFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalDocumentFile("/nonexistent/no_such_file_12345.xml"));
	}

	@Test
	void unmarshalBizletFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalBizletFile("/nonexistent/no_such_file_12345.xml"));
	}

	@Test
	void unmarshalActionFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalActionFile("/nonexistent/no_such_file_12345.xml"));
	}

	@Test
	void unmarshalViewFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalViewFile("/nonexistent/no_such_file_12345.xml"));
	}

	@Test
	void unmarshalSAILFileThrowsMetaDataExceptionForNonexistentFile() {
		assertThrows(MetaDataException.class,
				() -> XMLMetaData.unmarshalSAILFile("/nonexistent/no_such_file_12345.xml"));
	}

}
