package org.skyve.impl.util;

import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.File;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.OutputStreamWriter;
import java.io.Reader;
import java.io.StringReader;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.ListIterator;
import java.util.Map;
import java.util.Set;

import javax.xml.XMLConstants;
import javax.xml.stream.XMLInputFactory;
import javax.xml.stream.XMLStreamConstants;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamReader;
import javax.xml.transform.Result;
import javax.xml.transform.stream.StreamResult;
import javax.xml.validation.Schema;

import org.dom4j.Attribute;
import org.dom4j.Document;
import org.dom4j.DocumentHelper;
import org.dom4j.Element;
import org.dom4j.Namespace;
import org.dom4j.Node;
import org.dom4j.QName;
import org.dom4j.Visitor;
import org.dom4j.VisitorSupport;
import org.dom4j.io.DocumentResult;
import org.dom4j.io.OutputFormat;
import org.dom4j.io.XMLWriter;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerMetaData;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.repository.module.ModuleMetaData;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Suite;
import org.skyve.metadata.sail.language.Scenario;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;
import org.xml.sax.SAXException;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.JAXBContext;
import jakarta.xml.bind.JAXBException;
import jakarta.xml.bind.Marshaller;
import jakarta.xml.bind.SchemaOutputResolver;
import jakarta.xml.bind.Unmarshaller;
import jakarta.xml.bind.ValidationEventLocator;

/**
 * Marshal and unmarshal XML.
 * 
 * Note:-
 * It should be possible to control the namespace prefixes generated in the XML with the JAXB RI implementation like this...
 *			marshaller.setProperty("com.sun.xml.internal.bind.namespacePrefixMapper", new NamespacePrefixMapper() {
 *				@Override
 *				public String getPreferredPrefix(String namespaceUri, String suggestion, boolean requirePrefix) {
 *					if (ROUTER_NAMESPACE.equals(namespaceUri)) {
 *						return "";
 *					}
 *					return suggestion;
 *				}
 *			});
 * but because it is class loaded by the module class loader in wildfly (via CXF) this class extension 
 * can't be seen and generates a linkage error.
 * 
 * The same holds for CharacterEscapeHandler.
 * 
 * Therefore we have to resort to post processing the output with DOM4J.
 */
public class XMLMetaData {
    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(XMLMetaData.class);

	public static final String COMMON_NAMESPACE = "http://www.skyve.org/xml/common";
	public static final String ROUTER_NAMESPACE = "http://www.skyve.org/xml/router";
	public static final String CUSTOMER_NAMESPACE = "http://www.skyve.org/xml/customer";
	public static final String MODULE_NAMESPACE = "http://www.skyve.org/xml/module";
	public static final String DOCUMENT_NAMESPACE = "http://www.skyve.org/xml/document";
	public static final String VIEW_NAMESPACE = "http://www.skyve.org/xml/view";
	public static final String BEHAVIOUR_NAMESPACE = "http://www.skyve.org/xml/behaviour";
	public static final String SAIL_NAMESPACE = "http://www.skyve.org/xml/sail";
	/** The namespace of an agent's task file, {@code task.xsd}. */
	public static final String TASK_NAMESPACE = "http://www.skyve.org/xml/task";
	public static final String CDATA_START_TAG = "<![CDATA[";
	public static final String CDATA_END_TAG = "]]>";
	private static final String XML_SUFFIX = ".xml";
	public static final int CDATA_MIN_LENGTH = CDATA_START_TAG.length() + CDATA_END_TAG.length();

	private static final String CUSTOMER_OVERRIDDEN_PATH = "../../";
			
	private static final JAXBContext ROUTER_CONTEXT;
	private static final Schema ROUTER_SCHEMA;

	private static final JAXBContext CUSTOMER_CONTEXT;
	private static final Schema CUSTOMER_SCHEMA;

	private static final JAXBContext MODULE_CONTEXT;
	private static final Schema MODULE_SCHEMA;

	private static final JAXBContext DOCUMENT_CONTEXT;
	private static final Schema DOCUMENT_SCHEMA;

	private static final JAXBContext VIEW_CONTEXT;
	private static final Schema VIEW_SCHEMA;

	private static final JAXBContext ACTION_CONTEXT;
	private static final JAXBContext BIZLET_CONTEXT;
	private static final Schema BEHAVIOUR_SCHEMA;

	private static final JAXBContext SAIL_CONTEXT;
	private static final Schema SAIL_SCHEMA;
	/** Knows both SAIL roots: a scenario, and an automation on its own. */
	private static final JAXBContext SAIL_SCENARIO_CONTEXT;
	private static final JAXBContext SAIL_SUITE_CONTEXT;

	/** The context of an agent's task, {@code <task>}. */
	private static final JAXBContext TASK_CONTEXT;
	/** The schema of an agent's task, {@code task.xsd}. */
	private static final Schema TASK_SCHEMA;

	/**
	 * The root element of a SAIL document; see {@link XMLMetaData#sailRootOfString(String)}.
	 */
	public enum SAILRoot {
		/** A {@code <suite>}: unmarshal it with {@link XMLMetaData#unmarshalSAILSuiteString(String, String)}. */
		SUITE,
		/** A {@code <scenario>}: unmarshal it with {@link XMLMetaData#unmarshalSAILScenarioString(String)}. */
		SCENARIO,
		/**
		 * An {@code <automation>}: unmarshal it with {@link XMLMetaData#unmarshalSAILString(String)}, or as a scenario
		 * of one with {@link XMLMetaData#unmarshalSAILScenarioString(String)}.
		 */
		AUTOMATION
	}

	static {
		try {
			ROUTER_CONTEXT = JAXBContext.newInstance(Router.class);
			ROUTER_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/router.xsd");

			CUSTOMER_CONTEXT = JAXBContext.newInstance(CustomerMetaData.class);
			CUSTOMER_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/customer.xsd");

			MODULE_CONTEXT = JAXBContext.newInstance(ModuleMetaData.class);
			MODULE_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/module.xsd");

			DOCUMENT_CONTEXT = JAXBContext.newInstance(DocumentMetaData.class);
			DOCUMENT_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/document.xsd");

			VIEW_CONTEXT = JAXBContext.newInstance(ViewMetaData.class);
			VIEW_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/view.xsd");

			ACTION_CONTEXT = JAXBContext.newInstance(ActionMetaData.class);
			BIZLET_CONTEXT = JAXBContext.newInstance(BizletMetaData.class);
			BEHAVIOUR_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/behaviour.xsd");

			SAIL_CONTEXT = JAXBContext.newInstance(Automation.class);
			SAIL_SCENARIO_CONTEXT = JAXBContext.newInstance(Scenario.class, Automation.class);
			SAIL_SUITE_CONTEXT = JAXBContext.newInstance(Suite.class);
			SAIL_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/sail.xsd");

			TASK_CONTEXT = JAXBContext.newInstance(TaskMetaData.class);
			TASK_SCHEMA = getSchema(UtilImpl.getAbsoluteBasePath() + "schemas/task.xsd");
		}
		catch (Exception e) {
			throw new IllegalStateException("Could not initialize one of the metadata JAXB contexts", e);
		}
	}

	private XMLMetaData() {
		// prevent construction
	}

	public static @Nonnull String marshalRouter(@Nonnull Router router) {
		try {
			Marshaller marshaller = ROUTER_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION,
									ROUTER_NAMESPACE + " ../schemas/router.xsd");
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(router, sos);

			Document document = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(ROUTER_NAMESPACE);
			document.accept(visitor);
			return format(document);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal router", e);
		}
	}

	public static @Nonnull Router unmarshalRouterFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		File f = new File(file);
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = ROUTER_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(ROUTER_SCHEMA);
						Router result = (Router) unmarshaller.unmarshal(br);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal router at " + file, e);
		}
	}

	public static @Nonnull Router unmarshalRouterString(@Nonnull String xml) {
		try (StringReader sr = new StringReader(xml)) {
			Unmarshaller unmarshaller = ROUTER_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(ROUTER_SCHEMA);
			return (Router) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal router xml " + xml, e);
		}
	}

	public static @Nonnull String marshalCustomer(@Nonnull CustomerMetaData customer) {
		try {
			Marshaller marshaller = CUSTOMER_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION,
									CUSTOMER_NAMESPACE + " ../../schemas/customer.xsd");
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(customer, sos);

			Document document = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(CUSTOMER_NAMESPACE);
			document.accept(visitor);

			return format(document);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal customer " + customer.getName(), e);
		}
	}

	/**
	 * Writes the CustomerMetaData to a new customer.xml in the location of the
	 * specified directory. This will overwrite any existing file in that location with
	 * the same name as specified in the metadata.
	 *
	 * @param customer The customer to output to a file
	 * @param sourceDirectory The root source directory, e.g. <code>src/main/java</code>
	 */
	public static void marshalCustomer(@Nonnull CustomerMetaData customer, @Nonnull String sourceDirectory) {
		// NB Cannot use FileWriter in here as it doesn't work with UTF-8 properly on Linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		StringBuilder filePath = new StringBuilder(64);
		filePath.append(sourceDirectory);
		if (!sourceDirectory.endsWith("/") && !sourceDirectory.endsWith("\\")) {
			filePath.append('/');
		}
		filePath.append("customers/").append(customer.getName()).append('/');
		File file = new File(filePath.toString());
		file.mkdirs();
		filePath.append(customer.getName()).append(XML_SUFFIX);
		file = new File(filePath.toString());
		LOGGER.info("Attempting to write {}.xml to {}", customer.getName(), file.getAbsolutePath());

		try (FileOutputStream fos = new FileOutputStream(file)) {
			try (BufferedOutputStream bos = new BufferedOutputStream(fos)) {
				try (OutputStreamWriter osw = new OutputStreamWriter(bos, StandardCharsets.UTF_8)) {
					try (BufferedWriter bw = new BufferedWriter(osw)) {
						String contents = marshalCustomer(customer);
						bw.write(contents);
						bw.flush();
					}
				}
			}
		} 
		catch (Exception e) {
			throw new MetaDataException("Could not marshal customer at " + file.getPath(), e);
		}
	}

	public static @Nonnull CustomerMetaData unmarshalCustomerFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		File f = new File(file);
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = CUSTOMER_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(CUSTOMER_SCHEMA);
						CustomerMetaData result = (CustomerMetaData) unmarshaller.unmarshal(br);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal customer at " + file, e);
		}
	}

	public static @Nonnull CustomerMetaData unmarshalCustomerString(@Nonnull String xml) {
		try (StringReader sr = new StringReader(xml)) {
			Unmarshaller unmarshaller = CUSTOMER_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(CUSTOMER_SCHEMA);
			return (CustomerMetaData) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal customer xml " + xml, e);
		}
	}

	public static @Nonnull String marshalModule(@Nonnull ModuleMetaData module, boolean overridden) {
		try {
			Marshaller marshaller = MODULE_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION,
									(overridden ? 
										MODULE_NAMESPACE + " ../../../schemas/module.xsd" :
										MODULE_NAMESPACE + " ../../schemas/module.xsd"));
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(module, sos);

			Document document = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(MODULE_NAMESPACE);
			document.accept(visitor);
			
			return format(document);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal module " + module.getName(), e);
		}
	}

	/**
	 * Writes the ModuleMetaData to a new module.xml in the location of the
	 * specified directory. This will overwrite any existing file in that location with
	 * the same name as specified in the metadata.
	 * 
	 * The module will create it's own package directory if it doesn't already exist,
	 * and create a module.xml according to the <code>name</code> specified in the
	 * ModuleMetaData.
	 * 
	 * @param module The module to output to a file
	 * @param overridden Should be true if this module is a customer override, false otherwise
	 * @param modulesDirectory The root source modules directory, e.g. <code>src/main/java/modules</code>
	 */
	public static void marshalModule(@Nonnull ModuleMetaData module, boolean overridden, @Nonnull String modulesDirectory) {
		// NB Cannot use FileWriter in here as it doesn't work with UTF-8 properly on Linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		StringBuilder filePath = new StringBuilder(64);
		filePath.append(modulesDirectory);
		if (!modulesDirectory.endsWith("/") && !modulesDirectory.endsWith("\\")) {
			filePath.append('/');
		}
		filePath.append(module.getName()).append('/');
		File file = new File(filePath.toString());
		file.mkdirs();
		filePath.append(module.getName()).append(XML_SUFFIX);
		file = new File(filePath.toString());
		LOGGER.info("Attempting to write module.xml to {}", file.getAbsolutePath());

		try (FileOutputStream fos = new FileOutputStream(file)) {
			try (BufferedOutputStream bos = new BufferedOutputStream(fos)) {
				try (OutputStreamWriter osw = new OutputStreamWriter(bos, StandardCharsets.UTF_8)) {
					try (BufferedWriter bw = new BufferedWriter(osw)) {
						String contents = marshalModule(module, overridden);
						bw.write(contents);
						bw.flush();
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal document at " + file.getPath(), e);
		}
	}

	public static @Nonnull ModuleMetaData unmarshalModuleFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		File f = new File(file);
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = MODULE_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(MODULE_SCHEMA);
						ModuleMetaData result = (ModuleMetaData) unmarshaller.unmarshal(br);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal module at " + file, e);
		}
	}

	public static @Nonnull ModuleMetaData unmarshalModuleString(@Nonnull String xml) {
		try (StringReader sr = new StringReader(xml)) {
			Unmarshaller unmarshaller = MODULE_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(MODULE_SCHEMA);
			return (ModuleMetaData) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal module xml " + xml, e);
		}
	}

	public static @Nonnull String marshalDocument(@Nonnull DocumentMetaData document, boolean overridden) {
		try {
			Marshaller marshaller = DOCUMENT_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION,
					(overridden ? DOCUMENT_NAMESPACE + " ../../../../schemas/document.xsd"
							: DOCUMENT_NAMESPACE + " ../../../schemas/document.xsd"));
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(document, sos);

			Document doc = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(DOCUMENT_NAMESPACE);
			doc.accept(visitor);

			return format(doc);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal document " + document.getName(), e);
		}
	}

	/**
	 * Writes the DocumentMetaData to a new document.xml in the location of the
	 * specified file. This will overwrite any existing file in that location with
	 * the same name as specified in the metadata.
	 * 
	 * The document will create it's own package directory if it doesn't already exist,
	 * and create a document.xml according to the <code>name</code> specified in the
	 * DocumentMetaData.
	 * 
	 * @param document The document to output to a file
	 * @param overridden Should be true if this document is a customer override, false otherwise
	 * @param documentModuleDirectory The path to the module this document belongs to
	 */
	public static void marshalDocument(@Nonnull DocumentMetaData document, boolean overridden, @Nonnull String documentModuleDirectory) {
		// NB Cannot use FileWriter in here as it doesn't work with UTF-8 properly on Linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		StringBuilder filePath = new StringBuilder(64);
		filePath.append(documentModuleDirectory);
		if (!documentModuleDirectory.endsWith("/") && !documentModuleDirectory.endsWith("\\")) {
			filePath.append('/');
		}
		filePath.append(document.getName()).append('/');
		File file = new File(filePath.toString());
		file.mkdirs();
		filePath.append(document.getName()).append(XML_SUFFIX);
		file = new File(filePath.toString());
		LOGGER.info("Attempting to write document.xml to {}", file.getPath());

		try (FileOutputStream fos = new FileOutputStream(file)) {
			try (BufferedOutputStream bos = new BufferedOutputStream(fos)) {
				try (OutputStreamWriter osw = new OutputStreamWriter(bos, StandardCharsets.UTF_8)) {
					try (BufferedWriter bw = new BufferedWriter(osw)) {
						String contents = marshalDocument(document, overridden);
						bw.write(contents);
						bw.flush();
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal document at " + file.getPath(), e);
		}
	}

	public static @Nonnull DocumentMetaData unmarshalDocumentFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		File f = new File(file);
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = DOCUMENT_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(DOCUMENT_SCHEMA);
						DocumentMetaData result = (DocumentMetaData) unmarshaller.unmarshal(br);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal document at " + file, e);
		}
	}

	public static @Nonnull DocumentMetaData unmarshalDocumentString(@Nonnull String xml) {
		try (StringReader sr = new StringReader(xml)) {
			Unmarshaller unmarshaller = DOCUMENT_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(DOCUMENT_SCHEMA);
			return (DocumentMetaData) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal document xml " + xml, e);
		}
	}

	public static @Nonnull String marshalBizlet(@Nonnull BizletMetaData bizlet, boolean customerOverridden) {
		try {
			Marshaller marshaller = BIZLET_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			StringBuilder location = new StringBuilder(64);
			location.append(BEHAVIOUR_NAMESPACE).append(' ');
			if (customerOverridden) {
				location.append(CUSTOMER_OVERRIDDEN_PATH);
			}
			location.append("../../../../schemas/behaviour.xsd");
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION, location.toString());
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(bizlet, sos);

			Document document = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(BEHAVIOUR_NAMESPACE);
			document.accept(visitor);
			return format(document);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal bizlet", e);
		}
	}

	/**
	 * Writes the BizletMetaData to a new bizlet.xml in the location of the
	 * specified file. This will overwrite any existing bizlet file in that location.
	 * 
	 * The bizlet will create it's own package directory if it doesn't already exist.
	 * 
	 * @param bizlet The bizlet to output to a file
	 * @param customerOverridden Should be true if this bizlet is a customer override, false otherwise
	 * @param bizletDocumentDirectory The path to the document this bizlet belongs to
	 */
	public static void marshalBizlet(@Nonnull BizletMetaData bizlet, boolean customerOverridden, @Nonnull String bizletDocumentDirectory) {
		// NB Cannot use FileWriter in here as it doesn't work with UTF-8 properly on Linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		StringBuilder filePath = new StringBuilder(64);
		filePath.append(bizletDocumentDirectory);
		if ((! bizletDocumentDirectory.endsWith("/")) && (! bizletDocumentDirectory.endsWith("\\"))) {
			filePath.append('/');
		}
		File file = new File(filePath.toString());
		file.mkdirs();
		filePath.append(file.getName()).append("Bizlet.xml");
		file = new File(filePath.toString());
		LOGGER.info("Attempting to write bizlet.xml to {}", file.getPath());

		try (FileOutputStream fos = new FileOutputStream(file)) {
			try (BufferedOutputStream bos = new BufferedOutputStream(fos)) {
				try (OutputStreamWriter osw = new OutputStreamWriter(bos, StandardCharsets.UTF_8)) {
					try (BufferedWriter bw = new BufferedWriter(osw)) {
						String contents = marshalBizlet(bizlet, customerOverridden);
						bw.write(contents);
						bw.flush();
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal bizlet at " + file.getPath(), e);
		}
	}
	
	public static @Nonnull BizletMetaData unmarshalBizletFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		File f = new File(file);
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = BIZLET_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(BEHAVIOUR_SCHEMA);
						BizletMetaData result = (BizletMetaData) unmarshaller.unmarshal(br);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal bizlet at " + file, e);
		}
	}

	public static @Nonnull BizletMetaData unmarshalBizletString(@Nonnull String xml) {
		try (StringReader sr = new StringReader(xml)) {
			Unmarshaller unmarshaller = BIZLET_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(BEHAVIOUR_SCHEMA);
			return (BizletMetaData) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal bizlet xml " + xml, e);
		}
	}

	public static @Nonnull String marshalAction(@Nonnull ActionMetaData action, boolean customerOverridden) {
		try {
			Marshaller marshaller = ACTION_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			StringBuilder location = new StringBuilder(64);
			location.append(BEHAVIOUR_NAMESPACE).append(' ');
			if (customerOverridden) {
				location.append(CUSTOMER_OVERRIDDEN_PATH);
			}
			location.append("../../../../schemas/behaviour.xsd");
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION, location.toString());
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(action, sos);

			Document document = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(BEHAVIOUR_NAMESPACE);
			document.accept(visitor);
			return format(document);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal " + action.getName() + " action", e);
		}
	}

	/**
	 * Writes the ActionMetaData to a new action.xml in the location of the
	 * specified file. This will overwrite any existing file in that location with
	 * the same name as specified in the metadata.
	 * 
	 * The action will create it's own package directory if it doesn't already exist,
	 * and create an action.xml according to the <code>name</code> specified in the
	 * ActionMetaData.
	 * 
	 * @param action The action to output to a file
	 * @param customerOverridden Should be true if this action is a customer override, false otherwise
	 * @param actionDocumentDirectory The path to the document this action belongs to
	 */
	public static void marshalAction(@Nonnull ActionMetaData action, boolean customerOverridden, @Nonnull String actionDocumentDirectory) {
		// NB Cannot use FileWriter in here as it doesn't work with UTF-8 properly on Linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		StringBuilder filePath = new StringBuilder(64);
		filePath.append(actionDocumentDirectory);
		if ((! actionDocumentDirectory.endsWith("/")) && (! actionDocumentDirectory.endsWith("\\"))) {
			filePath.append('/');
		}
		filePath.append("actions/");
		File file = new File(filePath.toString());
		file.mkdirs();
		filePath.append(action.getName()).append(XML_SUFFIX);
		file = new File(filePath.toString());
		LOGGER.info("Attempting to write action.xml to {}", file.getPath());

		try (FileOutputStream fos = new FileOutputStream(file)) {
			try (BufferedOutputStream bos = new BufferedOutputStream(fos)) {
				try (OutputStreamWriter osw = new OutputStreamWriter(bos, StandardCharsets.UTF_8)) {
					try (BufferedWriter bw = new BufferedWriter(osw)) {
						String contents = marshalAction(action, customerOverridden);
						bw.write(contents);
						bw.flush();
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal action at " + file.getPath(), e);
		}
	}
	
	public static @Nonnull ActionMetaData unmarshalActionFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		File f = new File(file);
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = ACTION_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(BEHAVIOUR_SCHEMA);
						ActionMetaData result = (ActionMetaData) unmarshaller.unmarshal(br);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal action at " + file, e);
		}
	}

	public static @Nonnull ActionMetaData unmarshalActionString(@Nonnull String xml) {
		try (StringReader sr = new StringReader(xml)) {
			Unmarshaller unmarshaller = ACTION_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(BEHAVIOUR_SCHEMA);
			return (ActionMetaData) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal action xml " + xml, e);
		}
	}

	/**
	 * Marshals an agent's task to XML, with the schema location of a task file under {@code modules/<module>/tasks/}
	 * (or a customer's override of one).
	 *
	 * @param task	the task; never {@code null}
	 * @param customerOverridden	{@code true} for a task file under
	 * 								{@code customers/<customer>/modules/<module>/tasks/}
	 * @return	the XML; never {@code null}
	 * @throws MetaDataException	if the task cannot be marshalled
	 */
	public static @Nonnull String marshalTask(@Nonnull TaskMetaData task, boolean customerOverridden) {
		try {
			Marshaller marshaller = TASK_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			StringBuilder location = new StringBuilder(64);
			location.append(TASK_NAMESPACE).append(' ');
			if (customerOverridden) {
				location.append(CUSTOMER_OVERRIDDEN_PATH);
			}
			location.append("../../../schemas/task.xsd");
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION, location.toString());
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(task, sos);

			Document document = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(TASK_NAMESPACE);
			document.accept(visitor);
			return format(document);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal " + task.getName() + " task", e);
		}
	}

	/**
	 * Unmarshals an agent's task file, validated against {@code task.xsd}, and stamps it with the file's last-modified
	 * time.
	 *
	 * @param file	the file's path; never {@code null}
	 * @return	the task; never {@code null}
	 * @throws MetaDataException	if the file cannot be read, or is not valid against {@code task.xsd}; the message
	 * 								lists every problem with its line and column
	 */
	public static @Nonnull TaskMetaData unmarshalTaskFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		File f = new File(file);
		List<String> problems = new ArrayList<>();
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						TaskMetaData result = unmarshalTask(br, problems);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal task at " + file + problems(problems), e);
		}
	}

	/**
	 * Unmarshals an agent's task from XML, such as a saved task's, validated against {@code task.xsd}.
	 *
	 * @param xml	the XML; never {@code null}
	 * @return	the task; never {@code null}
	 * @throws MetaDataException	if the XML is not valid against {@code task.xsd}; the message lists every problem
	 * 								with its line and column
	 */
	public static @Nonnull TaskMetaData unmarshalTaskString(@Nonnull String xml) {
		List<String> problems = new ArrayList<>();
		try (StringReader sr = new StringReader(xml)) {
			return unmarshalTask(sr, problems);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal task xml " + xml + problems(problems), e);
		}
	}

	/**
	 * Unmarshals a task validated against {@code task.xsd}, going on past a schema error so that every problem is
	 * listed, and failing when there was one. XML that is not well formed stops at its first problem.
	 *
	 * @param reader	the XML
	 * @param problems	receives each problem, with its line and column
	 * @return	the task
	 * @throws JAXBException	if the XML cannot be read, or is not valid against {@code task.xsd}
	 */
	private static @Nonnull TaskMetaData unmarshalTask(@Nonnull Reader reader, @Nonnull List<String> problems) throws JAXBException {
		Unmarshaller unmarshaller = TASK_CONTEXT.createUnmarshaller();
		unmarshaller.setSchema(TASK_SCHEMA);
		unmarshaller.setEventHandler(event -> {
			ValidationEventLocator locator = event.getLocator();
			problems.add((locator == null) ?
							event.getMessage() :
							"line " + locator.getLineNumber() + ", column " + locator.getColumnNumber() + ": " + event.getMessage());
			// JAXB reports a schema error as fatal; go on so every problem is listed, as one is enough to fail
			return true;
		});
		TaskMetaData result = (TaskMetaData) unmarshaller.unmarshal(reader);
		if (! problems.isEmpty()) {
			throw new JAXBException("The task is not valid against task.xsd");
		}
		return result;
	}

	/**
	 * Lists a task's schema problems for a failure's message.
	 *
	 * @param problems	the problems; may be empty
	 * @return	{@code ": "} and the problems, separated by {@code "; "}, or an empty string for none
	 */
	private static @Nonnull String problems(@Nonnull List<String> problems) {
		return problems.isEmpty() ? "" : ": " + String.join("; ", problems);
	}

	public static @Nonnull String marshalView(@Nonnull ViewMetaData view, boolean customerOverridden, boolean uxuiOverridden) {
		try {
			Marshaller marshaller = VIEW_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			StringBuilder location = new StringBuilder(64);
			location.append(VIEW_NAMESPACE).append(' ');
			if (customerOverridden) {
				location.append(CUSTOMER_OVERRIDDEN_PATH);
			}
			if (uxuiOverridden) {
				location.append("../");
			}
			location.append("../../../../schemas/view.xsd");
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION, location.toString());
			StringWriter sos = new StringWriter(1024);
			marshaller.marshal(view, sos);

			Document document = SecureDom4j.newSAXReader().read(new StringReader(sos.toString()));
			Visitor visitor = new JAXBFixingVisitor(VIEW_NAMESPACE);
			document.accept(visitor);
			return format(document);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal " + view.getName() + " view", e);
		}
	}

	/**
	 * Writes the ViewMetaData to a new view.xml in the location of the
	 * specified file. This will overwrite any existing file in that location with
	 * the same name as specified in the metadata.
	 * 
	 * The view will create it's own package directory if it doesn't already exist,
	 * and create a view.xml according to the <code>name</code> specified in the
	 * ViewMetaData.
	 * 
	 * @param view The view to output to a file
	 * @param customerOverridden Should be true if this view is a customer override, false otherwise
	 * @param uxuiOverridden Should be true if this view is an Ux/UI override, false otherwise
	 * @param viewDocumentDirectory The path to the document this view belongs to
	 */
	public static void marshalView(@Nonnull ViewMetaData view, boolean customerOverridden, boolean uxuiOverridden, @Nonnull String viewDocumentDirectory) {
		// NB Cannot use FileWriter in here as it doesn't work with UTF-8 properly on Linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		StringBuilder filePath = new StringBuilder(64);
		filePath.append(viewDocumentDirectory);
		if ((! viewDocumentDirectory.endsWith("/")) && (! viewDocumentDirectory.endsWith("\\"))) {
			filePath.append('/');
		}
		filePath.append("views/");
		File file = new File(filePath.toString());
		file.mkdirs();
		filePath.append(view.getName()).append(XML_SUFFIX);
		file = new File(filePath.toString());
		LOGGER.info("Attempting to write view.xml to {}", file.getPath());

		try (FileOutputStream fos = new FileOutputStream(file)) {
			try (BufferedOutputStream bos = new BufferedOutputStream(fos)) {
				try (OutputStreamWriter osw = new OutputStreamWriter(bos, StandardCharsets.UTF_8)) {
					try (BufferedWriter bw = new BufferedWriter(osw)) {
						String contents = marshalView(view, customerOverridden, uxuiOverridden);
						bw.write(contents);
						bw.flush();
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal view at " + file.getPath(), e);
		}
	}
	
	public static @Nonnull ViewMetaData unmarshalViewFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		File f = new File(file);
		try (FileInputStream fis = new FileInputStream(f)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = VIEW_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(VIEW_SCHEMA);
						ViewMetaData result = (ViewMetaData) unmarshaller.unmarshal(br);
						result.setLastModifiedMillis(f.lastModified());
						return result;
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal view at " + file, e);
		}
	}

	public static @Nonnull ViewMetaData unmarshalViewString(@Nonnull String xml) {
		try (StringReader sr = new StringReader(xml)) {
			Unmarshaller unmarshaller = VIEW_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(VIEW_SCHEMA);
			return (ViewMetaData) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal view xml " + xml, e);
		}
	}

	public static @Nonnull String marshalSAIL(@Nonnull Automation automation) {
		try {
			Marshaller marshaller = SAIL_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION,
									SAIL_NAMESPACE + " http://www.skyve.org/xml/sail.xsd");
			marshaller.setSchema(SAIL_SCHEMA);
			// Marshal straight into dom4j (as SAX events), not through text: JAXB writes a tab in an attribute value as
			// is, which re-parsing the text would turn into a space
			DocumentResult dom4j = new DocumentResult();
			marshaller.marshal(automation, dom4j);

			Document document = dom4j.getDocument();
			Visitor visitor = new JAXBFixingVisitor(VIEW_NAMESPACE);
			document.accept(visitor);
			// A step's value can hold new lines (a text area's lines), which must survive being read back
			return format(document, true);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal SAIL", e);
		}
	}

	public static @Nonnull Automation unmarshalSAILFile(@Nonnull String file) {
		// NB Cannot use FileReader in here as it doesn't work with UTF-8 properly on linux.
		// We need to specifically mention UTF-8 to get this to happen in the adapter abomination below
		try (FileInputStream fis = new FileInputStream(file)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						Unmarshaller unmarshaller = SAIL_CONTEXT.createUnmarshaller();
						unmarshaller.setSchema(SAIL_SCHEMA);
						return (Automation) unmarshaller.unmarshal(br);
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal SAIL at " + file, e);
		}
	}

	public static @Nonnull Automation unmarshalSAILString(@Nonnull String sail) {
		try (StringReader sr = new StringReader(sail)) {
			Unmarshaller unmarshaller = SAIL_CONTEXT.createUnmarshaller();
			unmarshaller.setSchema(SAIL_SCHEMA);
			return (Automation) unmarshaller.unmarshal(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal SAIL " + sail, e);
		}
	}

	/**
	 * Marshals a SAIL scenario (several automations in one {@code <scenario>} document).
	 *
	 * @param scenario	the scenario
	 * @return the XML
	 * @throws MetaDataException	if the scenario cannot be marshalled, or is not valid against sail.xsd
	 */
	public static @Nonnull String marshalSAILScenario(@Nonnull Scenario scenario) {
		try {
			Marshaller marshaller = SAIL_SCENARIO_CONTEXT.createMarshaller();
			marshaller.setProperty(Marshaller.JAXB_FORMATTED_OUTPUT, Boolean.FALSE);
			marshaller.setProperty(Marshaller.JAXB_SCHEMA_LOCATION,
									SAIL_NAMESPACE + " http://www.skyve.org/xml/sail.xsd");
			marshaller.setSchema(SAIL_SCHEMA);
			// As marshalSAIL: straight into dom4j, so that tabs in attribute values survive
			DocumentResult dom4j = new DocumentResult();
			marshaller.marshal(scenario, dom4j);

			Document document = dom4j.getDocument();
			Visitor visitor = new JAXBFixingVisitor(VIEW_NAMESPACE);
			document.accept(visitor);
			return format(document, true);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not marshal SAIL scenario", e);
		}
	}

	/**
	 * Unmarshals a SAIL file whose root is a {@code <scenario>} (several automations) or a single {@code <automation>},
	 * which is returned as a scenario of one.
	 *
	 * @param file	the file's path
	 * @return the scenario
	 * @throws MetaDataException	if the file cannot be read, or is not valid against sail.xsd
	 */
	public static @Nonnull Scenario unmarshalSAILScenarioFile(@Nonnull String file) {
		// As unmarshalSAILFile: read as UTF-8 explicitly
		try (FileInputStream fis = new FileInputStream(file)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						return scenario(unmarshalSAILScenario(br));
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal SAIL at " + file, e);
		}
	}

	/**
	 * Unmarshals SAIL whose root is a {@code <scenario>} (several automations) or a single {@code <automation>},
	 * which is returned as a scenario of one.
	 *
	 * @param sail	the XML
	 * @return the scenario
	 * @throws MetaDataException	if the XML is not valid against sail.xsd
	 */
	public static @Nonnull Scenario unmarshalSAILScenarioString(@Nonnull String sail) {
		try (StringReader sr = new StringReader(sail)) {
			return scenario(unmarshalSAILScenario(sr));
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal SAIL " + sail, e);
		}
	}

	private static @Nonnull Object unmarshalSAILScenario(@Nonnull Reader reader) throws JAXBException {
		Unmarshaller unmarshaller = SAIL_SCENARIO_CONTEXT.createUnmarshaller();
		unmarshaller.setSchema(SAIL_SCHEMA);
		return unmarshaller.unmarshal(reader);
	}

	private static @Nonnull Scenario scenario(@Nonnull Object root) {
		if (root instanceof Scenario scenario) {
			return scenario;
		}
		Scenario result = new Scenario();
		result.getAutomations().add((Automation) root);
		return result;
	}

	/**
	 * Unmarshals a SAIL file whose root is a {@code <suite>}, and validates it with {@link Suite#validate(String)}.
	 *
	 * @param file	the file's path, which also names the suite in messages
	 * @return the valid suite
	 * @throws MetaDataException	if the file cannot be read, is not valid against sail.xsd, or the suite is not
	 * 								valid (the message names the suite and the member at fault)
	 */
	public static @Nonnull Suite unmarshalSAILSuiteFile(@Nonnull String file) {
		Suite result;
		// As unmarshalSAILFile: read as UTF-8 explicitly
		try (FileInputStream fis = new FileInputStream(file)) {
			try (BufferedInputStream bis = new BufferedInputStream(fis)) {
				try (InputStreamReader isr = new InputStreamReader(bis, StandardCharsets.UTF_8)) {
					try (BufferedReader br = new BufferedReader(isr)) {
						result = unmarshalSAILSuite(br);
					}
				}
			}
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal SAIL suite at " + file, e);
		}
		// outside the try, so that a validation message is not wrapped
		result.validate(file);
		return result;
	}

	/**
	 * Unmarshals SAIL whose root is a {@code <suite>}, and validates it with {@link Suite#validate(String)}.
	 *
	 * @param sail	the XML
	 * @param name	the suite's name for messages, usually its classpath resource or file
	 * @return the valid suite
	 * @throws MetaDataException	if the XML is not valid against sail.xsd, or the suite is not valid (the message
	 * 								names the suite and the member at fault)
	 */
	public static @Nonnull Suite unmarshalSAILSuiteString(@Nonnull String sail, @Nonnull String name) {
		Suite result;
		try (StringReader sr = new StringReader(sail)) {
			result = unmarshalSAILSuite(sr);
		}
		catch (Exception e) {
			throw new MetaDataException("Could not unmarshal SAIL suite " + name, e);
		}
		result.validate(name);
		return result;
	}

	/**
	 * Unmarshals a {@code <suite>} validated against sail.xsd; {@link Suite#validate(String)} is left to the caller.
	 */
	private static @Nonnull Suite unmarshalSAILSuite(@Nonnull Reader reader) throws JAXBException {
		Unmarshaller unmarshaller = SAIL_SUITE_CONTEXT.createUnmarshaller();
		unmarshaller.setSchema(SAIL_SCHEMA);
		return (Suite) unmarshaller.unmarshal(reader);
	}

	/**
	 * Returns the root element of a SAIL document, so that a generic runner can unmarshal a suite, a scenario or an
	 * automation with the right method. Reads only up to the root element; the document is not validated.
	 *
	 * @param sail	the XML
	 * @return the root
	 * @throws MetaDataException	if the XML is not well formed up to its root, or its root is not a SAIL
	 * 								{@code <suite>}, {@code <scenario>} or {@code <automation>}
	 */
	public static @Nonnull SAILRoot sailRootOfString(@Nonnull String sail) {
		try (StringReader sr = new StringReader(sail)) {
			return sailRoot(sr, "(string)");
		}
	}

	/**
	 * Returns the root element of a SAIL file; see {@link #sailRootOfString(String)}.
	 *
	 * @param file	the file's path
	 * @return the root
	 * @throws MetaDataException	if the file cannot be read, is not well formed up to its root, or its root is not a
	 * 								SAIL {@code <suite>}, {@code <scenario>} or {@code <automation>}
	 */
	public static @Nonnull SAILRoot sailRootOfFile(@Nonnull String file) {
		try (FileInputStream fis = new FileInputStream(file)) {
			try (InputStreamReader isr = new InputStreamReader(fis, StandardCharsets.UTF_8)) {
				return sailRoot(isr, file);
			}
		}
		catch (IOException e) {
			throw new MetaDataException("Could not read SAIL at " + file, e);
		}
	}

	/**
	 * Reads a SAIL document's root element, naming the document in messages; it does not close the reader.
	 */
	private static @Nonnull SAILRoot sailRoot(@Nonnull Reader reader, @Nonnull String name) {
		try {
			XMLInputFactory factory = XMLInputFactory.newFactory();
			// No DTDs or external entities: only the root element is wanted
			factory.setProperty(XMLInputFactory.SUPPORT_DTD, Boolean.FALSE);
			factory.setProperty(XMLInputFactory.IS_SUPPORTING_EXTERNAL_ENTITIES, Boolean.FALSE);
			// Not closed: it holds no resource of its own, and the caller closes the reader
			XMLStreamReader xml = factory.createXMLStreamReader(reader);
			// Skip to the root, past any declaration, comments, processing instructions, DOCTYPE and white space;
			// a document without a root throws instead of ending
			while (xml.next() != XMLStreamConstants.START_ELEMENT) {
				// skip
			}
			String namespace = xml.getNamespaceURI();
			String element = xml.getLocalName();
			if (SAIL_NAMESPACE.equals(namespace)) {
				switch (element) {
					case "suite":
						return SAILRoot.SUITE;
					case "scenario":
						return SAILRoot.SCENARIO;
					case "automation":
						return SAILRoot.AUTOMATION;
					default:
						break;
				}
			}
			String ns = (namespace == null) ? XMLConstants.NULL_NS_URI : namespace;
			throw new MetaDataException("SAIL " + name + " has root {" + ns + "}" + element +
											", not a <suite>, <scenario> or <automation> in " + SAIL_NAMESPACE);
		}
		catch (XMLStreamException e) {
			throw new MetaDataException("Could not read the root element of SAIL " + name, e);
		}
	}

	/**
	 * Preferred XML attribute order, sampled from the admin module and completed with
	 * other bundled metadata. Edit one entry to reorder an element; unlisted
	 * attributes and elements follow alphabetic order. Namespace declarations and
	 * schema locations keep their existing root placement.
	 */
	@SuppressWarnings("java:S1192") // Attribute names intentionally repeat across element-specific order lists.
	private static final Map<String, List<String>> ATTRIBUTE_ORDER = Map.<String, List<String>>ofEntries(
			Map.entry("behaviour:action", List.of("name")),
			Map.entry("behaviour:forEach", List.of("binding", "var", "max")),
			Map.entry("behaviour:set", List.of("binding", "expression")),
			Map.entry("common:property", List.of("key")),
			Map.entry("document:association", List.of("name", "type", "embeddedColumnsPrefix", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:bizKey", List.of("expression", "sensitivity")),
			Map.entry("document:boolean", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:class", List.of("name", "className")),
			Map.entry("document:collection", List.of("name", "type", "ordered", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:colour", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:condition", List.of("name", "usage")),
			Map.entry("document:constraint", List.of("name", "scope", "description")),
			Map.entry("document:content", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:date", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:dateTime", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:decimal10", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:decimal2", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:decimal5", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:document", List.of("name")),
			Map.entry("document:dynamic", List.of("bizletClassName", "dataFactoryClassName")),
			Map.entry("document:enum", List.of("name", "required", "documentRef", "attributeRef", "moduleRef", "typeName", "implementingEnumClassName", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:extends", List.of("document")),
			Map.entry("document:format", List.of("mask", "case")),
			Map.entry("document:geometry", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:id", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:image", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:integer", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:inverseMany", List.of("name", "cascade", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:inverseOne", List.of("name", "cascade", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:longInteger", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:markup", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:memo", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:order", List.of("by", "sort")),
			Map.entry("document:parentDocument", List.of("databaseIndex")),
			Map.entry("document:persistent", List.of("name", "schema", "catalog", "strategy", "discriminator")),
			Map.entry("document:text", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:time", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:timestamp", List.of("name", "required", "persistent", "sensitivity", "trackChanges", "audited", "usage", "deprecated")),
			Map.entry("document:unique", List.of("name", "description")),
			Map.entry("document:validator", List.of("type", "min", "max", "precision", "regularExpression", "validationMessage")),
			Map.entry("document:value", List.of("name", "code", "description")),
			Map.entry("module:action", List.of("name")),
			Map.entry("module:bizQL", List.of("name", "timeoutInSeconds")),
			Map.entry("module:bizQLImport", List.of("name", "moduleRef", "ref")),
			Map.entry("module:calendar", List.of("name", "document", "query", "model", "startBinding", "endBinding")),
			Map.entry("module:column", List.of("binding", "displayName", "sortOrder", "pixelWidth", "hidden", "escape", "sanitise", "sortable", "filterable", "editable", "alignment", "formatter", "customFormatter")),
			Map.entry("module:content", List.of("binding", "displayName", "display", "emptyThumbnailRelativeFile", "sortOrder", "pixelWidth", "pixelHeight", "hidden", "alignment")),
			Map.entry("module:contentAccess", List.of("document", "binding")),
			Map.entry("module:contentPermission", List.of("attribute")),
			Map.entry("module:document", List.of("name", "moduleRef", "ref", "defaultQueryName", "permission")),
			Map.entry("module:documentAggregateAccess", List.of("document")),
			Map.entry("module:dynamicImageAccess", List.of("document", "image")),
			Map.entry("module:edit", List.of("name", "document")),
			Map.entry("module:group", List.of("name")),
			Map.entry("module:job", List.of("name", "displayName", "description", "className")),
			Map.entry("module:link", List.of("name", "href")),
			Map.entry("module:list", List.of("name", "document", "query", "model", "autoPopulate")),
			Map.entry("module:map", List.of("name", "document", "query", "model", "geometryBinding", "refreshTimeInSeconds", "showRefreshControls")),
			Map.entry("module:modelAggregateAccess", List.of("document", "model")),
			Map.entry("module:module", List.of("name", "title", "formLabelLayout", "prototype")),
			Map.entry("module:previousCompleteAccess", List.of("document", "binding")),
			Map.entry("module:query", List.of("name", "documentName", "aggregate", "timeoutInSeconds", "polymorphic")),
			Map.entry("module:queryAggregateAccess", List.of("query")),
			Map.entry("module:queryImport", List.of("name", "moduleRef", "ref")),
			Map.entry("module:reportAccess", List.of("module", "document", "report")),
			Map.entry("module:role", List.of("name")),
			Map.entry("module:singularAccess", List.of("document")),
			Map.entry("module:sql", List.of("name", "timeoutInSeconds")),
			Map.entry("module:sqlImport", List.of("name", "moduleRef", "ref")),
			Map.entry("module:tree", List.of("name", "document", "query", "model", "autoPopulate")),
			Map.entry("module:uxui", List.of("name")),
			Map.entry("router:criteria", List.of("webAction", "module", "document")),
			Map.entry("router:route", List.of("outcome")),
			Map.entry("router:uxui", List.of("name")),
			Map.entry("task:action", List.of("name", "confirmed")),
			Map.entry("task:add", List.of("binding", "variable")),
			Map.entry("task:find", List.of("binding", "search", "module", "document", "query", "variable")),
			Map.entry("task:forEach", List.of("input", "variable", "binding", "var", "max")),
			Map.entry("task:get", List.of("binding", "variable")),
			Map.entry("task:input", List.of("name", "module", "document", "attribute", "type", "required", "default", "group", "label", "help", "max")),
			Map.entry("task:new", List.of("module", "document")),
			Map.entry("task:open", List.of("module", "document", "bizId")),
			Map.entry("task:output", List.of("name", "module", "document", "attribute", "type", "label", "help")),
			Map.entry("task:remove", List.of("binding", "row")),
			Map.entry("task:result", List.of("output", "variable")),
			Map.entry("task:select", List.of("binding", "row")),
			Map.entry("task:set", List.of("grid", "row", "binding", "expression")),
			Map.entry("task:task", List.of("name", "effect", "confirm", "surface")),
			Map.entry("task:unresolved", List.of("step", "reason")),
			Map.entry("task:where", List.of("column", "op", "expression")),
			Map.entry("task:with", List.of("input", "expression")),
			Map.entry("task:zoomIn", List.of("binding", "row")),
			Map.entry("view:action", List.of("name", "className", "displayName", "escapeDisplayName", "clientValidation", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:actionReference", List.of("action")),
			Map.entry("view:actions", List.of("widgetId")),
			Map.entry("view:blurb", List.of("textAlignment", "escape", "sanitise", "invisible", "visible", "pixelWidth", "pixelHeight")),
			Map.entry("view:boundColumn", List.of("binding", "title", "escapeTitle", "alignment", "escape", "sanitise", "editable", "formatter", "customFormatter", "pixelWidth")),
			Map.entry("view:button", List.of("action", "show", "pixelWidth", "pixelHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:cancel", List.of("name", "displayName", "escapeDisplayName", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:chart", List.of("type", "modelName", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:checkBox", List.of("binding", "triState", "disabled", "enabled", "invisible", "visible", "pixelWidth", "pixelHeight")),
			Map.entry("view:column", List.of("filterable", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth")),
			Map.entry("view:combo", List.of("binding", "disabled", "enabled", "invisible", "visible", "pixelWidth")),
			Map.entry("view:comparison", List.of("binding", "modelName", "editable", "disabled", "enabled", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:component", List.of("name", "binding", "module", "document", "widgetId", "invisible", "visible")),
			Map.entry("view:containerColumn", List.of("title", "escapeTitle", "alignment", "pixelWidth")),
			Map.entry("view:content", List.of("binding", "display", "capture", "editable", "showMarkup", "disabled", "enabled", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:contentSignature", List.of("binding", "rgbHexBackgroundColour", "rgbHexForegroundColour", "disabled", "enabled", "invisible", "visible", "pixelWidth", "pixelHeight")),
			Map.entry("view:dataGrid", List.of("binding", "title", "escapeTitle", "selectedIdBinding", "inline", "editable", "wrap", "disabled", "enabled", "invisible", "visible", "disableAdd", "enableAdd", "disableZoom", "enableZoom", "disableEdit", "enableEdit", "disableRemove", "enableRemove", "showAdd", "showZoom", "showEdit", "showRemove", "showDeselect", "widgetId", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:dataRepeater", List.of("binding", "title", "escapeTitle", "showColumnHeaders", "showGrid", "widgetId", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:default", List.of("binding")),
			Map.entry("view:delete", List.of("name", "displayName", "escapeDisplayName", "clientValidation", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:dialogButton", List.of("dialogName", "command", "displayName", "escapeDisplayName", "modalDialog", "disabled", "enabled", "invisible", "visible", "dialogWidth", "dialogHeight")),
			Map.entry("view:download", List.of("name", "className", "displayName", "escapeDisplayName", "clientValidation", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:export", List.of("name", "className", "displayName", "escapeDisplayName", "clientValidation", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:filterParameter", List.of("filterBinding", "operator", "value", "valueBinding")),
			Map.entry("view:form", List.of("defaultLabelAlign", "labelLayout", "border", "borderTitle", "escapeBorderTitle", "collapsible", "widgetId", "disabled", "enabled", "invisible", "visible", "pixelWidth", "percentageWidth", "responsiveWidth", "sm", "md", "lg", "xl", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:geometry", List.of("binding", "type", "disabled", "enabled", "invisible", "visible", "pixelWidth")),
			Map.entry("view:geometryMap", List.of("binding", "type", "disabled", "enabled", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:hbox", List.of( "verticalAlignment", "horizontalAlignment", "shrinkWrap", "pixelPadding", "pixelMemberPadding",  "widgetId", "collapsible", "border", "borderTitle", "escapeBorderTitle", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:html", List.of("binding", "mentionMarkers", "sanitise", "disabled", "enabled", "invisible", "visible", "pixelWidth", "pixelHeight")),
			Map.entry("view:import", List.of("name", "className", "displayName", "escapeDisplayName", "clientValidation", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:item", List.of("colspan", "rowspan", "align", "required", "requiredMessage", "escapeRequiredMessage", "label", "escapeLabel", "showLabel", "labelAlign", "help", "escapeHelp", "showHelp")),
			Map.entry("view:label", List.of("binding", "value", "for", "formatted", "textAlignment", "escape", "sanitise", "pixelWidth", "pixelHeight", "invisible", "visible")),
			Map.entry("view:link", List.of("value", "escapeValue", "invisible", "visible", "pixelWidth")),
			Map.entry("view:listGrid", List.of("query", "model", "title", "escapeTitle", "continueConversation", "selectedIdBinding", "autoPopulate", "disableAdd", "enableAdd", "disableZoom", "enableZoom", "disableEdit", "enableEdit", "disableRemove", "enableRemove", "showAdd", "showZoom", "showEdit", "showRemove", "showDeselect", "showExport", "showChart", "showFilter", "showSummary", "showSnap", "showTag", "showFlag", "postRefresh", "disabled", "enabled", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:listMembership", List.of("binding", "candidatesHeading", "escapeCandidatesHeading", "membersHeading", "escapeMembersHeading", "disabled", "enabled", "invisible", "visible", "pixelWidth", "minPixelHeight")),
			Map.entry("view:listRepeater", List.of("query", "model", "title", "escapeTitle", "showColumnHeaders", "showGrid", "postRefresh", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:lookupDescription", List.of("binding", "descriptionBinding", "query", "model", "editable", "disableEdit", "enableEdit", "disableAdd", "enableAdd", "disableClear", "enableClear", "disablePick", "enablePick", "disabled", "enabled", "invisible", "visible", "pixelWidth")),
			Map.entry("view:map", List.of("modelName", "loading", "refreshTimeInSeconds", "showRefreshControls", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:name", List.of("fromComponent", "mappedTo")),
			Map.entry("view:ok", List.of("name", "displayName", "escapeDisplayName", "clientValidation", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:parameter", List.of("name", "value", "valueBinding", "fromBinding", "boundTo")),
			Map.entry("view:password", List.of("binding", "disabled", "enabled", "invisible", "visible", "pixelWidth")),
			Map.entry("view:radio", List.of("binding", "vertical", "disabled", "enabled", "invisible", "visible", "pixelWidth")),
			Map.entry("view:rerender", List.of("clientValidation")),
			Map.entry("view:resourceReference", List.of("relativeFile")),
			Map.entry("view:richText", List.of("binding", "disabled", "enabled", "invisible", "visible", "pixelWidth", "pixelHeight", "minPixelHeight", "maxPixelHeight", "sanitise")),
			Map.entry("view:save", List.of("name", "displayName", "escapeDisplayName", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible", "inActionPanel", "show", "clientValidation")),
			Map.entry("view:server", List.of("action")),
			Map.entry("view:sidebar", List.of("floatingPixelWidth", "floatingPixelWidthBreakpoint", "widgetId", "invisible", "visible", "pixelWidth", "percentageWidth", "responsiveWidth")),
			Map.entry("view:slider", List.of("binding", "vertical", "min", "max", "numberOfDiscreteValues", "roundingPrecision", "disabled", "enabled", "invisible", "visible", "pixelWidth", "pixelHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:spacer", List.of("pixelWidth", "pixelHeight", "invisible", "visible")),
			Map.entry("view:spinner", List.of("binding", "min", "max", "step", "editable", "keyboardType", "complete", "disabled", "enabled", "invisible", "visible", "pixelWidth")),
			Map.entry("view:staticImage", List.of("relativeFile", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:tab", List.of("title", "escapeTitle", "icon16x16RelativeFileName", "iconStyleClass", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:tabPane", List.of("selectedTabIndexBinding", "disabled", "enabled", "invisible", "visible", "widgetId", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:textArea", List.of("binding", "wrap", "editable", "keyboardType", "disabled", "enabled", "invisible", "visible", "pixelWidth", "pixelHeight", "minPixelHeight")),
			Map.entry("view:textField", List.of("binding", "editable", "keyboardType", "complete", "disabled", "enabled", "invisible", "visible", "pixelWidth")),
			Map.entry("view:treeGrid", List.of("query", "model", "title", "escapeTitle", "rootIdBinding", "continueConversation", "autoPopulate", "selectedIdBinding", "postRefresh", "disableAdd", "enableAdd", "disableZoom", "enableZoom", "disableEdit", "enableEdit", "disableRemove", "enableRemove", "showAdd", "showZoom", "showEdit", "showRemove", "showDeselect", "showExport", "showChart", "showFilter", "showSummary", "showSnap", "showTag", "showFlag", "disabled", "enabled", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:upload", List.of("name", "className", "displayName", "escapeDisplayName", "capture", "clientValidation", "inActionPanel", "show", "toolTip", "escapeToolTip", "relativeIconFileName", "iconStyleClass", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible")),
			Map.entry("view:vbox", List.of("border", "borderTitle", "escapeBorderTitle", "pixelPadding", "pixelMemberPadding", "horizontalAlignment", "verticalAlignment", "shrinkWrap", "collapsible", "widgetId", "invisible", "visible", "pixelWidth", "responsiveWidth", "sm", "md", "lg", "xl", "percentageWidth", "minPixelWidth", "maxPixelWidth", "pixelHeight", "percentageHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:view", List.of("name", "title", "escapeTitle", "iconStyleClass", "icon32x32RelativeFileName", "helpRelativeFileName", "helpURL", "refreshTimeInSeconds", "refreshIf", "refreshAction")),
			Map.entry("view:zoomIn", List.of("binding", "displayName", "escapeDisplayName", "relativeIconFileName", "iconStyleClass", "show", "toolTip", "escapeToolTip", "disabled", "enabled", "invisible", "visible", "pixelWidth", "pixelHeight", "minPixelHeight", "maxPixelHeight")),
			Map.entry("view:zoomOut", List.of("name", "displayName", "escapeDisplayName", "clientValidation", "inActionPanel", "show", "relativeIconFileName", "iconStyleClass", "toolTip", "escapeToolTip", "confirm", "escapeConfirm", "disabled", "enabled", "invisible", "visible"))
	);
	private static final Map<String, Map<String, Integer>> ATTRIBUTE_RANKS;
	static {
		Map<String, Map<String, Integer>> ranksByElement = new HashMap<>();
		for (Map.Entry<String, List<String>> entry : ATTRIBUTE_ORDER.entrySet()) {
			Map<String, Integer> ranks = new HashMap<>();
			for (String attribute : entry.getValue()) {
				if (ranks.putIfAbsent(attribute, Integer.valueOf(ranks.size())) != null) {
					throw new IllegalStateException("Duplicate XML attribute order: " + entry.getKey() + '.' + attribute);
				}
			}
			ranksByElement.put(entry.getKey(), ranks);
		}
		ATTRIBUTE_RANKS = ranksByElement;
	}

	/**
	 * Formats XML after metadata cleanup, writing attribute values' whitespace as dom4j does: see
	 * {@link #format(Document, boolean)}.
	 *
	 * @param document the cleaned metadata document
	 * @return XML with tab indentation
	 * @throws IOException if writing the XML fails
	 */
	private static @Nonnull String format(@Nonnull Document document) throws IOException {
		return format(document, false);
	}

	/**
	 * Formats XML after metadata cleanup so removed elements leave no blank lines.
	 * Text content retains its whitespace; CDATA blocks have a trimmed value and an indented boundary.
	 *
	 * <p>
	 * dom4j writes a tab, new line or carriage return in an attribute value as is, and an XML parser then reads each as
	 * a space (attribute-value normalisation). With {@code attributeWhitespaceAsReferences}, they are written as the
	 * character references {@code &#9;}, {@code &#10;} and {@code &#13;} instead, so that the value reads back as it was.
	 * Only SAIL asks for this: other metadata keeps its existing output, and its values read back as before.
	 *
	 * @param document the cleaned metadata document
	 * @param attributeWhitespaceAsReferences true to write tabs, new lines and carriage returns in attribute values as
	 * 											character references
	 * @return XML with tab indentation
	 * @throws IOException if writing the XML fails
	 */
	@SuppressWarnings("java:S3776") // complexity OK
	private static @Nonnull String format(@Nonnull Document document, boolean attributeWhitespaceAsReferences) throws IOException {
		// Keep this ordering next to the writer: JAXB property order does not define XML attribute order.
		document.accept(new VisitorSupport() {
			@Override
			public void visit(@SuppressWarnings("null") @Nonnull Element element) {
				List<Attribute> attributes = new ArrayList<>(element.attributes());
				if (attributes.size() < 2) {
					return;
				}
				String namespace = element.getNamespaceURI();
				String policyKey = namespace.substring(namespace.lastIndexOf('/') + 1) + ':' + element.getName();
				Map<String, Integer> ranks = ATTRIBUTE_RANKS.getOrDefault(policyKey, Map.of());
				attributes.sort(Comparator.comparingInt((Attribute attribute) -> {
					Integer rank = ranks.get(attribute.getName());
					return (rank == null) ? Integer.MAX_VALUE : rank.intValue();
				}).thenComparing(attribute -> attribute.getQName().getQualifiedName()));
				element.setAttributes(attributes);
			}
		});

		OutputFormat format = new OutputFormat("\t", true, StandardCharsets.UTF_8.name());
		format.setTrimText(false);
		format.setNewLineAfterDeclaration(false);
		StringWriter result = new StringWriter();
		XMLWriter writer = new XMLWriter(result, format) {
			private final List<Namespace> rootNamespaces = new ArrayList<>();
			private boolean rootAttributesPending = true;

			@Override
			protected String escapeAttributeEntities(@SuppressWarnings("null") @Nonnull String text) {
				String result = super.escapeAttributeEntities(text);
				if (attributeWhitespaceAsReferences) {
					// dom4j leaves these as is, and the escaped text has no others
					result = result.replace("\t", "&#9;").replace("\n", "&#10;").replace("\r", "&#13;");
				}
				return result;
			}

			@Override
			protected void writeNamespace(@SuppressWarnings("null") @Nonnull Namespace namespace) throws IOException {
				if (rootAttributesPending) {
					rootNamespaces.add(namespace);
				}
				else {
					super.writeNamespace(namespace);
				}
			}

			@Override
			protected void writeAttributes(@SuppressWarnings("null") @Nonnull Element element) throws IOException {
				if (!rootAttributesPending) {
					super.writeAttributes(element);
					return;
				}
				// Let dom4j retain namespace tracking and escaping while moving root declarations
				// after ordinary metadata attributes, ahead of schema-location attributes.
				Element namespacedAttributes = DocumentHelper.createElement(element.getQName());
				for (Attribute attribute : element.attributes()) {
					if (attribute.getNamespaceURI().isEmpty()) {
						super.writeAttribute(attribute);
					}
					else {
						namespacedAttributes.add((Attribute) attribute.clone());
					}
				}
				rootAttributesPending = false;
				for (Namespace namespace : rootNamespaces) {
					super.writeNamespace(namespace);
				}
				super.writeAttributes(namespacedAttributes);
			}
		};
		writer.write(document);
		writer.flush();
		return result.toString();
	}

	/*
	 * returns a JAXP 1.3 schema by parsing the specified resource.
	 */
	private static @Nonnull Schema getSchema(@Nonnull String schemaFileName) 
	throws JAXBException {
		try {
			return SecureDom4j.newSchemaFactory().newSchema(new File(schemaFileName));
		}
		catch (SAXException se) {
			// this can only happen if there's a deployment error and the resource is missing.
			throw new JAXBException("Could not find XML Schema for " + schemaFileName, se);
		}
	}

	/**
	 * Visitor to fix JAXB namespace issues, remove empty elements with no children,
	 * and optional attributes set to their default value.
	 */
	private static class JAXBFixingVisitor extends VisitorSupport {
		private static final String ROLES_ELEMENT = "roles";
		private static final String PRIVILEGES_ELEMENT = "privileges";

		private static final Namespace COMMON = Namespace.get("c", COMMON_NAMESPACE);
		private static final Namespace MODULE = Namespace.get("m", MODULE_NAMESPACE);
		private static final Namespace DOCUMENT = Namespace.get("d", DOCUMENT_NAMESPACE);
		private static final Namespace VIEW = Namespace.get("v", VIEW_NAMESPACE);

		private Namespace target;
		private String targetUri;

		JAXBFixingVisitor(@Nonnull String targetNamespaceUri) {
			target = Namespace.get("", targetNamespaceUri);
			targetUri = targetNamespaceUri;
		}

		@Override
		@SuppressWarnings("java:S3776") // Complexity OK
		public void visit(@SuppressWarnings("null") @Nonnull Element node) {
			Namespace ns = node.getNamespace();

			String uri = ns.getURI();
			if (uri.equals(targetUri)) {
				QName newQName = new QName(node.getName(), target);
				node.setQName(newQName);
			}
			else if (uri.equals(COMMON_NAMESPACE)) {
				QName newQName = new QName(node.getName(), COMMON);
				node.setQName(newQName);
			}
			else if (uri.equals(MODULE_NAMESPACE)) {
				QName newQName = new QName(node.getName(), MODULE);
				node.setQName(newQName);
			}
			else if (uri.equals(DOCUMENT_NAMESPACE)) {
				QName newQName = new QName(node.getName(), DOCUMENT);
				node.setQName(newQName);
			}
			else if (uri.equals(VIEW_NAMESPACE)) {
				QName newQName = new QName(node.getName(), VIEW);
				node.setQName(newQName);
			}

			// detect any empty customer elements which require children
			if (uri.equals(CUSTOMER_NAMESPACE) && (node.getParent() == null)) {
				removeEmptyChildElements(node, new String[] { "textSearchRoles",
																"flagRoles",
																"switchModeRoles",
																"cockpitRoles",
																"agentRoles",
																"interceptors",
																"observers" });
			}
			
			// detect any empty module elements which require children
			if (uri.equals(MODULE_NAMESPACE)) {
				Element parent = node.getParent();
				if (parent == null) {
					removeEmptyChildElements(node, new String[] { "jobs", "queries", PRIVILEGES_ELEMENT, "documents", ROLES_ELEMENT });
				}
				else if (node.getName().equals("query")) {
					removeEmptyChildElements(node, new String[] { "columns" });
				}
				else if (parent.getName().equals(ROLES_ELEMENT)) {
					removeEmptyChildElements(node, new String[] { PRIVILEGES_ELEMENT, "accesses" });
				}
			}

			// detect any empty document elements which require children
			if (uri.equals(DOCUMENT_NAMESPACE)) {
				Element parent = node.getParent();
				if (parent == null) {
					removeEmptyChildElements(node, new String[] { "conditions", "implements", "uniqueConstraints" });
				}

				if (node.getName().equals("collection") || node.getName().equals("inverseMany")) {
					removeEmptyChildElements(node, new String[] { "ordering" });
				}

				if (node.getName().equals("enum")) {
					removeEmptyChildElements(node, new String[] { "values" });
				}
				if (node.getName().equals("constraint") || node.getName().equals("unique")) {
					removeEmptyChildElements(node, new String[] { "fieldReferences" });
				}

				if (parent != null && parent.getName().equals("attributes")) {
					if (node.attributeCount() > 0) {
						Map<String, Boolean> attributesToRemove = new HashMap<>();
						attributesToRemove.put("deprecated", Boolean.FALSE);
						attributesToRemove.put("persistent", Boolean.TRUE);
						attributesToRemove.put("required", Boolean.FALSE);

						removeDefaultAttributes(node, attributesToRemove);
					}
					
					ListIterator<?> childNodes = node.elements().listIterator();
					while (childNodes.hasNext()) {
						Element child = (Element) childNodes.next();
						String name = child.getName();
						String text = child.getText();
						// remove transient element from attributes where transient is false
						if ("transient".equals(name) && Boolean.FALSE.toString().equals(text)) {
							childNodes.remove();
						}
						// remove dynamic element from attributes where dynamic is false
						if ("dynamic".equals(name) && Boolean.FALSE.toString().equals(text)) {
							childNodes.remove();
						}
					}
				}
			}
			
			// These optional view wrappers represent lists; an absent wrapper is an empty list.
			if (uri.equals(VIEW_NAMESPACE)) {
				removeEmptyChildElements(node, new String[] { "onFocusHandlers",
																"onBlurHandlers",
																"onChangedHandlers",
																"onAddedHandlers",
																"onEditedHandlers",
																"onRemovedHandlers", "onDeletedHandlers",
																"onSelectedHandlers",
																"onPickedHandlers",
																"onClearedHandlers" });
				switch (node.getName()) {
					case "view":
						removeEmptyChildElements(node, new String[] { "newParameters" });
						break;
					case "dialogButton", "dynamicImage", "reportReference":
						removeEmptyChildElements(node, new String[] { "parameters" });
						break;
					case "component":
						removeEmptyChildElements(node, new String[] { "actions", "conditions" });
						break;
					case "lookupDescription":
						removeEmptyChildElements(node, new String[] { "dropDown" });
						break;
					default:
						break;
				}
			}
			if (uri.equals(BEHAVIOUR_NAMESPACE) && node.getName().equals("if")) {
				removeEmptyChildElements(node, new String[] { "else" });
			}
			// a task's optional list wrappers marshal empty when their lists are, and confirm="none" is the default
			if (uri.equals(TASK_NAMESPACE) && (node.getParent() == null)) {
				removeEmptyChildElements(node, new String[] { "examples", "inputs", "outputs", ROLES_ELEMENT });
				Attribute confirm = node.attribute("confirm");
				if ((confirm != null) && "none".equals(confirm.getValue())) {
					node.remove(confirm);
				}
			}
			if (uri.equals(CUSTOMER_NAMESPACE) && node.getName().equals("role")) {
				removeEmptyChildElements(node, new String[] { ROLES_ELEMENT });
			}

			ListIterator<?> namespaces = node.additionalNamespaces().listIterator();
			while (namespaces.hasNext()) {
				Namespace additionalNamespace = (Namespace) namespaces.next();
				String additionalNamespaceUri = additionalNamespace.getURI();
				if (additionalNamespaceUri.equals(COMMON_NAMESPACE)) {
					namespaces.remove();
				}
				else if (additionalNamespaceUri.equals(MODULE_NAMESPACE)) {
					namespaces.remove();
				}
				else if (additionalNamespaceUri.equals(DOCUMENT_NAMESPACE)) {
					namespaces.remove();
				}
				else if (additionalNamespaceUri.equals(VIEW_NAMESPACE)) {
					namespaces.remove();
				}
			}

			// Declare imported namespaces once on the root so descendants reuse their prefixes.
			Namespace namespace = node.getNamespace();
			if (COMMON.equals(namespace) || 
					MODULE.equals(namespace) ||
					DOCUMENT.equals(namespace) ||
					VIEW.equals(namespace)) {
				Element root = node.getDocument().getRootElement();
				if (! namespace.equals(root.getNamespaceForPrefix(namespace.getPrefix()))) {
					root.add(namespace);
				}
			}

			// Replace escaped characters within CDATA tags
			String text = Util.processStringValue(node.getText());
			if ((text != null) && 
					text.startsWith(CDATA_START_TAG) && 
					text.endsWith(CDATA_END_TAG)) {
				text = text.substring(CDATA_START_TAG.length(), text.length() - CDATA_END_TAG.length());
				text = text.replace("&amp;", "&")
							.replace("&quot;", "\"")
							.replace("&lt;", "<")
							.replace("&gt;", ">");
				node.clearContent();
				// Keep CDATA only where it avoids escaping XML markup or ampersands.
				if (text.indexOf('<') >= 0 || text.indexOf('&') >= 0) {
					int depth = 0;
					for (Element parent = node.getParent(); parent != null; parent = parent.getParent()) {
						depth++;
					}
					String indent = "\t".repeat(depth);
					// Readers trim the boundary whitespace; preserve all internal line breaks and spacing.
					node.addText("\n" + indent + "\t");
					node.addCDATA("\n" + indent + "\t\t" + text.trim() + "\n" + indent + "\t");
					node.addText("\n" + indent);
				}
				else {
					node.addText(text);
				}
			}
		}
		
		private static void removeDefaultAttributes(@Nonnull Element node, @Nonnull Map<String, Boolean> attributesToRemove) {
			Iterator<?> attributes = node.attributes().iterator();
			while (attributes.hasNext()) {
				Attribute a = (Attribute) attributes.next();

				if (attributesToRemove.keySet().contains(a.getName()) && 
						Boolean.valueOf(a.getValue()).equals(attributesToRemove.get(a.getName()))) {
					attributes.remove();
				}
			}
		}

		@SuppressWarnings("java:S3776") // complexity OK
		private static void removeEmptyChildElements(@Nonnull Element parent, @Nonnull String[] nodesToRemove) {
			Set<String> nodesToRemoveSet = Set.of(nodesToRemove);
			boolean removed = false;
			ListIterator<Element> childNodes = parent.elements().listIterator();
			while (childNodes.hasNext()) {
				Element child = childNodes.next();
				// remove blank child text nodes (with only text nodes below)
				if (nodesToRemoveSet.contains(child.getName()) &&
						parent.getNamespaceURI().equals(child.getNamespaceURI()) &&
						(child.attributeCount() == 0) &&
						child.getText().isBlank() &&
						child.content().stream().allMatch(n -> n.getNodeType() == Node.TEXT_NODE)) {
					childNodes.remove();
					removed = true;
				}
			}
			if (removed && parent.content().stream().allMatch(n -> n.getNodeType() == Node.NAMESPACE_NODE || (n.getNodeType() == Node.TEXT_NODE && n.getText().isBlank()))) {
				// Honour the nearest xml:space declaration, including inherited preservation.
				for (Element ancestor = parent; ancestor != null; ancestor = ancestor.getParent()) {
					String space = ancestor.attributeValue(QName.get("space", Namespace.XML_NAMESPACE));
					if ("preserve".equals(space)) {
						return;
					}
					if ("default".equals(space)) {
						break;
					}
				}
				// Leftover indentation is content to XMLWriter and prevents a self-closing tag.
				parent.content().removeIf(n -> n.getNodeType() == Node.TEXT_NODE);
			}
		}

	}
	
	
	/**
	 * Generates the metadata schemas into the working folder, from where they are copied into the schema folders.
	 *
	 * @param args	not used
	 * @throws Exception	if a schema cannot be generated or written
	 */
	public static void main(@Nonnull String[] args) throws Exception {
		generateSchemas(Path.of(""));
	}

	/**
	 * Generates the metadata schemas, one file for each namespace, into a folder. {@code task.xsd} is then made to refuse
	 * a blank required attribute, by {@link #refuseBlankRequiredTaskAttributes(String)}.
	 *
	 * @param folder	where the schemas are written
	 * @throws JAXBException	if JAXB cannot make the context or the schemas
	 * @throws IOException	if a schema cannot be written, or {@code task.xsd} cannot be read back
	 * @throws IllegalArgumentException	if a namespace has no schema file
	 */
	static void generateSchemas(@Nonnull Path folder) throws JAXBException, IOException {
		JAXBContext jaxbContext = JAXBContext.newInstance(CustomerMetaData.class, 
															ModuleMetaData.class,
															DocumentMetaData.class,
															ActionMetaData.class,
															BizletMetaData.class,
															ViewMetaData.class,
															Router.class,
															Automation.class,
															Scenario.class,
															Suite.class,
															TaskMetaData.class);
		jaxbContext.generateSchema(new SchemaOutputResolver() {
			@Override
			public @Nonnull Result createOutput(@SuppressWarnings("null") @Nonnull String namespaceUri,
												@SuppressWarnings("null") @Nonnull String suggestedFileName) throws IOException {
				File file = null;
				if (namespaceUri.endsWith("/common")) {
					file = folder.resolve("common.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/customer")) {
					file = folder.resolve("customer.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/module")) {
					file = folder.resolve("module.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/document")) {
					file = folder.resolve("document.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/behaviour")) {
					file = folder.resolve("behaviour.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/view")) {
					file = folder.resolve("view.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/router")) {
					file = folder.resolve("router.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/sail")) {
					file = folder.resolve("sail.xsd").toFile();
				}
				else if (namespaceUri.endsWith("/task")) {
					file = folder.resolve("task.xsd").toFile();
				}
				else {
					throw new IllegalArgumentException(namespaceUri + " not catered for");
				}
		        StreamResult result = new StreamResult(file);
		        result.setSystemId(file.toURI().toURL().toString());
		        return result;
			}
		});
		Path task = folder.resolve("task.xsd");
		Files.writeString(task, refuseBlankRequiredTaskAttributes(Files.readString(task, StandardCharsets.UTF_8)), StandardCharsets.UTF_8);
	}

	/**
	 * The name of task.xsd's simple type for a required attribute: a string with a character that is not white space.
	 */
	static final String NON_BLANK_TYPE = "nonBlank";

	/**
	 * Makes every required string attribute of a generated {@code task.xsd} refuse a blank value, which JAXB's schema
	 * generator cannot say: each becomes of type {@value #NON_BLANK_TYPE}, which the schema gains. So
	 * {@code binding=""} fails at load, as a missing {@code binding} does, rather than reaching the validator or the
	 * runner as {@code null}.
	 *
	 * @param xsd	the generated {@code task.xsd}
	 * @return	the schema with the required string attributes non-blank
	 * @throws IllegalStateException	if the schema has no required string attribute or no end, so it is not task.xsd
	 * 									as generated
	 */
	static @Nonnull String refuseBlankRequiredTaskAttributes(@Nonnull String xsd) {
		String required = "type=\"xs:string\" use=\"required\"";
		int end = xsd.lastIndexOf("</xs:schema>");
		if ((! xsd.contains(required)) || (end < 0)) {
			throw new IllegalStateException("task.xsd is not as JAXB generates it: no required string attribute, or no end");
		}
		return xsd.substring(0, end).replace(required, "type=\"tns:" + NON_BLANK_TYPE + "\" use=\"required\"") +
				"\n  <xs:simpleType name=\"" + NON_BLANK_TYPE + "\">\n" +
				"    <xs:restriction base=\"xs:string\">\n" +
				"      <xs:pattern value=\"\\s*\\S[\\s\\S]*\"/>\n" +
				"    </xs:restriction>\n" +
				"  </xs:simpleType>\n" +
				xsd.substring(end);
	}
}
