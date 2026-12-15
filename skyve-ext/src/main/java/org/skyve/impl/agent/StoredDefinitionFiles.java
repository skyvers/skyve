package org.skyve.impl.agent;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.TreeMap;
import java.util.regex.Pattern;
import java.util.stream.Stream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.agent.StoredDefinitionStore.StoredRow;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.supercsv.io.CsvMapReader;
import org.supercsv.prefs.CsvPreference;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The build's validation point for stored definitions (decision 12, R3.4): the export a site's administrator downloads
 * ({@code admin.Task}'s {@code Export} action), and the reading and validation of an export or of a backup that the
 * {@code validateStoredDefinitions} Maven goal does against a project's metadata, so that a removed binding fails the
 * build before the upgrade reaches the site.
 *
 * <p>An export is a zip of the definitions as the same XML files a module's folder holds, one tree per namespace:
 * {@code <customer>/system/modules/<module>/tasks/<Name>.xml} for an administrator's override and
 * {@code <customer>/saved/<owner bizId>/modules/<module>/tasks/<Name>.xml} for a saved task, whose name is unique per
 * owner only. A backup holds each kind's table as a CSV file named by the table (no {@code kind} column), so the
 * tables are found from the metadata: the admin documents that extend {@code admin.StoredDefinition}.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
public final class StoredDefinitionFiles {
	/** The folder of a module that holds its tasks, in an export as in the module's source. */
	public static final String TASKS_FOLDER = "tasks";

	/** The folder of the modules in an export, as in a project's source. */
	private static final String MODULES_FOLDER = "modules";

	/** The suffix of a definition's file. */
	private static final String XML_SUFFIX = ".xml";

	/** The suffix of a table's file in a backup. */
	private static final String CSV_SUFFIX = ".csv";

	/** The file every backup holds: its tables' definitions. */
	private static final String BACKUP_TABLES = "tables.txt";

	/** What one segment of an exported path may hold: a module's or task's name, or an owner's bizId. */
	private static final Pattern SEGMENT = Pattern.compile("[A-Za-z0-9_-]+");

	/**
	 * The form a backup gives a redacted text with no {@code @} (as {@code BackupUtil.isRedactedString} checks): up to
	 * two characters, four to ten asterisks and up to two characters. A definition's XML has the sensitivity
	 * {@code none}, so a backup never redacts it unless its metadata was changed.
	 */
	private static final Pattern REDACTED = Pattern.compile("[^*]{0,2}\\*{4,10}[^*]{0,2}");

	/**
	 * Prevents instances: the helpers are static.
	 */
	private StoredDefinitionFiles() {
		// static
	}

	/**
	 * A stored definition read from an export or a backup.
	 *
	 * @param source where it was read, for the build's messages; never {@code null}
	 * @param documentName its kind: the admin document that holds it, such as {@value StoredTasks#TASK_DOCUMENT_NAME};
	 * 			never {@code null}
	 * @param customerName the customer it was exported or backed up from; never {@code null}
	 * @param namespace {@value StoredTasks#SAVED} or {@value StoredTasks#SYSTEM}, as read; never {@code null}
	 * @param module its module; never {@code null}
	 * @param name its name; never {@code null}
	 * @param xml its XML; never {@code null}
	 * @param backup whether it was read from a backup, which holds every customer's rows, rather than from an export,
	 * 			which holds one customer's
	 */
	public record Definition(@Nonnull String source,
								@Nonnull String documentName,
								@Nonnull String customerName,
								@Nonnull String namespace,
								@Nonnull String module,
								@Nonnull String name,
								@Nonnull String xml,
								boolean backup) {
		// a value
	}

	/**
	 * Returns the path of a task row in an export.
	 *
	 * @param customerName the customer; never {@code null}
	 * @param row the row; never {@code null}
	 * @return the path, with {@code /} between its folders; never {@code null}
	 * @throws IllegalStateException when the module, name or owner cannot be a segment of a path, which the save's
	 * 			validation prevents, so that an export never writes outside its tree
	 */
	public static @Nonnull String path(@Nonnull String customerName, @Nonnull StoredRow row) {
		String namespace = row.namespace();
		StringBuilder result = new StringBuilder(128);
		result.append(segment(customerName, row)).append('/').append(segment(namespace, row)).append('/');
		if (StoredTasks.SAVED.equals(namespace)) {
			result.append(segment(row.ownerId(), row)).append('/');
		}
		result.append(MODULES_FOLDER).append('/').append(segment(row.module(), row)).append('/').append(TASKS_FOLDER).append('/');
		result.append(segment(row.name(), row)).append(XML_SUFFIX);
		return result.toString();
	}

	/**
	 * Writes task rows as an export.
	 *
	 * @param customerName the customer the rows are of; never {@code null}
	 * @param rows the rows; never {@code null}
	 * @return the zip; never {@code null}
	 * @throws IllegalStateException as {@link #path} does
	 */
	public static @Nonnull byte[] export(@Nonnull String customerName, @Nonnull List<StoredRow> rows) {
		ByteArrayOutputStream result = new ByteArrayOutputStream();
		try (ZipOutputStream zip = new ZipOutputStream(result, StandardCharsets.UTF_8)) {
			for (StoredRow row : rows) {
				zip.putNextEntry(new ZipEntry(path(customerName, row)));
				zip.write(row.xml().getBytes(StandardCharsets.UTF_8));
				zip.closeEntry();
			}
		}
		catch (IOException e) {
			throw new IllegalStateException("An export is written in memory, which does not fail", e);
		}
		return result.toByteArray();
	}

	/**
	 * Reads the stored definitions of an export (a folder it was unzipped into, or its zip) or of a backup zip.
	 *
	 * @param source the folder or zip; never {@code null}
	 * @param customer the customer whose metadata finds a backup's tables; never {@code null}
	 * @return the definitions, empty for a backup taken before stored definitions; never {@code null}
	 * @throws IOException when the source cannot be read
	 * @throws IllegalArgumentException when a definition's file is not where an export puts one, or a table's file
	 * 			does not have the columns a stored definition's table has
	 */
	public static @Nonnull List<Definition> read(@Nonnull Path source, @Nonnull Customer customer) throws IOException {
		if (Files.isDirectory(source)) {
			return readFolder(source);
		}
		try (ZipFile zip = new ZipFile(source.toFile(), StandardCharsets.UTF_8)) {
			return isBackup(zip) ? readBackup(zip, customer) : readExport(zip);
		}
	}

	/**
	 * Reads the stored definitions of an export unzipped into a folder.
	 *
	 * @param folder the folder; never {@code null}
	 * @return the definitions, by path; never {@code null}
	 * @throws IOException when a file cannot be read
	 */
	private static @Nonnull List<Definition> readFolder(@Nonnull Path folder) throws IOException {
		List<Definition> result = new ArrayList<>();
		try (Stream<Path> paths = Files.walk(folder)) {
			for (Path path : paths.filter(p -> Files.isRegularFile(p) && p.getFileName().toString().endsWith(XML_SUFFIX)).sorted().toList()) {
				String relative = folder.relativize(path).toString().replace('\\', '/');
				result.add(exported(relative, Files.readString(path, StandardCharsets.UTF_8)));
			}
		}
		return result;
	}

	/**
	 * Reads the stored definitions of a backup zip, from the files of the tables of the customer's stored definition
	 * documents.
	 *
	 * @param zip the backup; never {@code null}
	 * @param customer the customer whose metadata finds the tables; never {@code null}
	 * @return the definitions; never {@code null}
	 * @throws IOException when an entry cannot be read
	 */
	private static @Nonnull List<Definition> readBackup(@Nonnull ZipFile zip, @Nonnull Customer customer) throws IOException {
		List<Definition> result = new ArrayList<>();
		Map<String, String> tables = tables(customer);
		Enumeration<? extends ZipEntry> entries = zip.entries();
		while (entries.hasMoreElements()) {
			ZipEntry entry = entries.nextElement();
			String entryName = entry.getName();
			String documentName = tables.get(fileName(entryName));
			if ((! entry.isDirectory()) && (documentName != null)) {
				try (InputStream in = zip.getInputStream(entry)) {
					result.addAll(backedUp(entryName, documentName, in));
				}
			}
		}
		return result;
	}

	/**
	 * Reads the stored definitions of an export zip.
	 *
	 * @param zip the export; never {@code null}
	 * @return the definitions; never {@code null}
	 * @throws IOException when an entry cannot be read
	 */
	private static @Nonnull List<Definition> readExport(@Nonnull ZipFile zip) throws IOException {
		List<Definition> result = new ArrayList<>();
		Enumeration<? extends ZipEntry> entries = zip.entries();
		while (entries.hasMoreElements()) {
			ZipEntry entry = entries.nextElement();
			String name = entry.getName();
			if ((! entry.isDirectory()) && name.endsWith(XML_SUFFIX)) {
				try (InputStream in = zip.getInputStream(entry)) {
					result.add(exported(name, new String(in.readAllBytes(), StandardCharsets.UTF_8)));
				}
			}
		}
		return result;
	}

	/**
	 * Validates stored definitions against the project's metadata as their saves do, with the rules of each one's
	 * namespace, and refuses one that a backup redacted. An export holds one customer's definitions, so one exported
	 * from another customer is refused; a backup holds every customer's rows, so each is validated against its own
	 * customer, and one of a customer the project does not have is refused.
	 *
	 * @param customer the customer of the project's metadata, which an export must be of; never {@code null}
	 * @param definitions the definitions; never {@code null}
	 * @return every problem, one a line, each naming where its definition was read; empty when all are valid; never
	 * 			{@code null}
	 * @throws IllegalStateException when a definition is of a kind this has no validation for
	 */
	public static @Nonnull List<String> validate(@Nonnull Customer customer, @Nonnull List<Definition> definitions) {
		List<String> result = new ArrayList<>();
		String customerName = customer.getName();
		Map<String, Optional<Customer>> customers = new TreeMap<>();
		customers.put(customerName, Optional.of(customer));
		for (Definition definition : definitions) {
			String documentName = definition.documentName();
			if (! StoredTasks.TASK_DOCUMENT_NAME.equals(documentName)) {
				throw new IllegalStateException(definition.source() + " is of admin." + documentName + ", which validateStoredDefinitions cannot validate");
			}
			String definitionCustomerName = definition.customerName();
			Customer own;
			if (definition.backup()) {
				own = customers.computeIfAbsent(definitionCustomerName, StoredDefinitionFiles::customer).orElse(null);
			}
			else {
				own = customerName.equals(definitionCustomerName) ? customer : null;
			}
			result.addAll(problems(definition, own, customerName));
		}
		return result;
	}

	/**
	 * Validates one stored definition against its own customer's metadata, with the rules of its namespace.
	 *
	 * @param definition the definition; never {@code null}
	 * @param own its customer, or {@code null} when it is of a customer the project does not have (a backup's) or other
	 * 			than the export's
	 * @param customerName the customer an export must be of; never {@code null}
	 * @return its problems, each naming where it was read; never {@code null}
	 */
	private static @Nonnull List<String> problems(@Nonnull Definition definition, @Nullable Customer own, @Nonnull String customerName) {
		String source = definition.source();
		if (own == null) {
			return List.of(source + ": is of customer " + definition.customerName() +
							(definition.backup() ? ", which the project does not have" : ", not " + customerName));
		}
		String xml = definition.xml();
		if (REDACTED.matcher(xml.strip()).matches()) {
			return List.of(source + ": the backup redacted the definition, so it cannot be validated; " +
							"take a backup without redaction, or export the definitions from admin's Tasks");
		}
		String namespace = definition.namespace();
		TaskStore store = store(namespace);
		if (store == null) {
			return List.of(source + ": the namespace " + namespace + " is neither " + StoredTasks.SAVED + " nor " + StoredTasks.SYSTEM);
		}
		List<String> result = new ArrayList<>();
		for (TaskProblem problem : StoredTasks.validate(own, definition.module(), definition.name(), xml, store).problems()) {
			result.add(source + ": " + StoredTasks.line(problem));
		}
		return result;
	}

	/**
	 * Returns the store of a namespace.
	 *
	 * @param namespace the namespace; never {@code null}
	 * @return {@link TaskStore#saved} or {@link TaskStore#system}, or {@code null} for any other namespace
	 */
	private static @Nullable TaskStore store(@Nonnull String namespace) {
		if (StoredTasks.SYSTEM.equals(namespace)) {
			return TaskStore.system;
		}
		return StoredTasks.SAVED.equals(namespace) ? TaskStore.saved : null;
	}

	/**
	 * Returns a customer of the project's metadata by name, for a backup's row.
	 *
	 * @param customerName the customer's name; never {@code null}
	 * @return the customer, or empty when the project has no such customer
	 * @throws org.skyve.metadata.MetaDataException when the customer's metadata cannot be read, which fails the goal
	 */
	private static @Nonnull Optional<Customer> customer(@Nonnull String customerName) {
		return Optional.ofNullable(ProvidedRepositoryFactory.getNullSafe().getCustomer(customerName));
	}

	/**
	 * Returns the files a backup holds a customer's stored definitions in: the schema-agnostic identifier of the table
	 * of each admin document that extends {@code admin.StoredDefinition}, with {@code .csv}, to the document's name.
	 *
	 * @param customer the customer; never {@code null}
	 * @return the files' names to the documents' names, ordered; never {@code null}
	 */
	public static @Nonnull Map<String, String> tables(@Nonnull Customer customer) {
		Map<String, String> result = new TreeMap<>();
		Module admin = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
		for (Map.Entry<String, DocumentRef> ref : admin.getDocumentRefs().entrySet()) {
			if (AppConstants.ADMIN_MODULE_NAME.equals(ref.getValue().getOwningModuleName())) {
				String documentName = ref.getKey();
				Document document = admin.getDocument(customer, documentName);
				Extends inherits = document.getExtends();
				Persistent persistent = document.getPersistent();
				String table = (persistent == null) ? null : persistent.getAgnosticIdentifier();
				if ((inherits != null) && StoredTasks.STORED_DEFINITION_DOCUMENT_NAME.equals(inherits.getDocumentName()) && (table != null)) {
					result.put(table + CSV_SUFFIX, documentName);
				}
			}
		}
		return result;
	}

	/**
	 * Reads a definition from its path in an export.
	 *
	 * @param path the path, with {@code /} between its folders; never {@code null}
	 * @param xml the file's text; never {@code null}
	 * @return the definition; never {@code null}
	 * @throws IllegalArgumentException when the path is not where an export puts a definition
	 */
	private static @Nonnull Definition exported(@Nonnull String path, @Nonnull String xml) {
		String[] segments = path.split("/");
		int length = segments.length;
		boolean system = (length == 6) && StoredTasks.SYSTEM.equals(segments[1]);
		boolean saved = (length == 7) && StoredTasks.SAVED.equals(segments[1]);
		if ((! system) && (! saved)) {
			throw new IllegalArgumentException(path + " is not where an export puts a definition: <customer>/system/modules/<module>/" +
												TASKS_FOLDER + "/<Name>.xml or <customer>/saved/<owner>/modules/<module>/" + TASKS_FOLDER + "/<Name>.xml");
		}
		if ((! MODULES_FOLDER.equals(segments[length - 4])) || (! TASKS_FOLDER.equals(segments[length - 2]))) {
			throw new IllegalArgumentException(path + " is not in a module's " + TASKS_FOLDER + " folder of an export");
		}
		String file = segments[length - 1];
		return new Definition(path,
								StoredTasks.TASK_DOCUMENT_NAME,
								segments[0],
								segments[1],
								segments[length - 3],
								file.substring(0, file.length() - XML_SUFFIX.length()),
								xml,
								false);
	}

	/**
	 * Reads the definitions of a table's CSV file in a backup.
	 *
	 * @param entryName the file's name in the backup; never {@code null}
	 * @param documentName the kind the table holds; never {@code null}
	 * @param in the file; never {@code null}, and not closed
	 * @return the definitions; never {@code null}
	 * @throws IOException when the file cannot be read
	 * @throws IllegalArgumentException when the file does not have a stored definition table's columns
	 */
	private static @Nonnull List<Definition> backedUp(@Nonnull String entryName, @Nonnull String documentName, @Nonnull InputStream in)
	throws IOException {
		List<Definition> result = new ArrayList<>();
		@SuppressWarnings("resource") // closing the reader would close the zip's stream, which its owner closes
		CsvMapReader reader = new CsvMapReader(new InputStreamReader(in, StandardCharsets.UTF_8), CsvPreference.STANDARD_PREFERENCE);
		String[] headers = reader.getHeader(true);
		List<String> columns = (headers == null) ? List.of() : List.of(headers);
		for (String column : List.of(Bean.DOCUMENT_ID, Bean.CUSTOMER_NAME, StoredTasks.NAMESPACE, StoredTasks.MODULE, StoredTasks.NAME, StoredTasks.XML)) {
			if (! columns.contains(column)) {
				throw new IllegalArgumentException(entryName + " has no column " + column + ", so it is not a table of admin." + documentName);
			}
		}
		Map<String, String> row = reader.read(headers);
		while (row != null) {
			result.add(new Definition(entryName + " row " + row.get(Bean.DOCUMENT_ID),
										documentName,
										value(row, Bean.CUSTOMER_NAME),
										value(row, StoredTasks.NAMESPACE),
										value(row, StoredTasks.MODULE),
										value(row, StoredTasks.NAME),
										value(row, StoredTasks.XML),
										true));
			row = reader.read(headers);
		}
		return result;
	}

	/**
	 * Returns a backup row's value, as the backup wrote it: the empty text for {@code null}.
	 *
	 * @param row the row; never {@code null}
	 * @param column the column; never {@code null}
	 * @return the value; never {@code null}
	 */
	private static @Nonnull String value(@Nonnull Map<String, String> row, @Nonnull String column) {
		String result = row.get(column);
		return (result == null) ? "" : result;
	}

	/**
	 * Indicates whether a zip is a backup: it holds the backup's {@value #BACKUP_TABLES}.
	 *
	 * @param zip the zip; never {@code null}
	 * @return {@code true} if it is
	 */
	private static boolean isBackup(@Nonnull ZipFile zip) {
		Enumeration<? extends ZipEntry> entries = zip.entries();
		while (entries.hasMoreElements()) {
			if (BACKUP_TABLES.equals(fileName(entries.nextElement().getName()))) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns the last segment of a zip entry's name.
	 *
	 * @param entryName the name; never {@code null}
	 * @return the file's name; never {@code null}
	 */
	private static @Nonnull String fileName(@Nonnull String entryName) {
		return entryName.substring(entryName.lastIndexOf('/') + 1);
	}

	/**
	 * Returns a value as one segment of an exported path.
	 *
	 * @param value the value; never {@code null}
	 * @param row the row the value is of, for the message; never {@code null}
	 * @return the value; never {@code null}
	 * @throws IllegalStateException when the value cannot be a segment
	 */
	private static @Nonnull String segment(@Nonnull String value, @Nonnull StoredRow row) {
		if (! SEGMENT.matcher(value).matches()) {
			throw new IllegalStateException("The stored definition " + row.bizId() + " cannot be exported, as " + value +
												" cannot be a folder or file name; correct its module or name");
		}
		return value;
	}
}
