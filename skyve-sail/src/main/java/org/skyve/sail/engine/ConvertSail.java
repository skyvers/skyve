package org.skyve.sail.engine;

import java.io.IOException;
import java.io.PrintStream;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileVisitOption;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Stream;

import org.apache.deltaspike.core.api.provider.BeanManagerProvider;
import org.jboss.weld.environment.se.Weld;
import org.jboss.weld.environment.se.WeldContainer;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.impl.cdi.SkyveCDIProducer;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.RDBMSDynamicPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.persistence.hibernate.HibernateNoContentPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.util.XMLMetaData.SAILRoot;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Scenario;
import org.skyve.metadata.sail.language.Suite;
import org.skyve.metadata.sail.language.SuiteMember;
import org.skyve.persistence.DataStore;
import org.skyve.persistence.DynamicPersistence;
import org.xml.sax.SAXParseException;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.UnmarshalException;

/**
 * Converts a project's SAIL scripts to task drafts outside a running server (decision 181): the command line
 * {@code ConvertSail <customer> <output folder> <suite, script or folder>...}, and what the {@code convertSail} goal of
 * skyve-maven-plugin runs. It boots a repository over the project's metadata, as {@code generateDomain} does, then
 * what the converter needs to read it as a server does ({@link #cdi}, {@link #boot}), and writes, for each script, a folder holding
 * each part's task draft and a report of every step.
 *
 * <p>Each script is read before anything is converted or written, and a script that is missing or does not parse
 * fails the run, naming its file and the line. A step that cannot cross is a line of the report, not a failure. Each
 * draft with no {@code <unresolved>} step is validated as a saved task, and the report gives its problems; a draft
 * with one is not, as the validator refuses it until the step is written. Nothing is sent anywhere: the conversion is
 * local.
 *
 * <p>The conversion starts CDI ({@link #cdi}), which a Bizlet's instantiation injects into, and gives the thread a super user of the
 * customer on a persistence over an in-memory H2 database that holds nothing, as {@code systemDocumentation} and
 * {@code flutter-init} do: the converter reads only metadata, but the executors' context steps find the customer
 * through the thread's user.
 *
 * <p>Threading: the conversion runs on the calling thread, whose persistence the boot gives the user.
 */
public final class ConvertSail {
	/** The exit code of a run that converted every script. */
	static final int CONVERTED = 0;
	/** The exit code of a run refused for what it was given: a missing or unparsable script, an unknown customer. */
	static final int REFUSED = 1;
	/** The exit code of a run with too few arguments. */
	static final int USAGE = 2;
	/** The exit code of a run that failed to write a draft or a report, leaving what it had written. */
	static final int FAILED = 3;
	/** The name of each script's report in its folder. */
	public static final String REPORT = "report.txt";

	/** What the command line takes. */
	private static final String USAGE_TEXT = "Usage: ConvertSail <customer> <output folder> <suite, script or folder>...";
	/** A SAIL file's extension. */
	private static final String XML = ".xml";
	/** The in-memory database of the user's persistence, which nothing writes. */
	private static final String DATABASE_URL = "jdbc:h2:mem:convertSail";

	/**
	 * Prevents instances.
	 */
	private ConvertSail() {
	}

	/**
	 * A script read for conversion.
	 *
	 * @param file the script's file; never {@code null}
	 * @param folder the folder its drafts and report go in, relative to the output folder; never {@code null}
	 * @param scenario the script, as a scenario of one automation or more; never {@code null}
	 */
	record Script(@Nonnull Path file, @Nonnull Path folder, @Nonnull Scenario scenario) {
		// a value
	}

	/**
	 * A refusal of what the converter was given (a script that is missing or does not parse, a folder outside the output
	 * folder, two scripts to one folder, an unknown customer), which the command line exits {@value #REFUSED} for; any
	 * other failure is not a refusal, an {@link IllegalArgumentException} included.
	 */
	static final class Refusal extends IllegalArgumentException {
		private static final long serialVersionUID = 1L;

		/**
		 * Makes a refusal.
		 *
		 * @param message why, naming what was refused; never {@code null}
		 */
		Refusal(@Nonnull String message) {
			super(message);
		}

		/**
		 * Makes a refusal with its cause.
		 *
		 * @param message why, naming what was refused; never {@code null}
		 * @param cause what found it; never {@code null}
		 */
		Refusal(@Nonnull String message, @Nonnull Throwable cause) {
			super(message, cause);
		}
	}

	/**
	 * What a conversion closes once it ends, however it ends, which throws no checked exception.
	 */
	@FunctionalInterface
	private interface Closing extends AutoCloseable {
		/**
		 * Closes it.
		 */
		@Override
		void close();
	}

	/**
	 * What a conversion wrote.
	 *
	 * @param scripts the scripts converted
	 * @param parts the parts of their automations
	 * @param drafts the parts that have a task draft, each written
	 * @param validated the drafts with no unresolved step that validate as saved tasks
	 * @param cannotCross the steps that cannot cross
	 */
	public record Summary(int scripts, int parts, int drafts, int validated, int cannotCross) {
		/**
		 * Returns the summary as a sentence.
		 *
		 * @param output the output folder; never {@code null}
		 * @return the sentence; never {@code null}
		 */
		public @Nonnull String text(@Nonnull Path output) {
			return "Converted " + scripts + " SAIL script(s) to " + parts + " part(s): " + drafts + " task draft(s), " + validated +
					" of them validating as saved tasks, and " + cannotCross + " step(s) that cannot cross, written to " + output;
		}
	}

	/**
	 * Converts SAIL scripts for a customer from the command line, and exits with {@value #CONVERTED} when every script
	 * converted, {@value #REFUSED} when a script is missing or does not parse or the customer does not exist,
	 * {@value #USAGE} with too few arguments, or {@value #FAILED} when anything else fails: a file or folder that cannot
	 * be read or written (leaving the files written before it), Skyve's boot, or the conversion.
	 *
	 * @param args the customer, the output folder, then each suite, script or folder of scripts
	 */
	@SuppressWarnings("java:S106") // the command line's output, as DomainGenerator's: a shell reads it, with no logging set up
	public static void main(@Nonnull String[] args) {
		System.exit(run(args, System.out, System.err));
	}

	/**
	 * Converts SAIL scripts for a customer, as {@link #main} does, without exiting.
	 *
	 * @param args the customer, the output folder, then each suite, script or folder of scripts; never {@code null}
	 * @param out where the summary goes; never {@code null}
	 * @param err where a refusal or a failure goes; never {@code null}
	 * @return the exit code: {@value #CONVERTED}, {@value #REFUSED}, {@value #USAGE} or {@value #FAILED}
	 */
	static int run(@Nonnull String[] args, @Nonnull PrintStream out, @Nonnull PrintStream err) {
		if (args.length < 3) {
			err.println(USAGE_TEXT);
			return USAGE;
		}
		List<Path> paths = new ArrayList<>(args.length - 2);
		for (int i = 2; i < args.length; i++) {
			paths.add(Path.of(args[i]));
		}
		Path output = Path.of(args[1]);
		try {
			ProvidedRepositoryFactory.set(new LocalDesignRepository());
			Customer customer = ProvidedRepositoryFactory.getNullSafe().getCustomer(args[0]);
			if (customer == null) {
				throw new Refusal("Customer " + args[0] + " does not exist");
			}
			out.println(convert(customer, paths, output).text(output));
			return CONVERTED;
		}
		catch (Refusal e) {
			err.println(e.getMessage());
			return REFUSED;
		}
		catch (RuntimeException | Error e) { // NOSONAR java:S1181 a command line's exit code: anything but a refusal, an Error included, is a failure, never the JVM's exit 1
			// not a refusal of what was given, so its type and causes, as a failure of Skyve's boot may have no message
			err.println(e);
			for (Throwable cause = e.getCause(); cause != null; cause = cause.getCause()) {
				err.println("  caused by " + cause);
			}
			return FAILED;
		}
	}

	/**
	 * Converts SAIL scripts for a customer in a JVM that is not running Skyve, once the repository of the customer's
	 * metadata is set, on a thread with no Skyve persistence bound and in a JVM with no Skyve session factory built:
	 * reads every script ({@link #read}), so that a script that is missing or does not parse fails before anything is
	 * booted or written, refuses a thread with a persistence bound or a JVM with a factory built (it would convert
	 * against their database), then starts CDI ({@link #cdi}) and boots what the converter needs ({@link #boot}),
	 * writes the drafts and reports ({@link #write}), and then closes the thread's persistence and unbinds it with its
	 * user, closes the session factory it built, puts back the data store and persistence classes it found, and stops
	 * CDI, whether the conversion ended or failed. So nothing of it is left in a JVM that goes on, such as Maven's, and
	 * it can run again in it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param paths each suite, script or folder of scripts; never {@code null}
	 * @param output the output folder, made if it does not exist; never {@code null}
	 * @return what was written; never {@code null}
	 * @throws Refusal if there is no path, a path or a suite's member is missing, a file does not parse
	 * 			(naming the file and the line), a suite's member is not a normalised path inside the suite's folder, a
	 * 			script's folder would not be inside the output folder (a file named {@code ...xml}, say), or two scripts
	 * 			would write to the same folder
	 * @throws IllegalStateException if a Skyve persistence is bound to the thread (it would be converted against, its
	 * 			user replaced, and committed) or a Skyve session factory is built in the JVM (it would be converted
	 * 			against); any other failure of Skyve's boot or the conversion is thrown as it is, never as a
	 * 			{@link Refusal}
	 * @throws UncheckedIOException if a file or folder cannot be read or written, leaving the files written before it
	 */
	public static @Nonnull Summary convert(@Nonnull Customer customer, @Nonnull List<Path> paths, @Nonnull Path output) {
		List<Script> scripts = read(paths);
		// before anything is booted or changed
		if (AbstractPersistence.isPresent()) {
			throw new IllegalStateException("A SAIL conversion boots a Skyve persistence of its own, over an empty in-memory database, so it runs only on a thread with none bound; " +
												"this thread has one (an earlier goal in the build, say), which it would convert against and commit");
		}
		if (AbstractHibernatePersistence.Factory.isBuilt()) {
			throw new IllegalStateException("A SAIL conversion builds Skyve's session factory over an empty in-memory database of its own, so it runs only in a JVM with none built; " +
												"this JVM has one (an earlier goal in the build, say), whose database it would convert against");
		}
		DataStore dataStore = UtilImpl.DATA_STORE;
		boolean ddlSync = UtilImpl.DDL_SYNC;
		Class<? extends AbstractPersistence> persistence = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> dynamicPersistence = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		// closed in reverse: the thread's persistence, then the session factory, then CDI, each even if one before it
		// fails, with a failure to close added to the conversion's own, if it failed, rather than hiding it
		try (WeldContainer cdi = cdi().initialize();
				Closing factory = AbstractHibernatePersistence.Factory::close;
				Closing thread = ConvertSail::closePersistence) {
			boot(customer);
			return write(customer, scripts, output);
		}
		finally {
			UtilImpl.DATA_STORE = dataStore;
			UtilImpl.DDL_SYNC = ddlSync;
			AbstractPersistence.IMPLEMENTATION_CLASS = persistence;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = dynamicPersistence;
		}
	}

	/**
	 * Returns the CDI that the converter needs, which a Bizlet's instantiation injects into: Skyve's producers and
	 * DeltaSpike's bean manager provider, which injection finds the container through, only, as a project's classpath
	 * holds bean archives, such as OmniFaces', that need a web request.
	 *
	 * @return the CDI, not yet started; never {@code null}
	 */
	private static @Nonnull Weld cdi() {
		Weld weld = new Weld().disableDiscovery();
		weld.addPackage(true, SkyveCDIProducer.class);
		weld.addExtension(new BeanManagerProvider());
		return weld;
	}

	/**
	 * Boots what the converter needs in a JVM that is not running Skyve, once the repository of the customer's metadata
	 * is set and CDI is started ({@link #cdi}): a super user of the customer for the calling thread, on a persistence over
	 * an in-memory H2 database that holds nothing.
	 *
	 * <p>Side effects: sets Skyve's data store and persistence implementation for the JVM, builds the session factory
	 * over that data store, and binds a persistence with that user to the thread, all of which {@link #convert} closes or
	 * puts back.
	 *
	 * @param customer the customer; never {@code null}
	 */
	private static void boot(@Nonnull Customer customer) {
		UtilImpl.DATA_STORE = new DataStore("org.h2.Driver", DATABASE_URL, "user", "password", "org.skyve.impl.persistence.hibernate.dialect.H2SpatialDialect");
		UtilImpl.DDL_SYNC = false;
		AbstractPersistence.IMPLEMENTATION_CLASS = HibernateNoContentPersistence.class;
		AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = RDBMSDynamicPersistence.class;
		// the first time, initialising Skyve's persistence builds it; after an earlier conversion closed it, this does
		AbstractHibernatePersistence.Factory.build();
		SuperUser user = new SuperUser();
		String name = ConvertSail.class.getSimpleName();
		user.setCustomerName(customer.getName());
		user.setName(name);
		user.setId(name);
		AbstractPersistence.get().setUser(user);
	}

	/**
	 * Closes the persistence that {@link #boot} bound to the thread, if it was bound, and unbinds it with its user.
	 */
	private static void closePersistence() {
		if (AbstractPersistence.isPresent()) {
			AbstractPersistence.get().commit(true);
		}
	}

	/**
	 * Reads the scripts to convert: a suite's members (relative to its folder, its set-ups and restore included), a
	 * script (a scenario or an automation), or each script in a folder and below it, in path order (a suite found in a
	 * folder is not read again for its members, which are scripts in it). Each script's folder in the output is named
	 * after the suite, script or folder it came from and its path there, without {@code .xml}.
	 *
	 * <p>Complexity: O(f) in the files read, each parsed once.
	 *
	 * @param paths each suite, script or folder of scripts; never {@code null}
	 * @return the scripts, in the order given; never {@code null}
	 * @throws Refusal if there is no path, a path or a suite's member is missing, a file does not parse
	 * 			(naming the file and the line), a suite's member is not a normalised path inside the suite's folder, a
	 * 			script's folder would not be inside the output folder (a file named {@code ...xml}, say), or two scripts
	 * 			would write to the same folder
	 */
	static @Nonnull List<Script> read(@Nonnull List<Path> paths) {
		if (paths.isEmpty()) {
			throw new Refusal("Name the SAIL suites, scripts or folders to convert");
		}
		List<Script> result = new ArrayList<>();
		for (Path path : paths) {
			if (Files.isDirectory(path)) {
				folder(path, result);
			}
			else if (! Files.isRegularFile(path)) {
				throw new Refusal("The SAIL suite, script or folder " + path + " does not exist");
			}
			else if (root(path) == SAILRoot.SUITE) {
				suite(path, result);
			}
			else {
				result.add(new Script(path, Path.of(stem(path)), scenario(path)));
			}
		}
		// a suite's member is a normalised path inside the suite's folder (Suite refuses an absolute path and an empty,
		// . or .. segment as it is read), but a folder named after a file (...xml or ...suite.xml is ..) need not be
		Set<Path> folders = new HashSet<>();
		for (Script script : result) {
			Path folder = script.folder();
			checkInside(script.file(), folder);
			if (! folders.add(folder)) {
				throw new Refusal("Two SAIL scripts would write to " + folder + ", the second " + script.file() + ": name them apart");
			}
		}
		return result;
	}

	/**
	 * Refuses a script's folder that would not be a folder inside the output folder: one with an empty, {@code .} or
	 * {@code ..} name, as a folder named after a file can have ({@code ...xml} is {@code ..}).
	 *
	 * @param file the script's file; never {@code null}
	 * @param folder its folder, relative to the output folder; never {@code null}
	 * @throws Refusal if the folder has such a name, naming the file and the folder
	 */
	private static void checkInside(@Nonnull Path file, @Nonnull Path folder) {
		for (Path name : folder) {
			String text = name.toString();
			if (text.isEmpty() || ".".equals(text) || "..".equals(text)) {
				throw new Refusal("The SAIL script " + file + " would write to the folder '" + folder +
													"', which is not a folder inside the output folder: rename it, or its suite, so that no name without .xml is empty, . or ..");
			}
		}
	}

	/**
	 * Reads each script in a folder and below it, following linked folders.
	 *
	 * @param folder the folder; never {@code null}
	 * @param scripts the scripts read, added to; never {@code null}
	 */
	private static void folder(@Nonnull Path folder, @Nonnull List<Script> scripts) {
		List<Path> files;
		try (Stream<Path> walk = Files.walk(folder, FileVisitOption.FOLLOW_LINKS)) {
			files = walk.filter(file -> Files.isRegularFile(file) && file.getFileName().toString().endsWith(XML)).sorted().toList();
		}
		catch (IOException e) {
			throw new UncheckedIOException("Could not list the SAIL folder " + folder, e);
		}
		catch (UncheckedIOException e) {
			// a folder below it that cannot be listed, or a link that loops back
			throw new UncheckedIOException("Could not list the SAIL folder " + folder, e.getCause());
		}
		Path name = folder.toAbsolutePath().normalize().getFileName();
		Path base = (name == null) ? Path.of("") : name;
		for (Path file : files) {
			if (root(file) != SAILRoot.SUITE) {
				Path relative = folder.relativize(file);
				scripts.add(new Script(file, base.resolve(withoutXml(relative)), scenario(file)));
			}
		}
	}

	/**
	 * Reads a suite's members.
	 *
	 * @param suite the suite's file; never {@code null}
	 * @param scripts the scripts read, added to; never {@code null}
	 */
	private static void suite(@Nonnull Path suite, @Nonnull List<Script> scripts) {
		Suite parsed;
		try {
			parsed = XMLMetaData.unmarshalSAILSuiteFile(suite.toString());
		}
		catch (RuntimeException e) {
			throw unparsable(suite, e);
		}
		Path parent = suite.toAbsolutePath().getParent();
		Path base = Path.of(stem(suite));
		for (SuiteMember member : parsed.getAllMembers()) {
			String file = member.getFile();
			Path path = (parent == null) ? Path.of(file) : parent.resolve(file);
			if (! Files.isRegularFile(path)) {
				throw new Refusal("The SAIL suite " + suite + " has the member " + file + ", which does not exist at " + path);
			}
			scripts.add(new Script(path, base.resolve(withoutXml(Path.of(file))), scenario(path)));
		}
	}

	/**
	 * Returns a SAIL file's root element.
	 *
	 * @param file the file; never {@code null}
	 * @return the root; never {@code null}
	 * @throws Refusal if the file is not SAIL, naming it and the line
	 */
	private static @Nonnull SAILRoot root(@Nonnull Path file) {
		try {
			return XMLMetaData.sailRootOfFile(file.toString());
		}
		catch (RuntimeException e) {
			throw unparsable(file, e);
		}
	}

	/**
	 * Parses a script.
	 *
	 * @param file the script's file; never {@code null}
	 * @return the script as a scenario; never {@code null}
	 * @throws Refusal if it does not parse, naming the file and the line
	 */
	private static @Nonnull Scenario scenario(@Nonnull Path file) {
		try {
			return XMLMetaData.unmarshalSAILScenarioFile(file.toString());
		}
		catch (RuntimeException e) {
			throw unparsable(file, e);
		}
	}

	/**
	 * Returns the failure of a file that does not parse, naming the file and, where the parser gives one, the line and
	 * column: {@code <file>:<line>:<column>: <message>}.
	 *
	 * @param file the file; never {@code null}
	 * @param e what the parser threw; never {@code null}
	 * @return the failure; never {@code null}
	 */
	private static @Nonnull Refusal unparsable(@Nonnull Path file, @Nonnull RuntimeException e) {
		Throwable cause = e;
		while (cause != null) {
			if (cause instanceof SAXParseException parse) {
				return new Refusal(file + ":" + parse.getLineNumber() + ':' + parse.getColumnNumber() + ": " + parse.getMessage(), e);
			}
			Throwable linked = (cause instanceof UnmarshalException unmarshal) ? unmarshal.getLinkedException() : null;
			cause = (linked != null) ? linked : cause.getCause();
		}
		return new Refusal(file + ": " + e.getMessage(), e);
	}

	/**
	 * Converts scripts read by {@link #read} and writes, in each script's folder under the output folder, each part's task
	 * draft ({@code <nn>-<task name>.xml}, numbered from 01 across the script's automations) and {@value #REPORT}: for
	 * each part, every step as the converter reports it, then its draft's file, decisions and validation. A file of the
	 * same name is replaced; no other file is touched. The thread must have a user of the customer.
	 *
	 * <p>Complexity: O(s) in the scripts' steps, as {@link SailTaskConverter#convert} is, plus a validation of each draft
	 * with no unresolved step.
	 *
	 * @param customer the customer whose metadata the scripts are converted against; never {@code null}
	 * @param scripts the scripts; never {@code null}
	 * @param output the output folder, made if it does not exist; never {@code null}
	 * @return what was written; never {@code null}
	 * @throws UncheckedIOException if a file cannot be written
	 */
	static @Nonnull Summary write(@Nonnull Customer customer, @Nonnull List<Script> scripts, @Nonnull Path output) {
		Tally tally = new Tally();
		for (Script script : scripts) {
			write(customer, script, output.resolve(script.folder()), tally);
		}
		return new Summary(scripts.size(), tally.parts, tally.drafts, tally.validated, tally.cannotCross);
	}

	/**
	 * What {@link #write(Customer, List, Path)} has written so far.
	 */
	private static final class Tally {
		/** The parts converted. */
		private int parts;
		/** The drafts written. */
		private int drafts;
		/** The drafts that validate as saved tasks. */
		private int validated;
		/** The steps that cannot cross. */
		private int cannotCross;
	}

	/**
	 * Converts a script and writes its drafts and {@value #REPORT} to its folder.
	 *
	 * @param customer the customer; never {@code null}
	 * @param script the script; never {@code null}
	 * @param folder its folder; never {@code null}
	 * @param tally what was written, added to; never {@code null}
	 * @throws UncheckedIOException if a file cannot be written
	 */
	private static void write(@Nonnull Customer customer, @Nonnull Script script, @Nonnull Path folder, @Nonnull Tally tally) {
		StringBuilder report = new StringBuilder(4096);
		report.append(script.file()).append('\n');
		int part = 0;
		for (Automation automation : script.scenario().getAutomations()) {
			for (SailConversion conversion : SailTaskConverter.convert(customer, automation)) {
				part++;
				report.append('\n').append(conversion.text());
				tally.cannotCross += cannotCross(conversion);
				String module = module(conversion);
				if (module == null) {
					report.append("  No draft: no call of the part names a module.\n");
				}
				else {
					// the converter drafts exactly the parts with a call that names a module
					TaskDraft draft = Objects.requireNonNull(conversion.draft(), "the draft of a part whose call names a module");
					String file = String.format("%02d-%s.xml", Integer.valueOf(part), draft.task().getName());
					writeFile(folder.resolve(file), draft.xml());
					tally.drafts++;
					if (draft(report, file, customer, module, draft)) {
						tally.validated++;
					}
				}
			}
		}
		tally.parts += part;
		writeFile(folder.resolve(REPORT), report.toString());
	}

	/**
	 * Returns how many of a part's steps cannot cross.
	 *
	 * @param conversion the part; never {@code null}
	 * @return the count
	 */
	private static int cannotCross(@Nonnull SailConversion conversion) {
		int result = 0;
		for (SailStepReport line : conversion.report()) {
			if (line.result() == SailStepReport.Result.CANNOT_CROSS) {
				result++;
			}
		}
		return result;
	}

	/**
	 * Reports a part's draft: its file, its decisions, and its validation as a saved task when it has no unresolved
	 * step.
	 *
	 * @param report the report, added to; never {@code null}
	 * @param file the draft's file name; never {@code null}
	 * @param customer the customer; never {@code null}
	 * @param module the module of the part's first call that names one, the draft's; never {@code null}
	 * @param draft the part's draft; never {@code null}
	 * @return {@code true} if the draft has no unresolved step and validates as a saved task
	 */
	private static boolean draft(@Nonnull StringBuilder report,
									@Nonnull String file,
									@Nonnull Customer customer,
									@Nonnull String module,
									@Nonnull TaskDraft draft) {
		report.append("  Draft: ").append(file).append('\n');
		for (DraftDecision decision : draft.decisions()) {
			report.append("  Decision ").append(decision.code()).append(": ").append(decision.message()).append('\n');
		}
		int unresolved = draft.unresolved().size();
		if (unresolved > 0) {
			report.append("  Not validated: ").append(unresolved).append(" unresolved step(s) to write or remove first.\n");
			return false;
		}
		List<TaskProblem> problems = TaskValidator.validate(customer,
															customer.getModule(module),
															XMLMetaData.unmarshalTaskString(draft.xml()),
															TaskStore.saved);
		if (problems.isEmpty()) {
			report.append("  Validates as a saved task of ").append(module).append(".\n");
			return true;
		}
		report.append("  Does not validate as a saved task of ").append(module).append(":\n");
		for (TaskProblem problem : problems) {
			report.append("    ").append(StoredTasks.line(problem)).append('\n');
		}
		return false;
	}

	/**
	 * Returns the module of a part's first call that names one, which is its draft's module: the converter drafts
	 * exactly the parts that have one.
	 *
	 * @param conversion the part; never {@code null}
	 * @return the module, or {@code null} when no call of the part names one
	 */
	private static @Nullable String module(@Nonnull SailConversion conversion) {
		for (DraftStep step : conversion.steps()) {
			if (step instanceof DraftCall call) {
				String module = call.module();
				if (module != null) {
					return module;
				}
			}
		}
		return null;
	}

	/**
	 * Writes a file as UTF-8, making its folder.
	 *
	 * @param file the file; never {@code null}
	 * @param text the text; never {@code null}
	 * @throws UncheckedIOException if it cannot be written
	 */
	private static void writeFile(@Nonnull Path file, @Nonnull String text) {
		try {
			Path parent = file.getParent();
			if (parent != null) {
				Files.createDirectories(parent);
			}
			Files.writeString(file, text, StandardCharsets.UTF_8);
		}
		catch (IOException e) {
			throw new UncheckedIOException("Could not write " + file, e);
		}
	}

	/**
	 * Returns a file's name without its {@code .xml}, and a suite's without {@code .suite.xml}.
	 *
	 * @param file the file; never {@code null}
	 * @return the name; never {@code null}
	 */
	private static @Nonnull String stem(@Nonnull Path file) {
		String name = withoutXml(file.getFileName()).toString();
		return name.endsWith(".suite") ? name.substring(0, name.length() - 6) : name;
	}

	/**
	 * Returns a relative path without its file's {@code .xml}.
	 *
	 * @param path the path; never {@code null}
	 * @return the path; never {@code null}
	 */
	private static @Nonnull Path withoutXml(@Nonnull Path path) {
		String text = path.toString();
		return Path.of(text.endsWith(XML) ? text.substring(0, text.length() - XML.length()) : text);
	}
}
