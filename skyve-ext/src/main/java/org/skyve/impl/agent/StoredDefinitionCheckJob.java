package org.skyve.impl.agent;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.CancellationException;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.function.Function;

import org.quartz.DisallowConcurrentExecution;
import org.quartz.Job;
import org.quartz.JobExecutionContext;
import org.quartz.JobExecutionException;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.StoredDefinitionStore.StoredRow;
import org.skyve.impl.mail.MailServiceStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.customer.CustomerModuleRoleMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerRoleMetaData;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.customer.CustomerRole;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.Mail;
import org.skyve.util.MailDispatchOutcome;
import org.skyve.util.MailDispatchOutcome.DispatchStatus;
import org.skyve.util.OWASP;
import org.skyve.util.SecurityUtil;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The startup check of stored agent tasks (the third of decision 12's four validation points): once, at startup, on an
 * instance that schedules jobs, for each customer that had agent roles then ({@link #CUSTOMER_NAMES}), it validates
 * every row of {@code admin.Task}, of either namespace, enabled or not, against the customer's metadata with the rules
 * of the row's store (P18) and the policies of Java actions read (P10), as the row's save does
 * ({@link StoredTasks#validate(Customer, String, String, String, TaskStore, boolean)}).
 *
 * <p>It writes each row's state, errors and errors digest by SQL, only when the digest changed
 * ({@link StoredDefinitionStore#markStatus}), and for each {@code system} row compares the file task's digest with
 * the one the override was made from, marking {@code fileChangedTime} when they differ (or the file is gone or cannot
 * be read) and none is marked yet (decision 43: staleness is visible). The server always starts: nothing is skipped
 * and nothing fails the start (decision 12, P17). An invalid row stays listed, its runs refused {@code taskInvalid}.
 *
 * <p>A row is checked on its own: a row that a write past Skyve left without a required column, or whose check throws,
 * is marked invalid with that as its problem, and the check goes on to the next row (reporting, not skipping).
 *
 * <p>It tells people only of the rows it changed, so that a restart, or a second node making the same writes, tells no
 * one twice: once per customer per run, each owner of a row newly invalid by a cockpit notification of their rows, each
 * {@code admin.AgentAdministrator} by one of every row newly invalid or newly stale, and the security log by one entry,
 * which Skyve emails to the security notifications address (else the support address) when email is configured. An
 * owner who cannot use the cockpit ({@link User#canUseCockpit()}) is emailed instead, at their contact's email
 * address, through Skyve's mail service: which of their tasks (module and name) are now invalid and that "Agent
 * Tasks" shows the problems, never the XML or the problem text. An owner who cannot use the cockpit and is not
 * emailed (no email address, no mail service configured, which includes SMTP to {@code localhost}, Skyve's marker of
 * email not configured, or a send that was not handed off) is named in the security log entry as not told, with the
 * reason; a send that fails later, on the mail thread, is logged by the mail service and the owner counts as told.
 * An owner who is gone, inactive, or whose roles cannot be read is told by no one, and the row shows invalid in the
 * Tasks list.
 *
 * <p>A customer whose admin module does not list {@code admin.Task} (its own copy of {@code admin.xml}) has no stored
 * tasks: it is logged at WARN and left. A customer's check that fails is logged, its writes rolled back, and the job
 * goes on to the next customer, then fails naming each customer that failed.
 *
 * <p>Runs are never concurrent.
 */
@DisallowConcurrentExecution
public class StoredDefinitionCheckJob implements Job {
	/**
	 * The key, in the job's data, of the names of the customers that have agent roles, as
	 * {@link #getAgentCustomerNames()} worked them out at startup: a {@code List<String>}.
	 */
	public static final String CUSTOMER_NAMES = "storedDefinitionCustomerNames";

	/** The name and id of the super user the check runs as in each customer. */
	static final String USER_NAME = "storedDefinitionCheck";
	/** The type of the security log entry of a customer's newly invalid or stale stored tasks. */
	static final String SECURITY_EVENT = "Stored Agent Task Invalid";
	/** The title of an owner's notification, and the subject of their email, of their rows newly invalid. */
	static final String OWNER_TITLE = "Your stored agent tasks are invalid";
	/** The most lines of problems in one notification or security log entry; the rest are counted. */
	static final int MAX_LINES = 20;

	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(StoredDefinitionCheckJob.class);

	/**
	 * A row the check changed: newly invalid, or an override whose file task newly changed.
	 *
	 * @param ownerId the owner's user bizId; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param name the task's name; never {@code null}
	 * @param line what to tell of it, starting with its namespace, module and name; never {@code null}
	 */
	record Found(@Nonnull String ownerId, @Nonnull String module, @Nonnull String name, @Nonnull String line) {
		// a value
	}

	/**
	 * What one customer's check found.
	 *
	 * @param rows the rows checked
	 * @param invalid the rows that are invalid
	 * @param newlyInvalid the rows this check marked invalid, or marked with other problems; never {@code null}
	 * @param newlyStale the overrides whose file task this check found changed; never {@code null}
	 */
	record Findings(int rows, int invalid, @Nonnull List<Found> newlyInvalid, @Nonnull List<Found> newlyStale) {
		// a value
	}

	/**
	 * Checks the stored tasks of every customer named in the job's data, or, with none there, of every customer with
	 * agent roles.
	 *
	 * @param context the Quartz context, whose job data holds {@link #CUSTOMER_NAMES}, or {@code null}
	 * @throws JobExecutionException naming every customer whose check failed, with the first failure as its cause and
	 * 			the others suppressed by it
	 */
	@Override
	public void execute(@Nullable JobExecutionContext context) throws JobExecutionException {
		Object given = (context == null) ? null : context.getMergedJobDataMap().get(CUSTOMER_NAMES);
		List<String> customerNames = new ArrayList<>();
		if (given instanceof List<?> list) {
			for (Object name : list) {
				customerNames.add((String) name);
			}
		}
		else {
			customerNames.addAll(getAgentCustomerNames());
		}
		Timestamp now = new Timestamp(System.currentTimeMillis());
		List<String> failures = new ArrayList<>();
		Exception cause = null;
		for (String customerName : customerNames) {
			try {
				check(customerName, now);
			}
			catch (RuntimeException e) {
				LOGGER.error("The stored agent task check of customer {} failed", customerName, e);
				failures.add(customerName + ": " + e.getMessage());
				if (cause == null) {
					cause = e;
				}
				else {
					cause.addSuppressed(e);
				}
			}
		}
		if (cause != null) {
			throw new JobExecutionException("The stored agent task check failed for " + failures.size() + " customer(s):\n" +
												String.join("\n", failures),
											cause);
		}
	}

	/**
	 * Returns the names of the customers that have agent roles: the installation's customer, or every customer.
	 *
	 * @return a new list; never {@code null}
	 */
	public static @Nonnull List<String> getAgentCustomerNames() {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		String installationCustomerName = UtilImpl.CUSTOMER;
		List<String> customerNames = (installationCustomerName == null) ?
										repository.getAllCustomerNames() :
										List.of(installationCustomerName);
		List<String> result = new ArrayList<>(customerNames.size());
		for (String customerName : customerNames) {
			Customer customer = repository.getCustomer(customerName);
			if ((customer instanceof CustomerImpl impl) && (! impl.getAgentRoles().isEmpty())) {
				result.add(customerName);
			}
		}
		return result;
	}

	/**
	 * Checks one customer's stored tasks as its super user, in a transaction of its own that commits the marks, then
	 * tells people of what changed.
	 *
	 * @param customerName the customer; never {@code null}
	 * @param now the time of the check; never {@code null}
	 * @return what the check found; never {@code null}
	 */
	static @Nonnull Findings check(@Nonnull String customerName, @Nonnull Timestamp now) {
		AbstractPersistence persistence = AbstractPersistence.get();
		SuperUser user = new SuperUser();
		user.setCustomerName(customerName);
		user.setName(USER_NAME);
		user.setId(USER_NAME);
		try {
			persistence.setUser(user);
			persistence.begin();
			Customer customer = user.getCustomer();
			if (! StoredTasks.hasDocument(customer, StoredTasks.TASK_DOCUMENT_NAME)) {
				LOGGER.warn("Customer {} has agent roles but its admin module does not list {}, so it has no stored agent tasks to check",
								customerName, StoredTasks.TASK_DOCUMENT_NAME);
				return new Findings(0, 0, List.of(), List.of());
			}
			Findings result = mark(customer, now);
			persistence.commit(false);
			persistence.begin();
			LOGGER.info("Checked the {} stored agent tasks of customer {}: {} invalid, {} newly invalid, {} overrides newly stale",
							Integer.valueOf(result.rows()), customerName, Integer.valueOf(result.invalid()),
							Integer.valueOf(result.newlyInvalid().size()), Integer.valueOf(result.newlyStale().size()));
			tell(customer, result);
			return result;
		}
		finally {
			try {
				persistence.rollback();
			}
			finally {
				persistence.commit(true);
			}
		}
	}

	/**
	 * Validates every row of the customer and marks what changed.
	 *
	 * @param customer the customer; never {@code null}
	 * @param now the time of the check; never {@code null}
	 * @return what the check found; never {@code null}
	 */
	private static @Nonnull Findings mark(@Nonnull Customer customer, @Nonnull Timestamp now) {
		List<StoredRow> rows = StoredDefinitionStore.all(StoredTasks.TASK_DOCUMENT_NAME);
		int invalid = 0;
		List<Found> newlyInvalid = new ArrayList<>();
		List<Found> newlyStale = new ArrayList<>();
		for (StoredRow row : rows) {
			String namespace = row.namespace();
			boolean system = StoredTasks.SYSTEM.equals(namespace);
			String moduleName = row.module();
			String name = row.name();
			String bizId = row.bizId();
			String ownerId = row.ownerId();
			String errors = errors(customer, row, system);
			String key = namespace + ' ' + moduleName + '.' + name;
			boolean rowInvalid = ! errors.isEmpty();
			if (rowInvalid) {
				invalid++;
			}
			if (StoredDefinitionStore.markStatus(StoredTasks.TASK_DOCUMENT_NAME, bizId, errors, now) && rowInvalid) {
				newlyInvalid.add(new Found(ownerId, moduleName, name, key + ": " + errors.replace("\n", "\n    ")));
			}
			if (system &&
					(! Objects.equals(fileDigest(customer, moduleName, name), row.overridesDigest())) &&
					StoredDefinitionStore.markFileChanged(StoredTasks.TASK_DOCUMENT_NAME, bizId, now)) {
				newlyStale.add(new Found(ownerId, moduleName, name, key + ": the task file changed since the override was made from it"));
			}
		}
		return new Findings(rows.size(), invalid, newlyInvalid, newlyStale);
	}

	/**
	 * Returns a task's module and name as its owner knows them: the module's title when the customer has the module,
	 * else its name, then a full stop and the task's name.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the task's module; never {@code null}
	 * @param name the task's name; never {@code null}
	 * @return the text; never {@code null}
	 */
	private static @Nonnull String taskName(@Nonnull Customer customer, @Nonnull String moduleName, @Nonnull String name) {
		Module module = StoredTasks.findModule(customer, moduleName);
		return ((module == null) ? moduleName : module.getLocalisedTitle()) + '.' + name;
	}

	/**
	 * Returns a row's problems as {@link StoredTasks#errorLines} writes them: the row's own problem when a write past
	 * Skyve left it without a required column, else the validator's, or the check's failure when the validator throws,
	 * so that one bad row is that row's problem and the check goes on to the others.
	 *
	 * @param customer the customer; never {@code null}
	 * @param row the row; never {@code null}
	 * @param system whether it is a {@code system} row
	 * @return the problems, one a line, or empty when the row is valid; never {@code null}
	 */
	private static @Nonnull String errors(@Nonnull Customer customer, @Nonnull StoredRow row, boolean system) {
		String problem = row.problem();
		if (problem != null) {
			return problem;
		}
		try {
			return StoredTasks.errorLines(StoredTasks.validate(customer,
																row.module(),
																row.name(),
																row.xml(),
																system ? TaskStore.system : TaskStore.saved,
																true).problems());
		}
		catch (RuntimeException e) {
			LOGGER.error("The check of stored agent task {} of customer {} failed, so it is marked invalid", row.bizId(), customer.getName(), e);
			return "The check failed: " + e;
		}
	}

	/**
	 * Returns the digest of the file task an override replaces, as the customer's metadata loads it now.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the task's module; never {@code null}
	 * @param name the task's name; never {@code null}
	 * @return the digest, or {@code null} when the customer has no such module or task file, or it cannot be read
	 */
	private static @Nullable String fileDigest(@Nonnull Customer customer, @Nonnull String moduleName, @Nonnull String name) {
		Module module = StoredTasks.findModule(customer, moduleName);
		if (module == null) {
			return null;
		}
		try {
			String text = StoredTasks.fileText(customer, module, name);
			return (text == null) ? null : StoredTasks.digest(text);
		}
		catch (MetaDataException e) {
			LOGGER.warn("The task file {}.{} of customer {} cannot be read, so its override is marked stale", moduleName, name, customer.getName(), e);
			return null;
		}
	}

	/**
	 * Tells the owners of the rows newly invalid (in the cockpit, or by email when they cannot use it), the customer's
	 * agent administrators and the security log (emailed) what the check changed; nothing when it changed nothing. A
	 * failure while telling one owner is logged at ERROR, and the other owners and the security log are still told: the
	 * marks are committed, so the next check tells no one of these rows again.
	 *
	 * @param customer the customer; never {@code null}
	 * @param findings what the check found; never {@code null}
	 */
	private static void tell(@Nonnull Customer customer, @Nonnull Findings findings) {
		List<Found> newlyInvalid = findings.newlyInvalid();
		List<Found> newlyStale = findings.newlyStale();
		int invalidCount = newlyInvalid.size();
		int staleCount = newlyStale.size();
		if ((invalidCount == 0) && (staleCount == 0)) {
			return;
		}
		List<String> all = new ArrayList<>(invalidCount + staleCount);
		for (Found found : newlyInvalid) {
			all.add(found.line());
		}
		for (Found found : newlyStale) {
			all.add(found.line());
		}
		String title = "Stored agent tasks need attention";
		Set<String> administratorIds = new TreeSet<>(administratorIds((CustomerImpl) customer));
		for (String administratorId : administratorIds) {
			notify(customer, administratorId, title, all);
		}
		Map<String, List<Found>> byOwner = new LinkedHashMap<>();
		for (Found found : newlyInvalid) {
			byOwner.computeIfAbsent(found.ownerId(), k -> new ArrayList<>()).add(found);
		}
		List<String> untold = new ArrayList<>();
		String customerName = customer.getName();
		for (Map.Entry<String, List<Found>> owner : byOwner.entrySet()) {
			String ownerId = owner.getKey();
			try {
				tellOwner(customer, ownerId, owner.getValue(), administratorIds.contains(ownerId), untold);
			}
			catch (RuntimeException e) {
				LOGGER.error("Owner {} of customer {} could not be told of their stored agent tasks newly invalid", ownerId, customerName, e);
			}
		}
		// the security log's email is HTML, and the lines echo expressions and parser text, so they go escaped; the
		// cockpit shows a notification's text as text, so it goes as it is
		SecurityUtil.log(SECURITY_EVENT,
							"The startup check found " + invalidCount + " stored agent task(s) of customer " + customerName +
								" newly invalid and " + staleCount + " override(s) newly stale:\n" + OWASP.escapeHtml(text(all)) + notTold(untold),
							true);
	}

	/**
	 * Returns the security log's line naming the owners not told, as they cannot use the cockpit and could not be
	 * emailed, each with the reason, escaped for the log's HTML email: at most {@value #MAX_LINES} of them and a count
	 * of the rest, or nothing when every owner was told.
	 *
	 * @param untold the owners' user names, each with the reason in brackets; never {@code null}
	 * @return the line, starting with a new line, or the empty string; never {@code null}
	 */
	static @Nonnull String notTold(@Nonnull List<String> untold) {
		return untold.isEmpty() ?
				"" :
				"\nNot told, as they cannot use the cockpit and could not be emailed: " + OWASP.escapeHtml(text(untold).replace("\n", ", "));
	}

	/**
	 * Tells an owner of their rows newly invalid: by a cockpit notification of the rows when they can use the cockpit
	 * (unless they are an agent administrator, whose notification of every row names them), else by an email naming
	 * the tasks, at their contact's email address. An owner who cannot use the cockpit and has no email address, whose
	 * server sends no mail ({@link MailServiceStaticSingleton#isMailUnconfigured()}: the no-op service, or SMTP with no
	 * server or {@code localhost}), or whose email was not handed off ({@link #handedOff}) is added to the owners not
	 * told, with the reason. An owner who is gone, inactive, or whose roles cannot be read is not told, and not named.
	 *
	 * @param customer the customer; never {@code null}
	 * @param ownerId the owner's user bizId; never {@code null}
	 * @param found the owner's rows newly invalid; never {@code null}
	 * @param administrator whether the owner is an agent administrator, already notified of every row
	 * @param untold the owners not told so far, each as their user name with the reason in brackets, which this adds
	 * 			to; never {@code null}
	 */
	private static void tellOwner(@Nonnull Customer customer,
									@Nonnull String ownerId,
									@Nonnull List<Found> found,
									boolean administrator,
									@Nonnull List<String> untold) {
		User owner = user(customer, ownerId);
		if (owner == null) {
			return;
		}
		if (owner.canUseCockpit()) {
			if (! administrator) {
				List<String> lines = new ArrayList<>(found.size());
				for (Found row : found) {
					lines.add(row.line());
				}
				EXT.getCockpit().notify(owner).title(OWNER_TITLE).text(text(lines)).send();
			}
			return;
		}
		String ownerName = owner.getName();
		String email = email(ownerId);
		if (email == null) {
			untold.add(ownerName + " (no email address)");
			return;
		}
		if (MailServiceStaticSingleton.isMailUnconfigured()) {
			untold.add(ownerName + " (no mail service is configured)");
			return;
		}
		List<String> tasks = new ArrayList<>(found.size());
		for (Found row : found) {
			tasks.add(taskName(customer, row.module(), row.name()));
		}
		if (! handedOff(new Mail().addTo(email).subject(OWNER_TITLE).body(ownerMail(tasks)).html())) {
			untold.add(ownerName + " (the email was not sent)");
		}
	}

	/**
	 * Hands an email to Skyve's mail service ({@code sendMailAsync}), and returns whether it was handed off without
	 * failing: the send has either gone (its future is done, and the outcome {@link DispatchStatus#SENT}) or is still
	 * under way on a mail thread. A send that fails later, on that thread, cannot be seen here: the mail service logs
	 * it at ERROR, and the email counts as handed off. A hand-off that throws is left to the caller, which logs it at
	 * ERROR naming the owner.
	 *
	 * @param mail the email; never {@code null}
	 * @return {@code true} unless the send is done and was skipped or failed
	 */
	private static boolean handedOff(@Nonnull Mail mail) {
		CompletableFuture<MailDispatchOutcome> sending = EXT.getMailService().sendMailAsync(mail);
		if (! sending.isDone()) {
			return true;
		}
		try {
			return DispatchStatus.SENT.equals(sending.join().getStatus());
		}
		catch (@SuppressWarnings("unused") CompletionException | CancellationException e) {
			// the mail service logged the failure at ERROR
			return false;
		}
	}

	/**
	 * Returns the body of the email to an owner who cannot use the cockpit: which of their tasks are invalid and where
	 * to see why, but never a task's XML or problems, which can echo what it reads.
	 *
	 * @param tasks the tasks' modules and names; never {@code null}
	 * @return the HTML body; never {@code null}
	 */
	static @Nonnull String ownerMail(@Nonnull List<String> tasks) {
		return "<p>The check of stored agent tasks at the server's start found that these agent tasks of yours are now invalid, " +
				"so agents cannot run them:</p><p>" + Objects.requireNonNull(OWASP.escapeHtml(text(tasks))).replace("\n", "<br/>") +
				"</p><p>Sign in and open Agent Tasks in the Admin module to see each task's problems, then correct or disable it.</p>";
	}

	/**
	 * Returns the email address of a user's contact.
	 *
	 * @param userId the user's bizId; never {@code null}
	 * @return the address, or {@code null} when the user has no contact or the contact has no address
	 */
	private static @Nullable String email(@Nonnull String userId) {
		String bizQL = "select bean." + AppConstants.CONTACT_ATTRIBUTE_NAME + '.' + AppConstants.EMAIL1_ATTRIBUTE_NAME + " from {" +
						AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.USER_DOCUMENT_NAME + "} as bean where bean." + Bean.DOCUMENT_ID + " = :userId";
		Function<Persistence, String> select = p -> p.newBizQL(bizQL).putParameter("userId", userId).scalarResult(String.class);
		String result = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, select);
		return ((result == null) || result.isBlank()) ? null : result;
	}

	/**
	 * Notifies a user of the customer in the cockpit, if they are an active user who can use it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param userId the user's bizId; never {@code null}
	 * @param title the notification's title; never {@code null}
	 * @param lines what to tell, one a line; never {@code null}
	 */
	private static void notify(@Nonnull Customer customer, @Nonnull String userId, @Nonnull String title, @Nonnull List<String> lines) {
		User recipient = user(customer, userId);
		if (recipient != null) {
			EXT.getCockpit().notify(recipient).title(title).text(text(lines)).send();
		}
	}

	/**
	 * Returns lines as one text, at most {@value #MAX_LINES} of them and a count of the rest.
	 *
	 * @param lines the lines; never {@code null}
	 * @return the text; never {@code null}
	 */
	static @Nonnull String text(@Nonnull List<String> lines) {
		int size = lines.size();
		StringBuilder result = new StringBuilder(String.join("\n", lines.subList(0, Math.min(size, MAX_LINES))));
		if (size > MAX_LINES) {
			result.append("\n... and ").append(size - MAX_LINES).append(" more");
		}
		return result.toString();
	}

	/**
	 * Resolves an active user of the customer by bizId, with their roles, for a notification.
	 *
	 * @param customer the customer; never {@code null}
	 * @param userId the user's bizId; never {@code null}
	 * @return the user, or {@code null} when there is no such active user, or their roles cannot be read
	 */
	private static @Nullable User user(@Nonnull Customer customer, @Nonnull String userId) {
		String userName = StoredDefinitionStore.userNames(Set.of(userId)).get(userId);
		if (userName == null) {
			return null;
		}
		String customerName = customer.getName();
		UserImpl result = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal(customerName + '/' + userName);
		try {
			if ((result == null) || (! ProvidedRepositoryFactory.getNullSafe().populatePermissions(result))) {
				return null;
			}
		}
		catch (MetaDataException e) {
			LOGGER.warn("User {} of customer {} is not told of stored agent tasks, as their roles could not be read", userId, customerName, e);
			return null;
		}
		return result;
	}

	/**
	 * Returns the bizIds of the customer's users who hold {@code admin.AgentAdministrator}, of their own or through a
	 * group.
	 *
	 * @param customer the customer; never {@code null}
	 * @return the ids; never {@code null}
	 */
	private static @Nonnull List<String> administratorIds(@Nonnull CustomerImpl customer) {
		Set<String> roleNames = administratorRoleNames(customer);
		String fromAdmin = " from {" + AppConstants.ADMIN_MODULE_NAME + '.';
		String bizQL = "select bean." + Bean.DOCUMENT_ID + fromAdmin + AppConstants.USER_DOCUMENT_NAME + "} as bean" +
						" where exists (select r." + Bean.DOCUMENT_ID + fromAdmin + AppConstants.USER_ROLE_DOCUMENT_NAME +
							"} as r where r.parent." + Bean.DOCUMENT_ID + " = bean." + Bean.DOCUMENT_ID +
							" and r." + AppConstants.ROLE_NAME_ATTRIBUTE_NAME + " in (:roleNames))" +
						" or exists (select gr." + Bean.DOCUMENT_ID + fromAdmin + AppConstants.USER_DOCUMENT_NAME +
							"} as u inner join u." + AppConstants.GROUPS_ATTRIBUTE_NAME + " as g inner join g." +
							AppConstants.ROLES_ATTRIBUTE_NAME + " as gr where u." + Bean.DOCUMENT_ID + " = bean." + Bean.DOCUMENT_ID +
							" and gr." + AppConstants.ROLE_NAME_ATTRIBUTE_NAME + " in (:roleNames))";
		Function<Persistence, List<String>> select = p -> p.newBizQL(bizQL).putParameter("roleNames", roleNames).scalarResults(String.class);
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, select);
	}

	/**
	 * Returns the role names that make a user an agent administrator, as {@code admin.UserRole} and
	 * {@code admin.GroupRole} store them: {@code admin.AgentAdministrator}, and the names of the customer's own roles
	 * that include it, which are stored by name alone.
	 *
	 * @param customer the customer; never {@code null}
	 * @return a new set of role names; never {@code null}
	 */
	static @Nonnull Set<String> administratorRoleNames(@Nonnull CustomerImpl customer) {
		Set<String> result = new TreeSet<>();
		result.add(AppConstants.ADMIN_MODULE_NAME + '.' + StoredTasks.AGENT_ADMINISTRATOR_ROLE_NAME);
		for (CustomerRole role : customer.getRoles()) {
			for (CustomerModuleRoleMetaData moduleRole : ((CustomerRoleMetaData) role).getRoles()) {
				if (AppConstants.ADMIN_MODULE_NAME.equals(moduleRole.getModuleName()) &&
						StoredTasks.AGENT_ADMINISTRATOR_ROLE_NAME.equals(moduleRole.getName())) {
					result.add(role.getName());
					break;
				}
			}
		}
		return result;
	}
}
