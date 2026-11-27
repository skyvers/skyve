package org.skyve.impl.mail;

import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

import org.skyve.EXT;
import org.skyve.content.AttachmentContent;
import org.skyve.content.ContentManager;
import org.skyve.content.MimeType;
import org.skyve.domain.app.admin.MailLog;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.util.Mail;
import org.skyve.util.MailAttachment;
import org.skyve.util.MailDispatchOutcome;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Utility for persisting outbound mail dispatch logs.
 */
public class MailLogUtil {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(MailLogUtil.class);
	private static final String ANONYMOUS_MAIL_LOG_USER = "mailLogUser";
	private static final String REDACTED_BODY_EXCERPT = "[REDACTED]";
	// Matches the MailLog.bodyExcerpt field length
	private static final int BODY_EXCERPT_MAX_LENGTH = 500;
	private static final String BODY_EXCERPT_ELLIPSIS = "...";
	static final String ATTACHMENTS_ATTRIBUTE_NAME = MailLog.ATTACHMENTS_ATTRIBUTE_NAME;
	static final String ATTACHMENTS_FILE_NAME = "mail-attachments.zip";
	static final String SKIPPED_ATTACHMENTS_FILE_NAME = "SKIPPED.txt";
	private static final String UNNAMED_ATTACHMENT_PREFIX = "attachment-";
	private static final String[] SENSITIVE_CODE_PREFIXES = {
			"verification code",
			"security code",
			"one time code",
			"one-time code",
			"onetime code",
			"two factor code",
			"two-factor code",
			"twofactor code",
			"2fa code",
			"otp code",
			"passcode code",
			"pin code",
			"token code"
	};

	@FunctionalInterface
	interface Recorder {
		void record(@Nonnull MailLogEntry entry);
	}

	private static final AtomicReference<Recorder> recorder = new AtomicReference<>();

	private MailLogUtil() {
		// utility
	}

	/**
	 * Logs the mail.
	 */
	public static void logMail(@Nonnull Mail mail, @Nonnull MailDispatchOutcome outcome) {
		MailLogEntry entry = createSingleEntry(mail, outcome);
		persist(entry);
	}

	/**
	 * Logs the bulkMail.
	 */
	public static void logBulkMail(@Nonnull List<Mail> mails, @Nonnull MailDispatchOutcome outcome) {
		MailLogEntry entry = createBulkEntry(mails, outcome);
		persist(entry);
	}

	static void setRecorderForTesting(@Nonnull Recorder recorder) {
		MailLogUtil.recorder.set(recorder);
	}

	static void clearRecorderForTesting() {
		recorder.set(null);
	}

	/**
	 * Returns the body excerpt to persist - {@value #REDACTED_BODY_EXCERPT} unless <code>smtp.logBodyExcerpt</code>
	 * is enabled, in which case a masked plain-text excerpt truncated to {@value #BODY_EXCERPT_MAX_LENGTH} characters.
	 */
	static @Nullable String bodyExcerpt(@Nullable String body) {
		String cleaned = Util.processStringValue(body);
		if (cleaned == null) {
			return null;
		}
		if (!UtilImpl.SMTP_LOG_BODY_EXCERPT) {
			return REDACTED_BODY_EXCERPT;
		}

		String plainBody = plainTextBody(cleaned);
		if (plainBody == null) {
			return null;
		}
		if (plainBody.length() <= BODY_EXCERPT_MAX_LENGTH) {
			return plainBody;
		}
		return plainBody.substring(0, BODY_EXCERPT_MAX_LENGTH - BODY_EXCERPT_ELLIPSIS.length()) + BODY_EXCERPT_ELLIPSIS;
	}

	private static @Nullable String plainTextBody(@Nullable String body) {
		String cleaned = Util.processStringValue(body);
		if (cleaned == null) {
			return null;
		}

		cleaned = cleaned.replace("\r\n", "\n").replace('\r', '\n');
		cleaned = normaliseHtmlLineBreaks(cleaned);

		cleaned = Util.processStringValue(OWASP.sanitiseToText(Sanitisation.text, cleaned));
		if (cleaned == null) {
			return null;
		}

		cleaned = collapseHorizontalWhitespace(cleaned);
		cleaned = trimSpacesAroundNewlines(cleaned);
		cleaned = collapseExcessNewlines(cleaned);
		cleaned = Util.processStringValue(cleaned);
		if (cleaned == null) {
			return null;
		}
		return maskSensitiveCodes(cleaned);
	}

	private static @Nonnull String normaliseHtmlLineBreaks(@Nonnull String input) {
		StringBuilder result = new StringBuilder(input.length());
		int i = 0;
		int length = input.length();
		while (i < length) {
			char c = input.charAt(i);
			if (c != '<') {
				result.append(c);
				i++;
				continue;
			}

			int tagEnd = i + 1;
			while ((tagEnd < length) && (input.charAt(tagEnd) != '>')) {
				tagEnd++;
			}
			if (tagEnd >= length) {
				result.append(input, i, length);
				break;
			}

			if (isLineBreakTag(input, i + 1, tagEnd) || isBlockClosingTag(input, i + 1, tagEnd)) {
				result.append('\n');
			}
			else {
				result.append(input, i, tagEnd + 1);
			}
			i = tagEnd + 1;
		}
		return result.toString();
	}

	private static boolean isLineBreakTag(@Nonnull String input, int start, int endExclusive) {
		int i = skipWhitespace(input, start, endExclusive);
		if (!isTagNameAt(input, i, endExclusive, "br")) {
			return false;
		}
		i += 2;
		i = skipWhitespace(input, i, endExclusive);
		if ((i < endExclusive) && (input.charAt(i) == '/')) {
			i++;
			i = skipWhitespace(input, i, endExclusive);
		}
		return i == endExclusive;
	}

	private static boolean isBlockClosingTag(@Nonnull String input, int start, int endExclusive) {
		int i = skipWhitespace(input, start, endExclusive);
		if ((i >= endExclusive) || (input.charAt(i) != '/')) {
			return false;
		}

		i++;
		i = skipWhitespace(input, i, endExclusive);
		int nameStart = i;
		while ((i < endExclusive) && isTagNameChar(input.charAt(i))) {
			i++;
		}
		if (nameStart == i) {
			return false;
		}

		String name = input.substring(nameStart, i).toLowerCase(Locale.ROOT);
		if (!isBlockClosingTagName(name)) {
			return false;
		}

		i = skipWhitespace(input, i, endExclusive);
		return i == endExclusive;
	}

	private static int skipWhitespace(@Nonnull String input, int start, int endExclusive) {
		int i = start;
		while ((i < endExclusive) && Character.isWhitespace(input.charAt(i))) {
			i++;
		}
		return i;
	}

	private static boolean isTagNameAt(@Nonnull String input, int start, int endExclusive, @Nonnull String name) {
		if ((start + name.length()) > endExclusive) {
			return false;
		}
		return input.regionMatches(true, start, name, 0, name.length());
	}

	private static boolean isTagNameChar(char c) {
		return Character.isLetterOrDigit(c);
	}

	private static boolean isBlockClosingTagName(@Nonnull String name) {
		switch (name) {
		case "p":
		case "div":
		case "li":
		case "tr":
		case "ul":
		case "ol":
		case "table":
		case "h1":
		case "h2":
		case "h3":
		case "h4":
		case "h5":
		case "h6":
			return true;
		default:
			return false;
		}
	}

	private static @Nonnull String collapseHorizontalWhitespace(@Nonnull String input) {
		StringBuilder result = new StringBuilder(input.length());
		boolean inHorizontalWhitespace = false;
		for (int i = 0, length = input.length(); i < length; i++) {
			char c = input.charAt(i);
			if (isHorizontalWhitespace(c)) {
				if (!inHorizontalWhitespace) {
					result.append(' ');
					inHorizontalWhitespace = true;
				}
			}
			else {
				result.append(c);
				inHorizontalWhitespace = false;
			}
		}
		return result.toString();
	}

	private static boolean isHorizontalWhitespace(char c) {
		return (c == ' ') || (c == '\t') || (c == '\f') || (c == '\u000B');
	}

	private static @Nonnull String trimSpacesAroundNewlines(@Nonnull String input) {
		StringBuilder result = new StringBuilder(input.length());
		for (int i = 0, length = input.length(); i < length; i++) {
			char c = input.charAt(i);
			if (c != ' ') {
				result.append(c);
				continue;
			}

			boolean beforeNewline = (i > 0) && (input.charAt(i - 1) == '\n');
			boolean afterNewline = ((i + 1) < length) && (input.charAt(i + 1) == '\n');
			if (!beforeNewline && !afterNewline) {
				result.append(c);
			}
		}
		return result.toString();
	}

	private static @Nonnull String collapseExcessNewlines(@Nonnull String input) {
		StringBuilder result = new StringBuilder(input.length());
		int consecutiveNewlines = 0;
		for (int i = 0, length = input.length(); i < length; i++) {
			char c = input.charAt(i);
			if (c == '\n') {
				consecutiveNewlines++;
				if (consecutiveNewlines <= 2) {
					result.append(c);
				}
			}
			else {
				consecutiveNewlines = 0;
				result.append(c);
			}
		}
		return result.toString();
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	private static @Nonnull String maskSensitiveCodes(@Nonnull String body) {
		String lower = body.toLowerCase(Locale.ROOT);
		StringBuilder result = new StringBuilder(body);
		int length = body.length();

		for (int i = 0; i < length; i++) {
			for (String prefix : SENSITIVE_CODE_PREFIXES) {
				int prefixLength = prefix.length();
				if ((i + prefixLength) > length) {
					continue;
				}
				if ((i > 0) && isWordChar(lower.charAt(i - 1))) {
					continue;
				}
				if (!lower.startsWith(prefix, i)) {
					continue;
				}
				if (((i + prefixLength) < length) && isWordChar(lower.charAt(i + prefixLength))) {
					continue;
				}

				int cursor = skipWhitespace(lower, i + prefixLength, length);
				if (startsWithWord(lower, cursor, "is")) {
					cursor += 2;
					cursor = skipWhitespace(lower, cursor, length);
					if ((cursor < length) && ((lower.charAt(cursor) == ':') || (lower.charAt(cursor) == '='))) {
						cursor++;
						cursor = skipWhitespace(lower, cursor, length);
					}
				}
				else if ((cursor < length) && ((lower.charAt(cursor) == ':') || (lower.charAt(cursor) == '='))) {
					cursor++;
					cursor = skipWhitespace(lower, cursor, length);
				}

				int digitStart = cursor;
				while ((cursor < length) && Character.isDigit(lower.charAt(cursor))) {
					cursor++;
				}
				int digitLength = cursor - digitStart;
				if ((digitLength < 4) || (digitLength > 10)) {
					continue;
				}
				if ((cursor < length) && isWordChar(lower.charAt(cursor))) {
					continue;
				}

				for (int d = digitStart; d < cursor; d++) {
					result.setCharAt(d, '*');
				}
				i = cursor - 1;
				break;
			}
		}

		return result.toString();
	}

	private static boolean startsWithWord(@Nonnull String lower, int start, @Nonnull String word) {
		int end = start + word.length();
		if (end > lower.length()) {
			return false;
		}
		if (!lower.startsWith(word, start)) {
			return false;
		}
		if ((start > 0) && isWordChar(lower.charAt(start - 1))) {
			return false;
		}
		return (end >= lower.length()) || !isWordChar(lower.charAt(end));
	}

	private static boolean isWordChar(char c) {
		return Character.isLetterOrDigit(c) || (c == '_');
	}

	private static @Nonnull MailLogEntry createSingleEntry(@Nonnull Mail mail, @Nonnull MailDispatchOutcome outcome) {
		return createEntry(List.of(mail), outcome, false);
	}

	private static @Nonnull MailLogEntry createBulkEntry(@Nonnull List<Mail> mails, @Nonnull MailDispatchOutcome outcome) {
		return createEntry(mails, outcome, true);
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	private static @Nonnull MailLogEntry createEntry(@Nonnull List<Mail> mails, @Nonnull MailDispatchOutcome outcome, boolean bulk) {
		// TreeSet values are persisted/displayed, so keep deterministic ordering.
		TreeSet<String> toRecipients = new TreeSet<>();
		TreeSet<String> ccRecipients = new TreeSet<>();
		TreeSet<String> bccRecipients = new TreeSet<>();
		TreeSet<String> attachmentNames = new TreeSet<>();
		// HashSet values are metrics-only uniqueness counters.
		Set<String> uniqueRecipients = new HashSet<>();
		Set<String> subjectVariants = new HashSet<>();
		Set<String> bodyVariants = new HashSet<>();

		for (Mail mail : mails) {
			for (String to : mail.getRecipientEmailAddresses()) {
				toRecipients.add(to);
				uniqueRecipients.add(to);
			}
			for (String cc : mail.getCcEmailAddresses()) {
				ccRecipients.add(cc);
				uniqueRecipients.add(cc);
			}
			for (String bcc : mail.getBccEmailAddresses()) {
				bccRecipients.add(bcc);
				uniqueRecipients.add(bcc);
			}

			for (MailAttachment attachment : mail.getAttachments()) {
				if (attachment != null) {
					String attachmentName = Util.processStringValue(attachment.getAttachmentFileName());
					if (attachmentName != null) {
						attachmentNames.add(attachmentName);
					}
				}
			}

			String subject = Util.processStringValue(mail.getSubject());
			subjectVariants.add((subject == null) ? "<null>" : subject);

			String plainBody = plainTextBody(mail.getBody());
			bodyVariants.add((plainBody == null) ? "<null>" : plainBody);
		}

		Mail firstMail = mails.isEmpty() ? null : mails.get(0);
		String firstSubject = (firstMail == null) ? null : Util.processStringValue(firstMail.getSubject());
		String firstBodyExcerpt = (firstMail == null) ? null : bodyExcerpt(firstMail.getBody());
		byte[] attachmentsZip = UtilImpl.SMTP_LOG_ATTACHMENTS ?
									zipAttachments(mails, UtilImpl.SMTP_LOG_ATTACHMENTS_MAX_BYTES) :
									null;

		return new MailLogEntry(new Timestamp(),
								join(toRecipients),
								join(ccRecipients),
								join(bccRecipients),
								firstSubject,
								firstBodyExcerpt,
								join(attachmentNames),
								attachmentsZip,
								outcome.getStatus().name(),
								outcome.getProvider(),
								outcome.getProviderMessageId(),
								outcome.getRelayStatus(),
								outcome.getRelayDetail(),
								outcome.getFailureDetail(),
								Boolean.valueOf(bulk),
								Long.valueOf(mails.size()),
								Long.valueOf(uniqueRecipients.size()),
								Boolean.valueOf(subjectVariants.size() > 1),
								Long.valueOf(subjectVariants.size()),
								Boolean.valueOf(bodyVariants.size() > 1),
								Long.valueOf(bodyVariants.size()));
	}

	/**
	 * Zips the attachments of the given mails for storage against a MailLog.
	 * <p>
	 * Attachments are added in mail order. Identical attachments (same name and bytes) are stored once,
	 * a name clash with different bytes is stored with a " (n)" suffix, and attachments that would take the
	 * total raw size over <code>maxBytes</code> are left out and listed in {@value #SKIPPED_ATTACHMENTS_FILE_NAME}.
	 * Zipping is best-effort and never fails the caller's mail flow.
	 *
	 * @param mails	The mails whose attachments to zip.
	 * @param maxBytes	The maximum total raw size of the attachments to store.
	 * @return	The zip bytes, or null if there are no attachments to store or zipping failed.
	 */
	static @Nullable byte[] zipAttachments(@Nonnull List<Mail> mails, long maxBytes) {
		try {
			MessageDigest digest = MessageDigest.getInstance("SHA-256");
			Set<String> storedKeys = new HashSet<>();
			Set<String> entryNames = new HashSet<>();
			entryNames.add(SKIPPED_ATTACHMENTS_FILE_NAME); // reserved for the skipped attachments list
			List<String> skipped = new ArrayList<>();
			ByteArrayOutputStream result = new ByteArrayOutputStream();
			long totalBytes = 0;
			int unnamedCount = 0;
			boolean anyStored = false;

			try (ZipOutputStream zip = new ZipOutputStream(result)) {
				for (Mail mail : mails) {
					for (MailAttachment attachment : mail.getAttachments()) {
						byte[] bytes = (attachment == null) ? null : attachment.getAttachment();
						if ((attachment == null) || (bytes == null) || (bytes.length == 0)) {
							continue;
						}

						String fileName = Util.processStringValue(attachment.getAttachmentFileName());
						String hash = HexFormat.of().formatHex(digest.digest(bytes));
						if (!storedKeys.add(((fileName == null) ? "" : fileName) + '\0' + hash)) {
							continue; // identical attachment already stored or skipped
						}

						String name = safeEntryName(fileName);
						if (name == null) {
							name = UNNAMED_ATTACHMENT_PREFIX + (++unnamedCount);
						}

						if ((totalBytes + bytes.length) > maxBytes) {
							skipped.add(name + " (" + bytes.length + " bytes) exceeds the remaining limit of " +
											(maxBytes - totalBytes) + " bytes");
							continue;
						}

						String entryName = uniqueEntryName(name, entryNames);
						zip.putNextEntry(new ZipEntry(entryName));
						zip.write(bytes);
						zip.closeEntry();
						totalBytes += bytes.length;
						anyStored = true;
					}
				}

				if (!skipped.isEmpty()) {
					zip.putNextEntry(new ZipEntry(SKIPPED_ATTACHMENTS_FILE_NAME));
					zip.write(String.join("\n", skipped).getBytes(StandardCharsets.UTF_8));
					zip.closeEntry();
				}
			}

			return (anyStored || (!skipped.isEmpty())) ? result.toByteArray() : null;
		}
		catch (Exception e) {
			LOGGER.warn("Failed to zip MailLog attachments", e);
			return null;
		}
	}

	/**
	 * Reduces an attachment file name to a safe zip entry name - the base name only, without control
	 * characters - so that extracting the zip cannot write outside the target directory.
	 *
	 * @param fileName	The attachment file name, which may come from user input.
	 * @return	The safe name, or null if nothing usable remains.
	 */
	static @Nullable String safeEntryName(@Nullable String fileName) {
		if (fileName == null) {
			return null;
		}
		String result = fileName.substring(Math.max(fileName.lastIndexOf('/'), fileName.lastIndexOf('\\')) + 1);
		StringBuilder printable = new StringBuilder(result.length());
		result.codePoints()
				.filter(c -> !Character.isISOControl(c))
				.forEach(printable::appendCodePoint);
		result = Util.processStringValue(printable.toString());
		if ((result == null) || ".".equals(result) || "..".equals(result)) {
			return null;
		}
		return result;
	}

	/**
	 * Returns a zip entry name for the attachment, suffixing " (n)" before the extension when
	 * the name is already used by another entry (or reserved for the skipped attachments list).
	 */
	private static @Nonnull String uniqueEntryName(@Nonnull String name, @Nonnull Set<String> entryNames) {
		String result = name;
		int dot = name.lastIndexOf('.');
		String base = (dot > 0) ? name.substring(0, dot) : name;
		String extension = (dot > 0) ? name.substring(dot) : "";
		int suffix = 1;
		while (entryNames.contains(result)) {
			result = base + " (" + (++suffix) + ")" + extension;
		}
		entryNames.add(result);
		return result;
	}

	private static @Nullable String join(@Nonnull TreeSet<String> values) {
		if (values.isEmpty()) {
			return null;
		}
		return values.stream().collect(Collectors.joining(", "));
	}

	/**
	 * Persist the mail log entry in an isolated transaction.
	 * <p>
	 * Mail dispatch can occur while the caller is inside a business transaction that later rolls back,
	 * or when the caller's persistence context is in an error/rollback-only state after a dispatch failure.
	 * Using a fresh persistence instance keeps mail logging best-effort: failures here do not poison the
	 * caller's unit of work, and the dispatch audit record can still commit independently of caller rollback.
	 * <p>
	 * On a thread with no persistence bound (asynchronous mail on a pool thread, or before sign-in), the fresh
	 * persistence is bound for the save, which looks the thread's persistence up, and unbound again afterwards,
	 * so no persistence is made and left bound to the thread.
	 */
	private static void persist(@Nonnull MailLogEntry entry) {
		Recorder r = recorder.get();
		if (r != null) {
			r.record(entry);
			return;
		}

		AbstractHibernatePersistence tempP = null;
		boolean bound = false;
		try {
			// Mail logging is best-effort and must not fail the caller's mail flow.
			org.skyve.metadata.user.User currentUser = resolveCurrentUser();
			SuperUser superUser = createMailLogUser(currentUser);
			if (superUser == null) {
				LOGGER.warn("Cannot persist MailLog as customer is indeterminate");
				return;
			}

			tempP = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
			if (! AbstractPersistence.isPresent()) {
				tempP.setForThread();
				bound = true;
			}
			tempP.setUser(superUser);
			tempP.begin();

			MailLog log = MailLog.newInstance(superUser);
			log.setTimestamp(entry.timestamp);
			log.setToRecipients(entry.toRecipients);
			log.setCcRecipients(entry.ccRecipients);
			log.setBccRecipients(entry.bccRecipients);
			log.setSubject(entry.subject);
			log.setBodyExcerpt(entry.bodyExcerpt);
			log.setAttachmentFileNames(entry.attachmentFileNames);
			if (entry.attachmentsZip != null) {
				log.setAttachments(putAttachments(log, entry.attachmentsZip));
			}
			log.setDispatchStatus(entry.dispatchStatus);
			log.setProvider(entry.provider);
			log.setProviderMessageId(entry.providerMessageId);
			log.setRelayStatus(entry.relayStatus);
			log.setRelayDetail(entry.relayDetail);
			log.setErrorDetail(entry.errorDetail);
			log.setIsBulk(entry.isBulk);
			log.setMailCount(entry.mailCount);
			log.setRecipientCount(entry.recipientCount);
			log.setHasMultipleSubjects(entry.hasMultipleSubjects);
			log.setSubjectVariantCount(entry.subjectVariantCount);
			log.setHasMultipleBodies(entry.hasMultipleBodies);
			log.setBodyVariantCount(entry.bodyVariantCount);
			tempP.upsertBeanTuple(log);
			tempP.commit(false);
		}
		catch (Exception e) {
			LOGGER.error("Failed to persist MailLog entry", e);
			rollbackQuietly(tempP);
		}
		finally {
			closeQuietly(tempP, bound);
		}
	}

	/**
	 * Stores the attachments zip against the MailLog's attachments content attribute without textual indexing.
	 * Storage is best-effort - if it fails, the MailLog is still persisted without attachments.
	 *
	 * @return	The content ID of the stored zip, or null if it could not be stored.
	 */
	static @Nullable String putAttachments(@Nonnull MailLog log, @Nonnull byte[] attachmentsZip) {
		try (ContentManager cm = EXT.newContentManager()) {
			AttachmentContent content = new AttachmentContent(log.getBizCustomer(),
																log.getBizModule(),
																log.getBizDocument(),
																log.getBizDataGroupId(),
																log.getBizUserId(),
																log.getBizId(),
																ATTACHMENTS_ATTRIBUTE_NAME);
			content.attachment(ATTACHMENTS_FILE_NAME, MimeType.zip, attachmentsZip);
			cm.put(content, false);
			return content.getContentId();
		}
		catch (Exception e) {
			LOGGER.warn("Failed to store MailLog attachments", e);
			return null;
		}
	}

	/**
	 * Returns the user of the persistence bound to this thread, or {@code null} when none is bound or it has no user.
	 * Never makes a persistence: mail sent on a pool thread with no user (asynchronous mail before sign-in) must not
	 * leave one bound there.
	 *
	 * @return	The user, or {@code null}.
	 */
	private static @Nullable org.skyve.metadata.user.User resolveCurrentUser() {
		if (! AbstractPersistence.isPresent()) {
			return null;
		}
		try {
			return AbstractPersistence.get().getUser();
		}
		catch (Exception e) {
			LOGGER.debug("Unable to access current persistence user for MailLog", e);
			return null;
		}
	}

	private static void rollbackQuietly(@Nullable AbstractHibernatePersistence persistence) {
		if (persistence == null) {
			return;
		}
		try {
			persistence.rollback();
		}
		catch (Exception rollbackException) {
			LOGGER.error("Failed to rollback MailLog transaction", rollbackException);
		}
	}

	/**
	 * Closes the persistence, and unbinds it from this thread when it was bound here, logging rather than throwing a
	 * failure.
	 *
	 * @param persistence	The persistence, or {@code null} when it was never made.
	 * @param bound	Whether it was bound to this thread for the save; {@code commit(true)} then closes and unbinds it,
	 * 				its transaction having already been committed or rolled back.
	 */
	private static void closeQuietly(@Nullable AbstractHibernatePersistence persistence, boolean bound) {
		if (persistence == null) {
			return;
		}
		try {
			if (bound) {
				persistence.commit(true);
			}
			else {
				persistence.close();
			}
		}
		catch (Exception closeException) {
			LOGGER.error("Failed to close MailLog persistence context", closeException);
		}
	}

	private static @Nullable SuperUser createMailLogUser(@Nullable org.skyve.metadata.user.User currentUser) {
		String currentUserId = (currentUser == null) ? null : Util.processStringValue(currentUser.getId());
		if (currentUserId != null) {
			return new SuperUser(currentUser);
		}

		String customerName = (currentUser == null) ? null : Util.processStringValue(currentUser.getCustomerName());
		if (customerName == null) {
			customerName = Util.processStringValue(UtilImpl.CUSTOMER);
		}
		if (customerName == null) {
			return null;
		}

		SuperUser superUser = new SuperUser();
		superUser.setName(ANONYMOUS_MAIL_LOG_USER);
		superUser.setId(ANONYMOUS_MAIL_LOG_USER);
		superUser.setCustomerName(customerName);
		return superUser;
	}

	/**
	 * MailLogEntry is an internal immutable DTO so we can build the full log payload once,
	 * then hand the same shape to either the test recorder or persistence path.
	 * It keeps MailLogUtil’s collection/normalisation logic separate from DB write concerns
	 * and makes the entry data easy to assert in unit tests.
	 */
	static final class MailLogEntry {
		private final Timestamp timestamp;
		private final String toRecipients;
		private final String ccRecipients;
		private final String bccRecipients;
		private final String subject;
		private final String bodyExcerpt;
		private final String attachmentFileNames;
		private final byte[] attachmentsZip;
		private final String dispatchStatus;
		private final String provider;
		private final String providerMessageId;
		private final String relayStatus;
		private final String relayDetail;
		private final String errorDetail;
		private final Boolean isBulk;
		private final Long mailCount;
		private final Long recipientCount;
		private final Boolean hasMultipleSubjects;
		private final Long subjectVariantCount;
		private final Boolean hasMultipleBodies;
		private final Long bodyVariantCount;

		@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
		private MailLogEntry(@Nonnull Timestamp timestamp,
							@Nullable String toRecipients,
							@Nullable String ccRecipients,
							@Nullable String bccRecipients,
							@Nullable String subject,
							@Nullable String bodyExcerpt,
							@Nullable String attachmentFileNames,
							@Nullable byte[] attachmentsZip,
							@Nonnull String dispatchStatus,
							@Nullable String provider,
							@Nullable String providerMessageId,
							@Nullable String relayStatus,
							@Nullable String relayDetail,
							@Nullable String errorDetail,
							@Nonnull Boolean isBulk,
							@Nonnull Long mailCount,
							@Nonnull Long recipientCount,
							@Nonnull Boolean hasMultipleSubjects,
							@Nonnull Long subjectVariantCount,
							@Nonnull Boolean hasMultipleBodies,
							@Nonnull Long bodyVariantCount) {
			this.timestamp = timestamp;
			this.toRecipients = toRecipients;
			this.ccRecipients = ccRecipients;
			this.bccRecipients = bccRecipients;
			this.subject = subject;
			this.bodyExcerpt = bodyExcerpt;
			this.attachmentFileNames = attachmentFileNames;
			this.attachmentsZip = attachmentsZip;
			this.dispatchStatus = dispatchStatus;
			this.provider = provider;
			this.providerMessageId = providerMessageId;
			this.relayStatus = relayStatus;
			this.relayDetail = relayDetail;
			this.errorDetail = errorDetail;
			this.isBulk = isBulk;
			this.mailCount = mailCount;
			this.recipientCount = recipientCount;
			this.hasMultipleSubjects = hasMultipleSubjects;
			this.subjectVariantCount = subjectVariantCount;
			this.hasMultipleBodies = hasMultipleBodies;
			this.bodyVariantCount = bodyVariantCount;
		}

		@Nonnull Timestamp getTimestamp() {
			return timestamp;
		}

		@Nullable String getToRecipients() {
			return toRecipients;
		}

		@Nullable String getCcRecipients() {
			return ccRecipients;
		}

		@Nullable String getBccRecipients() {
			return bccRecipients;
		}

		@Nullable String getSubject() {
			return subject;
		}

		@Nullable String getBodyExcerpt() {
			return bodyExcerpt;
		}

		@Nullable String getAttachmentFileNames() {
			return attachmentFileNames;
		}

		@Nullable byte[] getAttachmentsZip() {
			return attachmentsZip;
		}

		@Nonnull String getDispatchStatus() {
			return dispatchStatus;
		}

		@Nullable String getProvider() {
			return provider;
		}

		@Nullable String getProviderMessageId() {
			return providerMessageId;
		}

		@Nullable String getRelayStatus() {
			return relayStatus;
		}

		@Nullable String getRelayDetail() {
			return relayDetail;
		}

		@Nullable String getErrorDetail() {
			return errorDetail;
		}

		@Nonnull Boolean getIsBulk() {
			return isBulk;
		}

		@Nonnull Long getMailCount() {
			return mailCount;
		}

		@Nonnull Long getRecipientCount() {
			return recipientCount;
		}

		@Nonnull Boolean getHasMultipleSubjects() {
			return hasMultipleSubjects;
		}

		@Nonnull Long getSubjectVariantCount() {
			return subjectVariantCount;
		}

		@Nonnull Boolean getHasMultipleBodies() {
			return hasMultipleBodies;
		}

		@Nonnull Long getBodyVariantCount() {
			return bodyVariantCount;
		}
	}
}
