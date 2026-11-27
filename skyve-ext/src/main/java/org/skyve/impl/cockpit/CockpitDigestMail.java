package org.skyve.impl.cockpit;

import java.time.Instant;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.List;
import java.util.Locale;
import java.util.regex.Pattern;

import org.owasp.encoder.Encode;
import org.skyve.domain.types.Timestamp;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.cockpit.CockpitMessages.RecordReference;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.util.Mail;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Writes the email of the cockpit's digest of unread messages ({@link CockpitDigest}): its subject and its HTML body,
 * in the recipient's language, every word from a {@code cockpit.digest.*} i18n key (or one of the panel's own, where
 * the email names something the panel shows), so installations change the wording through the bundles.
 *
 * <p>The body is HTML only, as Skyve's {@link Mail} has one body, written to read acceptably as plain text. It holds a
 * line saying how many unread messages there are in how many conversations; then, for each conversation, its name, how
 * many of its messages the digest covers, the messages it shows (each with its author, time and text, the text cut at
 * {@link MessageLimits#EXCERPT_LENGTH} characters and shown as typed, with line breaks kept) and a link; and a footer
 * saying how to turn the digest off in the panel, with no link that unsubscribes without signing in. A conversation's
 * link is the home URL with {@code ?t=<thread id>}, which the cockpit opens on that thread after sign-in; a record
 * thread's link opens the record with {@code ?a=e&m=&d=&i=&t=}, unless the record has been deleted.
 *
 * <p>Every text is encoded for HTML with {@link Encode#forHtml(String)} itself, so what a user typed is shown as
 * typed: {@code &lt;b&gt;} reads as {@code &lt;b&gt;}, not as {@code <b>}. Skyve's {@code OWASP.escapeHtml} is not
 * used, because it decodes character references before it encodes. The values are put into the i18n texts first and
 * the whole text is encoded, so neither a bundle nor a value can add markup.
 *
 * <p>Thread-safe: holds no state.
 */
final class CockpitDigestMail {
	/** A line break as typed: Windows', old Mac's or Unix's. */
	private static final Pattern LINE_BREAK = Pattern.compile("\r\n?|\n");

	/**
	 * One conversation of a digest, as the email shows it.
	 *
	 * @param id	The thread's id.
	 * @param kind	The thread's kind, {@code direct}, {@code channel} or {@code record}.
	 * @param name	The thread's name as the recipient sees it: a channel's title, the other person's name, or a record's
	 * 				bizKey; {@code null} when it has none, and the email then names the kind.
	 * @param about	The record a record thread is about, or {@code null}.
	 * @param recordDeleted	Whether that record has been deleted.
	 * @param last	When the thread's last message was posted, by which conversations are ordered.
	 * @param unread	How many of the thread's messages the digest covers.
	 * @param excerpts	The messages it shows, newest first; empty when the digest shows no text.
	 */
	record Conversation(@Nonnull String id,
							@Nonnull String kind,
							@Nullable String name,
							@Nullable RecordReference about,
							boolean recordDeleted,
							@Nonnull Instant last,
							int unread,
							@Nonnull List<Excerpt> excerpts) {
		// the values only
	}

	/**
	 * One message that a digest shows.
	 *
	 * @param authorName	Its author's name, or {@code null} when it is not known.
	 * @param created	When it was posted.
	 * @param text	Its text, as typed.
	 */
	record Excerpt(@Nullable String authorName, @Nonnull Instant created, @Nonnull String text) {
		// the values only
	}

	private CockpitDigestMail() {
		// static methods only
	}

	/**
	 * Writes a digest email to a recipient.
	 *
	 * <p>The subject counts the messages covered and names the application by its home module's title in the
	 * recipient's language (the customer's name when it has no home module). Times are written with the customer's
	 * default timestamp converter, in the server's time zone, followed by that zone's short name, as the reader may be
	 * elsewhere.
	 *
	 * <p>Cost: O(c + e) in the conversations and the excerpts.
	 *
	 * @param email	The recipient's email address.
	 * @param recipient	The recipient, whose locale chooses the language (English when they have none).
	 * @param conversations	The conversations, most recently active first; at least one.
	 * @return	A new HTML mail to the recipient, with no sender, so that the mail service gives it the default one.
	 */
	static @Nonnull Mail build(@Nonnull String email, @Nonnull User recipient, @Nonnull List<Conversation> conversations) {
		Locale locale = recipient.getLocale();
		Customer customer = recipient.getCustomer();
		Module home = customer.getHomeModule();
		String application = (home == null) ? customer.getName() : Util.nullSafeI18n(home.getTitle(), locale);
		Converter<Timestamp> times = customer.getDefaultTimestampConverter();
		DateTimeFormatter zone = DateTimeFormatter.ofPattern("zzz", (locale == null) ? Locale.ENGLISH : locale).withZone(ZoneId.systemDefault());

		int count = 0;
		for (Conversation conversation : conversations) {
			count += conversation.unread();
		}
		String total = String.valueOf(count);
		String subject = (count == 1) ?
							Util.nullSafeI18n("cockpit.digest.subject.one", locale, application) :
							Util.nullSafeI18n("cockpit.digest.subject.many", locale, total, application);
		String summary;
		if (count == 1) {
			summary = Util.nullSafeI18n("cockpit.digest.summary.one", locale);
		}
		else if (conversations.size() == 1) {
			summary = Util.nullSafeI18n("cockpit.digest.summary.oneConversation", locale, total);
		}
		else {
			summary = Util.nullSafeI18n("cockpit.digest.summary.many", locale, total, String.valueOf(conversations.size()));
		}

		StringBuilder body = new StringBuilder(1024);
		body.append("<div lang=\"").append(Encode.forHtmlAttribute(((locale == null) ? Locale.ENGLISH : locale).toLanguageTag()));
		body.append("\" dir=\"").append(Util.isRTL(locale) ? "rtl" : "ltr").append("\">");
		paragraph(body, summary);
		for (Conversation conversation : conversations) {
			appendConversation(body, conversation, locale, times, zone);
		}
		body.append("<hr>");
		paragraph(body, Util.nullSafeI18n("cockpit.digest.footer",
											locale,
											application,
											Util.nullSafeI18n("cockpit.title", locale),
											Util.nullSafeI18n("cockpit.tab.messages", locale),
											Util.nullSafeI18n("cockpit.messages.digest", locale)));
		body.append("</div>");

		return new Mail().addTo(email).subject(subject).body(body.toString()).html();
	}

	/**
	 * Appends one conversation: its name, its count, the messages it shows and its link.
	 *
	 * @param body	The body being written.
	 * @param conversation	The conversation.
	 * @param locale	The recipient's locale, or {@code null} for English.
	 * @param times	The customer's timestamp converter.
	 * @param zone	Writes the server's time zone's short name.
	 */
	private static void appendConversation(@Nonnull StringBuilder body,
											@Nonnull Conversation conversation,
											@Nullable Locale locale,
											@Nonnull Converter<Timestamp> times,
											@Nonnull DateTimeFormatter zone) {
		String name = conversation.name();
		if (name == null) {
			name = Util.nullSafeI18n("cockpit.messages.kind." + conversation.kind(), locale);
		}
		else if (conversation.recordDeleted()) {
			name = Util.nullSafeI18n("cockpit.messages.deletedRecord", locale, name);
		}
		body.append("<h3>").append(Encode.forHtml(name)).append("</h3>");
		paragraph(body, Util.nullSafeI18n("cockpit.digest.unread", locale, String.valueOf(conversation.unread())));
		for (Excerpt excerpt : conversation.excerpts()) {
			String author = excerpt.authorName();
			if (author == null) {
				author = Util.nullSafeI18n("cockpit.messages.someone", locale);
			}
			body.append("<p><b>").append(Encode.forHtml(author)).append("</b> ");
			Instant created = excerpt.created();
			String time = times.toDisplayValue(new Timestamp(created.toEpochMilli())) + ' ' + zone.format(created);
			body.append(Encode.forHtml(time)).append("<br>");
			String text = DefaultCockpit.shorten(excerpt.text(), MessageLimits.EXCERPT_LENGTH);
			body.append(LINE_BREAK.matcher(Encode.forHtml(text)).replaceAll("<br>")).append("</p>");
		}
		body.append("<p><a href=\"").append(Encode.forHtmlAttribute(link(conversation))).append("\">");
		body.append(Encode.forHtml(Util.nullSafeI18n("cockpit.digest.open", locale))).append("</a></p>");
	}

	/**
	 * Appends a paragraph of text, encoded for HTML.
	 *
	 * @param body	The body being written.
	 * @param text	The text.
	 */
	private static void paragraph(@Nonnull StringBuilder body, @Nonnull String text) {
		body.append("<p>").append(Encode.forHtml(text)).append("</p>");
	}

	/**
	 * Returns the link that opens a conversation after sign-in: the home URL with the thread's id in {@code t}, and for
	 * a record thread whose record still exists, the record's edit view ({@code a=e}) as well.
	 *
	 * @param conversation	The conversation.
	 * @return	The absolute URL, its parameters encoded for a URI.
	 */
	private static @Nonnull String link(@Nonnull Conversation conversation) {
		StringBuilder result = new StringBuilder(128).append(Util.getHomeUrl()).append('?');
		RecordReference about = conversation.about();
		if ((about != null) && (! conversation.recordDeleted())) {
			result.append("a=e&m=").append(Encode.forUriComponent(about.moduleName()));
			result.append("&d=").append(Encode.forUriComponent(about.documentName()));
			result.append("&i=").append(Encode.forUriComponent(about.bizId())).append('&');
		}
		return result.append("t=").append(Encode.forUriComponent(conversation.id())).toString();
	}
}
