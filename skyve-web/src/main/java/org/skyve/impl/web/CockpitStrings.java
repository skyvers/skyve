package org.skyve.impl.web;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

import org.apache.commons.codec.digest.DigestUtils;
import org.skyve.util.JSON;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The cockpit panel's strings in one language, and the hash of them that the URL they are fetched from carries
 * ({@code GET /cockpit/strings?v=<hash>}), so that a browser can keep them until they change.
 *
 * <p>The strings of each language are worked out once, the first time they are asked for, and kept for the life of the
 * JVM, as {@link Util} keeps the bundles they come from, and under the same key: the locale's language.
 *
 * <p>The hash is of the strings alone: the same strings have the same hash in every JVM and on every node, and any change
 * to a string, in an application's bundles too, changes it. Two nodes with the same bundles can still give a language
 * different strings, and so different hashes, as {@link Util} can: a language with no bundle of its own takes the bundle
 * of the JVM's default locale, and a language's first locale asked for decides its bundle.
 *
 * <p>Thread-safe: immutable.
 */
public final class CockpitStrings {
	/**
	 * The cockpit's i18n keys: the keys of skyve-vue's {@code src/cockpit/strings.js}, in its order.
	 * {@code CockpitStringsTest} keeps the two lists and the bundles the same.
	 */
	private static final String[] KEYS = {
		"cockpit.title", "cockpit.close", "cockpit.button", "cockpit.button.unread", "cockpit.resize", "cockpit.tabs",
		"cockpit.tab.assistant", "cockpit.tab.messages", "cockpit.tab.inbox", "cockpit.tab.activity", "cockpit.tab.unread",
		"cockpit.tab.attention", "cockpit.coming", "cockpit.loading", "cockpit.error.load", "cockpit.error.network",
		"cockpit.error.server", "cockpit.error.unexpected", "cockpit.error.dismiss", "cockpit.separator", "cockpit.record",
		"cockpit.link.elsewhere", "cockpit.link.nowhere", "cockpit.notifications", "cockpit.notifications.none",
		"cockpit.notifications.more", "cockpit.notifications.markAllRead",
		"cockpit.notifications.markRead", "cockpit.notifications.unread", "cockpit.reminders", "cockpit.reminders.new",
		"cockpit.reminders.edit", "cockpit.reminders.delete", "cockpit.reminders.due", "cockpit.reminders.overdue",
		"cockpit.reminders.when", "cockpit.reminders.text", "cockpit.reminders.save", "cockpit.reminders.cancel",
		"cockpit.reminders.required", "cockpit.reminders.savedUnlisted", "cockpit.remindAgain", "cockpit.remindAgain.hour",
		"cockpit.remindAgain.tomorrow", "cockpit.remindAgain.nextWeek", "cockpit.remindAgain.choose",
		"cockpit.remindAgain.when", "cockpit.remindAgain.required", "cockpit.remindAgain.past",
		"cockpit.messages.threads", "cockpit.messages.search", "cockpit.messages.new", "cockpit.messages.new.direct",
		"cockpit.messages.new.channel", "cockpit.messages.new.person", "cockpit.messages.new.name",
		"cockpit.messages.new.nameRequired", "cockpit.messages.new.members", "cockpit.messages.new.create",
		"cockpit.messages.cancel", "cockpit.messages.people.none", "cockpit.messages.people.remove",
		"cockpit.messages.reason.notMember", "cockpit.messages.reason.cannotRead", "cockpit.messages.thisRecord",
		"cockpit.messages.startDiscussion", "cockpit.messages.none", "cockpit.messages.noMatch",
		"cockpit.messages.more", "cockpit.messages.kind.direct", "cockpit.messages.kind.channel",
		"cockpit.messages.kind.record", "cockpit.messages.deletedRecord", "cockpit.messages.muted",
		"cockpit.messages.digest", "cockpit.messages.back", "cockpit.messages.memberCount", "cockpit.messages.menu",
		"cockpit.messages.mute", "cockpit.messages.notifyAll", "cockpit.messages.follow", "cockpit.messages.members",
		"cockpit.messages.leave", "cockpit.messages.recordDeleted", "cockpit.messages.owner",
		"cockpit.messages.members.handOver", "cockpit.messages.members.add", "cockpit.messages.members.done",
		"cockpit.messages.empty", "cockpit.messages.newLine", "cockpit.messages.deleted", "cockpit.messages.edited",
		"cockpit.messages.edit", "cockpit.messages.delete", "cockpit.messages.save",
		"cockpit.messages.dropped.notMember", "cockpit.messages.dropped.cannotRead", "cockpit.messages.dropped.direct",
		"cockpit.messages.dropped.limit", "cockpit.messages.dropped.ineligible", "cockpit.messages.composer",
		"cockpit.messages.send", "cockpit.messages.mentions", "cockpit.messages.thisMention",
		"cockpit.messages.thisUnsaved", "cockpit.messages.left", "cockpit.messages.over", "cockpit.messages.cannotMention",
		"cockpit.messages.someone", "cockpit.inbox.none", "cockpit.inbox.group", "cockpit.inbox.count",
		"cockpit.inbox.failed", "cockpit.inbox.retry", "cockpit.inbox.more", "cockpit.inbox.due", "cockpit.inbox.overdue",
		"cockpit.inbox.truncated"
	};

	/** The strings of each language asked for so far, by its language code: no more of them than {@link Util} has. */
	private static final Map<String, CockpitStrings> BY_LANGUAGE = new ConcurrentHashMap<>();

	private final Map<String, String> strings;
	private final String hash;

	/**
	 * Works out a language's strings and their hash.
	 *
	 * @param locale	A locale of the language.
	 */
	private CockpitStrings(@Nonnull Locale locale) {
		Map<String, String> map = new LinkedHashMap<>();
		for (String key : KEYS) {
			map.put(key, Util.nullSafeI18n(key, locale));
		}
		strings = Collections.unmodifiableMap(map); // every page and request shares it
		hash = DigestUtils.sha256Hex(JSON.marshall(strings));
	}

	/**
	 * Returns the strings in a locale's language, as {@link Util#nullSafeI18n(String, Locale, String...)} gives them: in
	 * English when there is no locale or a string has no translation.
	 *
	 * <p>Complexity: one bundle lookup per key the first time a language is asked for; afterwards one map lookup.
	 *
	 * @param locale	The locale, or {@code null} for English.
	 * @return	The strings of the locale's language.
	 */
	public static @Nonnull CockpitStrings get(@Nullable Locale locale) {
		Locale l = (locale == null) ? Locale.ENGLISH : locale;
		return BY_LANGUAGE.computeIfAbsent(l.getLanguage(), language -> new CockpitStrings(l));
	}

	/**
	 * Returns every string of the panel, by its i18n key.
	 *
	 * @return	The strings, in the order of skyve-vue's {@code strings.js}; unmodifiable.
	 */
	public @Nonnull Map<String, String> getStrings() {
		return strings;
	}

	/**
	 * Returns the hash of the strings.
	 *
	 * @return	The hash, in lower case hexadecimal digits, so that it can go into a URL and a script as it is.
	 */
	public @Nonnull String getHash() {
		return hash;
	}
}
