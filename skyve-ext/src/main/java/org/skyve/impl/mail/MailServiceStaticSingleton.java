package org.skyve.impl.mail;

import java.util.Objects;

import org.skyve.impl.util.UtilImpl;
import org.skyve.util.MailService;

import jakarta.annotation.Nonnull;

/**
 * A singleton holder for the configured raw mail service and its decorated runtime facade.
 * NB This doesn't need to be thread safe as it is set at startup only.
 */
public class MailServiceStaticSingleton {
	private static MailService configuredInstance;
	private static MailService effectiveInstance;

	private MailServiceStaticSingleton() {
		// nothing to see here
	}

	/**
	 * Return the configured raw mail service implementation.
	 */
	public static @Nonnull MailService get() {
		MailService result = configuredInstance;
		if (result == null) {
			throw new IllegalStateException("MailService has not been initialised.");
		}
		return result;
	}

	/**
	 * Return the configured mail service decorated with framework-wide pre-processing and logging.
	 */
	public static @Nonnull MailService getEffective() {
		MailService result = effectiveInstance;
		if (result == null) {
			throw new IllegalStateException("Effective MailService has not been initialised.");
		}
		return result;
	}

	public static void set(@Nonnull MailService instance) {
		MailService configured = Objects.requireNonNull(instance, "instance");
		configuredInstance = configured;
		effectiveInstance = new PreProcessingMailService(new LoggingMailService(configured));
	}

	public static void setDefault() {
		set(new SMTPMailService());
	}

	/**
	 * Indicates whether the SMTP server setting is Skyve's marker of email not configured, {@code localhost}, as the
	 * shipped {@code skyve.json} has it.
	 *
	 * @return {@code true} if {@code smtp.server} is {@code localhost}
	 */
	public static boolean isSmtpServerUnconfigured() {
		return "localhost".equals(UtilImpl.SMTP);
	}

	/**
	 * Indicates whether this server sends no mail: its configured mail service is the {@link NoOpMailService}, or the
	 * {@link SMTPMailService} with no SMTP server or the one that marks email not configured
	 * ({@link #isSmtpServerUnconfigured()}).
	 *
	 * @return {@code true} if no mail is sent
	 * @throws IllegalStateException if no mail service has been set
	 */
	public static boolean isMailUnconfigured() {
		MailService service = get();
		return (service instanceof NoOpMailService) ||
				((service instanceof SMTPMailService) && ((UtilImpl.SMTP == null) || isSmtpServerUnconfigured()));
	}
}
