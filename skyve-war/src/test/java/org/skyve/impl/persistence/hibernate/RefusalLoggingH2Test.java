package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.ReferentialConstraintViolationException;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Decimal2;
import org.skyve.metadata.MetaDataException;
import org.skyve.util.Util;
import org.slf4j.event.Level;

import modules.test.AbstractSkyveTest;
import modules.test.MappedExtensionSingleStrategy.MappedExtensionSingleStrategyExtension;
import modules.test.domain.AllAttributesPersistent;
import modules.test.domain.AllAttributesRequiredPersistent;
import modules.test.domain.MappedExtensionSingleStrategy;
import modules.test.domain.UniqueConstraintNonNullable;
import util.CapturingLoggerProvider;
import util.CapturingLoggerProvider.Logged;

/**
 * Tests how {@link AbstractHibernatePersistence} logs a save or delete that fails (decision 176): an expected refusal
 * (a {@link ValidationException}, a {@link UniqueConstraintViolationException} or a
 * {@link ReferentialConstraintViolationException}), an ordinary user's mistake, is logged at INFO with the bean's
 * document, the user's name and its message, and its stack trace at DEBUG, and nothing at ERROR; anything else, such
 * as a failure in the database, at ERROR with its stack trace, as before. What is thrown is the same either way. The logger is read through skyve-war's test SLF4J
 * provider ({@link CapturingLoggerProvider}).
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class RefusalLoggingH2Test extends AbstractSkyveTest {
	/** The logger read. */
	private static final String LOGGER_NAME = AbstractHibernatePersistence.class.getName();

	/**
	 * A save that validation refuses (a required attribute with no value) logs nothing at ERROR: one INFO line naming
	 * the refusal and its message, without a stack trace, and the stack trace at DEBUG; the refusal is thrown as it was.
	 */
	@Test
	void aValidationRefusalIsLoggedAtInfoAndNotAtError() throws Throwable {
		AllAttributesRequiredPersistent bean = Util.constructRandomInstance(u, m, aarpd, 2);
		bean.setColour(null);
		List<ValidationException> thrown = new ArrayList<>(1);

		List<Logged> logged = capture(() -> thrown.add(assertThrows(ValidationException.class, () -> p.save(bean))));

		assertRefusalLogged(logged, thrown.get(0), "ValidationException on " + AllAttributesRequiredPersistent.MODULE_NAME + '.' + AllAttributesRequiredPersistent.DOCUMENT_NAME);
	}

	/**
	 * A save that a unique constraint refuses, in Skyve's check before the save, logs nothing at ERROR.
	 */
	@Test
	void aUniqueConstraintRefusalIsLoggedAtInfoAndNotAtError() throws Throwable {
		p.save(unique());
		UniqueConstraintNonNullable second = unique();
		List<UniqueConstraintViolationException> thrown = new ArrayList<>(1);

		List<Logged> logged = capture(() -> thrown.add(assertThrows(UniqueConstraintViolationException.class, () -> p.save(second))));

		assertRefusalLogged(logged, thrown.get(0), "UniqueConstraintViolationException on " + UniqueConstraintNonNullable.MODULE_NAME + '.' + UniqueConstraintNonNullable.DOCUMENT_NAME);
	}

	/**
	 * A delete that a reference blocks logs nothing at ERROR.
	 */
	@Test
	void aDeleteBlockedByAReferenceIsLoggedAtInfoAndNotAtError() throws Throwable {
		MappedExtensionSingleStrategy saved = p.save((MappedExtensionSingleStrategy) Util.constructRandomInstance(u, m, messd, 2));
		MappedExtensionSingleStrategy referenced = saved.getAggregatedAssociation();
		List<ReferentialConstraintViolationException> thrown = new ArrayList<>(1);

		List<Logged> logged = capture(() -> thrown.add(assertThrows(ReferentialConstraintViolationException.class, () -> p.delete(referenced))));

		assertRefusalLogged(logged, thrown.get(0), "ReferentialConstraintViolationException on " + MappedExtensionSingleStrategy.MODULE_NAME + '.' + MappedExtensionSingleStrategy.DOCUMENT_NAME);
	}

	/**
	 * A save that fails in the database (a number too big for its column), which is no refusal, is still logged at
	 * ERROR with its stack trace, and at no other level.
	 */
	@Test
	void aFailureInTheDatabaseIsStillLoggedAtError() throws Throwable {
		AllAttributesPersistent bean = AllAttributesPersistent.newInstance();
		bean.setText("fails");
		bean.setDecimal2(new Decimal2(new BigDecimal("1E+25")));
		List<RuntimeException> thrown = new ArrayList<>(1);

		List<Logged> logged = capture(() -> thrown.add(assertThrows(RuntimeException.class, () -> p.save(bean))));
		RuntimeException failure = thrown.get(0);

		assertAll(() -> assertEquals(DomainException.class, failure.getClass(), "thrown as before"),
					() -> assertEquals(List.of(Level.ERROR), levels(logged)),
					() -> assertNotNull(logged.get(0).throwable(), "with its stack trace"));
	}

	/**
	 * A save that an optimistic lock refuses (a member of a composed collection moved to another owner without a flush),
	 * which is a lost update and no mistake of the user's, is still logged at ERROR with its stack trace.
	 */
	@Test
	void anOptimisticLockFailureIsStillLoggedAtError() throws Throwable {
		MappedExtensionSingleStrategy source = p.save((MappedExtensionSingleStrategy) Util.constructRandomInstance(u, m, messd, 2));
		MappedExtensionSingleStrategy destination = p.save((MappedExtensionSingleStrategy) Util.constructRandomInstance(u, m, messd, 2));
		MappedExtensionSingleStrategyExtension element = source.getComposedCollection().remove(0);
		destination.getComposedCollection().add(element);
		List<OptimisticLockException> thrown = new ArrayList<>(1);

		List<Logged> logged = capture(() -> thrown.add(assertThrows(OptimisticLockException.class, () -> p.save(source, destination))));

		assertAll(() -> assertEquals(1, thrown.size()),
					() -> assertEquals(List.of(Level.ERROR), levels(logged)),
					() -> assertNotNull(logged.get(0).throwable(), "with its stack trace"));
	}

	/**
	 * A capture opened while another is open fails, rather than taking the first one's logger over.
	 */
	@Test
	@SuppressWarnings("static-method") // a JUnit test method is not static
	void aCaptureInsideAnotherFails() throws Throwable {
		List<IllegalStateException> thrown = new ArrayList<>(1);

		List<Logged> logged = capture(() -> thrown.add(assertThrows(IllegalStateException.class,
																		() -> CapturingLoggerProvider.capture("another", () -> { /* nothing */ }))));
		List<Logged> after = CapturingLoggerProvider.capture("another", () -> { /* nothing */ });

		assertAll(() -> assertEquals(1, thrown.size()),
					() -> assertEquals(List.of(), logged),
					() -> assertEquals(List.of(), after, "a capture after the first closed opens"));
	}

	/**
	 * The refusal is the throwable caught when it is a Skyve exception, else its cause, as the one rethrown; a
	 * refusal wrapped in another Skyve exception is rethrown as that exception, so it is not one.
	 */
	@Test
	@SuppressWarnings("static-method") // a JUnit test method is not static
	void theRefusalIsTheThrowableRethrown() {
		ValidationException refusal = new ValidationException(new Message("refused"));
		RuntimeException wrapping = new RuntimeException("wrapping", refusal);
		DomainException domainWrapping = new DomainException("wrapping", refusal);

		assertAll(() -> assertSame(refusal, AbstractHibernatePersistence.expectedRefusal(refusal)),
					() -> assertSame(refusal, AbstractHibernatePersistence.expectedRefusal(wrapping), "the cause, as rethrown"),
					() -> assertNull(AbstractHibernatePersistence.expectedRefusal(domainWrapping), "rethrown as the wrapping"),
					() -> assertNull(AbstractHibernatePersistence.expectedRefusal(new MetaDataException("bad metadata"))),
					() -> assertNull(AbstractHibernatePersistence.expectedRefusal(new IllegalStateException("unexpected"))));
	}

	/**
	 * Checks that a refusal was logged once at INFO, naming it, the bean's document, the user and its message, with no
	 * stack trace, then its stack trace at DEBUG, and nothing else.
	 */
	private void assertRefusalLogged(List<Logged> logged, Exception refusal, String simpleNameOnDocument) {
		assertNotNull(refusal);
		String start = "Refused with " + simpleNameOnDocument + " by " + u.getName() + ": ";
		assertAll(() -> assertEquals(List.of(Level.INFO, Level.DEBUG), levels(logged), "nothing at ERROR"),
					() -> assertTrue(String.valueOf(logged.get(0).message()).startsWith(start), () -> start + " | " + logged.get(0).message()),
					() -> assertNull(logged.get(0).throwable(), "no stack trace at INFO"),
					() -> assertNotNull(logged.get(1).throwable(), "the stack trace at DEBUG"));
	}

	/** Runs something and returns what the persistence's logger was given meanwhile. */
	private static List<Logged> capture(Executable action) throws Throwable {
		return CapturingLoggerProvider.capture(LOGGER_NAME, action);
	}

	/** Returns the levels of logged calls. */
	private static List<Level> levels(List<Logged> logged) {
		List<Level> result = new ArrayList<>(logged.size());
		for (Logged call : logged) {
			result.add(call.level());
		}
		return result;
	}

	/** A bean of a document whose non-nullable unique constraint a second of the same values breaks. */
	private static UniqueConstraintNonNullable unique() {
		UniqueConstraintNonNullable result = UniqueConstraintNonNullable.newInstance();
		result.setBooleanFlag(Boolean.TRUE);
		result.setEnum3(UniqueConstraintNonNullable.Enum3.one);
		result.setText("unique");
		return result;
	}
}
