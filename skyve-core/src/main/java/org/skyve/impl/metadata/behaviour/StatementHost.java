package org.skyve.impl.metadata.behaviour;

import java.util.List;
import java.util.function.BiConsumer;
import java.util.function.Consumer;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What the statements shared by behaviours and tasks ({@code if}, {@code set} and {@code forEach}) run against, so
 * that each means the same in both: an expression is evaluated in the host's scope, a {@code set} assigns a binding of
 * the host's current bean, and a {@code forEach} makes each element of a collection the current bean of its body.
 *
 * <p>A behaviour's host is a {@link BeanHost}, which assigns the bean directly. A task's host calls the conversation
 * engine, so that a task's {@code set} passes the view guard as a person's edit does. The static methods are the
 * shared meaning of the three statements: a behaviour statement and a task statement both run through them, each
 * passing its own body and how to run one of its statements.
 *
 * <p>Threading: a host is used by one thread, for one run.
 *
 * @since 12.0
 */
public interface StatementHost {
	/**
	 * The most elements a behaviour {@code forEach} runs its body for when it does not say.
	 */
	int DEFAULT_FOR_EACH_MAX = 1000;

	/**
	 * Evaluates an expression in this host's scope: against its current bean, and with its variables.
	 *
	 * @param expression	a Skyve expression, such as {@code {el:bean.amount * 2}} or {@code {amount}}
	 * @return	the value, or {@code null}
	 */
	@Nullable Object evaluate(@Nonnull String expression);

	/**
	 * Assigns a value to a binding of the current bean, coerced to the binding's type.
	 *
	 * @param binding	a binding of the current bean
	 * @param value	the value, or {@code null}
	 */
	void set(@Nonnull String binding, @Nullable Object value);

	/**
	 * Runs a body once for each element of a snapshot of a collection binding of the current bean, each element the
	 * body's current bean, so that a body that adds or removes an element neither skips one nor runs twice. Nothing
	 * runs when the collection holds more than {@code max} elements.
	 *
	 * @param binding	a collection binding of the current bean
	 * @param varName	the name the body's expressions give the element, or {@code null} for none
	 * @param max	the most elements to run the body for
	 * @param body	the body, given the host whose current bean is the element
	 * @throws org.skyve.domain.messages.DomainException	when the collection holds more than {@code max} elements
	 */
	void forEach(@Nonnull String binding, @Nullable String varName, int max, @Nonnull Consumer<StatementHost> body);

	/**
	 * Whether a condition holds: it evaluates to {@link Boolean#TRUE}; anything else, {@code null} included, is
	 * false.
	 *
	 * @param condition	a Skyve expression
	 * @return	{@code true} only when the condition evaluates to {@link Boolean#TRUE}
	 */
	default boolean test(@Nonnull String condition) {
		return Boolean.TRUE.equals(evaluate(condition));
	}

	/**
	 * The meaning of {@code if}: runs the statements of {@code then} when the condition holds, else those of
	 * {@code otherwise}.
	 *
	 * @param <S>	the statement type, a behaviour's or a task's
	 * @param host	the host
	 * @param condition	the condition
	 * @param then	the statements to run when the condition holds
	 * @param otherwise	the statements to run when it does not; may be empty
	 * @param run	runs one statement against a host
	 */
	static <S> void runIf(@Nonnull StatementHost host,
							@Nonnull String condition,
							@Nonnull List<? extends S> then,
							@Nonnull List<? extends S> otherwise,
							@Nonnull BiConsumer<StatementHost, S> run) {
		List<? extends S> statements = host.test(condition) ? then : otherwise;
		for (S statement : statements) {
			run.accept(host, statement);
		}
	}

	/**
	 * The meaning of {@code set}: assigns the value of the expression, evaluated in the host's scope, to the binding.
	 *
	 * @param host	the host
	 * @param binding	a binding of the current bean
	 * @param expression	the expression whose value to assign
	 */
	static void runSet(@Nonnull StatementHost host, @Nonnull String binding, @Nonnull String expression) {
		host.set(binding, host.evaluate(expression));
	}

	/**
	 * The meaning of {@code forEach} over a collection binding: runs the body's statements for each element, each
	 * element the current bean.
	 *
	 * @param <S>	the statement type, a behaviour's or a task's
	 * @param host	the host
	 * @param binding	a collection binding of the current bean
	 * @param varName	the name the body's expressions give the element, or {@code null} for none
	 * @param max	the most elements, or {@code null} for {@link #DEFAULT_FOR_EACH_MAX}
	 * @param body	the statements to run for each element
	 * @param run	runs one statement against a host
	 * @throws org.skyve.domain.messages.DomainException	when the collection holds more than the most elements
	 */
	static <S> void runForEach(@Nonnull StatementHost host,
								@Nonnull String binding,
								@Nullable String varName,
								@Nullable Integer max,
								@Nonnull List<? extends S> body,
								@Nonnull BiConsumer<StatementHost, S> run) {
		int most = (max == null) ? DEFAULT_FOR_EACH_MAX : max.intValue();
		host.forEach(binding, varName, most, elementHost -> {
			for (S statement : body) {
				run.accept(elementHost, statement);
			}
		});
	}
}
