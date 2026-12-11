package org.skyve.impl.metadata.behaviour;

import java.util.List;
import java.util.function.BiConsumer;
import java.util.function.Consumer;

import org.skyve.domain.messages.DomainException;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What the statements shared by behaviours and tasks ({@code if}, {@code set} and {@code forEach}) run against, so
 * that each means the same in both: an expression is evaluated in the host's scope, a {@code set} assigns a binding of
 * what the host holds current, and a {@code forEach} hands each item of a snapshot to the host, which runs the body
 * against a host for the item.
 *
 * <p>A behaviour's host is a {@link BeanHost}: what it holds current is a bean, a {@code set} assigns the bean, and a
 * {@code forEach} item is an element bean of a collection binding. A task's host calls the conversation engine, so
 * that a task's {@code set} passes the view guard as a person's edit does; its {@code forEach} items are a grid's row
 * bizIds, or the items of an input or a variable, and none makes anything current: the item is only named by
 * {@code var}. A task body over a grid runs at the grid's record, so it can {@code select} or {@code remove} rows, and
 * zooms into a row itself when it needs one ({@code <zoomIn binding="rows" row="{el:row}"/> ... <zoomOut/>}).
 *
 * <p>Variable scope: a {@code forEach}'s {@code var} is defined for the host that
 * {@link #forItem(Object, String, Consumer)} runs the body against, so for the body and its nested bodies, and for
 * nothing else. The host the {@code forEach} ran against does not change, so the name is not defined after the loop or
 * in a sibling statement, and a nested loop that reuses the name hides the outer item only inside its own body.
 *
 * <p>Threading: a host is used by one thread, for one run.
 *
 * @since 12.0
 */
public interface StatementHost {
	/**
	 * Evaluates an expression in this host's scope: against what it holds current, and with its variables.
	 *
	 * @param expression	a Skyve expression, such as {@code {el:bean.amount * 2}} or {@code {amount}}
	 * @return	the value, or {@code null}
	 */
	@Nullable Object evaluate(@Nonnull String expression);

	/**
	 * Assigns a value to a binding of what this host holds current, coerced to the binding's type.
	 *
	 * @param binding	a binding of what this host holds current
	 * @param value	the value, or {@code null}
	 */
	void set(@Nonnull String binding, @Nullable Object value);

	/**
	 * Returns a snapshot of the items of a collection binding of what this host holds current: a copy taken before any
	 * body runs, so that a body that adds or removes an element neither skips one nor runs twice. A behaviour's items
	 * are the element beans; a task's are the grid's row bizIds.
	 *
	 * @param binding	a collection binding of what this host holds current
	 * @return	the items, in the collection's order; empty when the collection is {@code null}
	 */
	@Nonnull List<Object> snapshot(@Nonnull String binding);

	/**
	 * Runs a {@code forEach} body for one item, against a host for the item. This host decides what the item makes
	 * current: a behaviour's element bean; nothing, for a task's item (a grid row's bizId, or an input's or a
	 * variable's item), whose body stays where the {@code forEach} is and zooms into a row itself when it needs one.
	 * The host the body runs against defines {@code varName} as the item, beside the variables this host already
	 * defines, for its expressions and those of the hosts it gives nested bodies. This host does not change.
	 *
	 * @param item	an item of the snapshot
	 * @param varName	the name the body's expressions give the item, or {@code null} for none
	 * @param body	runs the body against the host it is given
	 */
	void forItem(@Nonnull Object item, @Nullable String varName, @Nonnull Consumer<StatementHost> body);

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
	 * The meaning of {@code forEach}: fails when there are more than {@code max} items, before any body runs; then,
	 * for each item in order, has {@link #forItem(Object, String, Consumer)} run the body's statements.
	 *
	 * @param <S>	the statement type, a behaviour's or a task's
	 * @param host	the host the {@code forEach} runs against
	 * @param over	what the items come from, for the message, such as {@code binding lines} or {@code input lines}
	 * @param items	the snapshot of the items: {@link #snapshot(String)}'s, or a task's input or variable items
	 * @param varName	the name the body's expressions give the item, or {@code null} for none
	 * @param max	the most items: a behaviour's {@code max} or its default, or the task runner's limit
	 * @param body	the statements to run for each item
	 * @param run	runs one statement against a host
	 * @throws DomainException	when there are more than {@code max} items; no body has run
	 */
	static <S> void runForEach(@Nonnull StatementHost host,
								@Nonnull String over,
								@Nonnull List<?> items,
								@Nullable String varName,
								int max,
								@Nonnull List<? extends S> body,
								@Nonnull BiConsumer<StatementHost, S> run) {
		int size = items.size();
		if (size > max) {
			throw new DomainException("forEach over " + over + " has " + size + " items, more than its max of " + max, false);
		}
		for (Object item : items) {
			host.forItem(item, varName, itemHost -> {
				for (S statement : body) {
					run.accept(itemHost, statement);
				}
			});
		}
	}
}
