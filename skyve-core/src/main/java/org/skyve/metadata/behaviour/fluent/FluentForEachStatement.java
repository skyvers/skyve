package org.skyve.metadata.behaviour.fluent;

import org.skyve.impl.metadata.behaviour.ForEachStatement;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Builds a behaviour {@code forEach} statement.
 *
 * <p>A forEach statement runs its statements for each element of a collection binding of the current bean, each
 * element the current bean of the statements.
 *
 * @since 12.0
 */
public class FluentForEachStatement extends FluentStatement<FluentForEachStatement> {
	private ForEachStatement forEach = null;

	/**
	 * Creates a builder with a new empty forEach statement.
	 */
	public FluentForEachStatement() {
		forEach = new ForEachStatement();
	}

	/**
	 * Creates a builder around an existing forEach statement.
	 *
	 * @param forEach the backing statement metadata
	 */
	public FluentForEachStatement(@Nonnull ForEachStatement forEach) {
		this.forEach = forEach;
	}

	/**
	 * Copies an existing forEach statement into this builder.
	 *
	 * @param forEach source metadata
	 * @return this builder
	 */
	public @Nonnull FluentForEachStatement from(@SuppressWarnings("hiding") @Nonnull ForEachStatement forEach) {
		super.fromBase(forEach);
		binding(forEach.getBinding());
		varName(forEach.getVar());
		max(forEach.getMax());
		forEach.getStatements().forEach(s -> addStatement(FluentStatement.from(s)));
		return this;
	}

	/**
	 * Sets the collection binding of the current bean to iterate.
	 *
	 * @param binding the collection binding
	 * @return this builder
	 */
	public @Nonnull FluentForEachStatement binding(@Nonnull String binding) {
		forEach.setBinding(binding);
		return this;
	}

	/**
	 * Sets the name the body's {@code {el:...}} expressions give the element.
	 *
	 * @param name the name, or {@code null} for none
	 * @return this builder
	 */
	public @Nonnull FluentForEachStatement varName(@Nullable String name) {
		forEach.setVar(name);
		return this;
	}

	/**
	 * Sets the most elements the body runs for.
	 *
	 * @param max the most, or {@code null} for the default of 1,000
	 * @return this builder
	 */
	public @Nonnull FluentForEachStatement max(@Nullable Integer max) {
		forEach.setMax(max);
		return this;
	}

	/**
	 * Appends a statement to the body.
	 *
	 * @param statement statement wrapper to append
	 * @return this builder
	 */
	public @Nonnull FluentForEachStatement addStatement(@Nonnull FluentStatement<?> statement) {
		forEach.getStatements().add(statement.get());
		return this;
	}

	/**
	 * Inserts a statement in the body.
	 *
	 * @param index insertion index
	 * @param statement statement wrapper to insert
	 * @return this builder
	 */
	public @Nonnull FluentForEachStatement addStatement(int index, @Nonnull FluentStatement<?> statement) {
		forEach.getStatements().add(index, statement.get());
		return this;
	}

	/**
	 * Removes all statements from the body.
	 *
	 * @return this builder
	 */
	public @Nonnull FluentForEachStatement clearStatements() {
		forEach.getStatements().clear();
		return this;
	}

	/**
	 * Returns the backing forEach statement metadata.
	 *
	 * @return backing forEach statement metadata
	 */
	@Override
	public @Nonnull ForEachStatement get() {
		return forEach;
	}
}
