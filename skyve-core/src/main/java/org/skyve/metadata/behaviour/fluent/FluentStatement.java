package org.skyve.metadata.behaviour.fluent;

import org.skyve.impl.metadata.behaviour.ForEachStatement;
import org.skyve.impl.metadata.behaviour.IfStatement;
import org.skyve.impl.metadata.behaviour.SetStatement;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;

import jakarta.annotation.Nonnull;

/**
 * Base fluent wrapper for behaviour statements.
 *
 * <p>Concrete subclasses expose statement-specific fields while this base type
 * provides property copying and statement-type dispatch.
 *
 * @param <T> the concrete fluent statement type
 */
public abstract class FluentStatement<T extends FluentStatement<T>> {
	/**
	 * Creates a fluent statement wrapper.
	 *
	 * <p>Protected visibility ensures only concrete statement builders in this
	 * package hierarchy can instantiate this base type.
	 */
	protected FluentStatement() {
		// nothing to see
	}

	/**
	 * Copies base statement properties from source metadata into this builder.
	 *
	 * @param statement source statement metadata
	 * @return this fluent statement
	 */
	@SuppressWarnings("unchecked")
	protected @Nonnull T fromBase(@Nonnull StatementMetaData statement) {
		statement.getProperties().entrySet().forEach(p -> putProperty(p.getKey(), p.getValue()));
		return (T) this;
	}

	/**
	 * Creates the correct fluent wrapper for a concrete statement metadata type.
	 *
	 * @param statement source statement metadata
	 * @param <T> concrete fluent statement wrapper type
	 * @return a fluent wrapper for the supplied statement
	 * @throws IllegalStateException if the statement type is unsupported
	 */
	@SuppressWarnings("unchecked")
	public static @Nonnull <T extends FluentStatement<T>> T from(@Nonnull StatementMetaData statement) {
		if (statement instanceof IfStatement ifStatement) {
			return (T) new FluentIfStatement().from(ifStatement);
		}
		if (statement instanceof SetStatement setStatement) {
			return (T) new FluentSetStatement().from(setStatement);
		}
		if (statement instanceof ForEachStatement forEach) {
			return (T) new FluentForEachStatement().from(forEach);
		}
		throw new IllegalStateException(statement + " not catered for");
	}

	/**
	 * Adds or replaces an implementation-specific statement property.
	 * Properties keep the order in which they were first added.
	 *
	 * @param k property key
	 * @param v property value
	 * @return this fluent statement
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull T putProperty(@Nonnull String k, @Nonnull String v) {
		get().getProperties().put(k, v);
		return (T) this;
	}

	/**
	 * Returns the backing statement metadata.
	 *
	 * @return backing statement metadata
	 */
	public abstract @Nonnull StatementMetaData get();
}
