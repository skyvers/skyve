package org.skyve.impl.metadata.behaviour;

import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bind.ELExpressionEvaluator;
import org.skyve.metadata.MetaDataException;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELManager;
import jakarta.el.ELProcessor;

/**
 * A behaviour's {@link StatementHost}: statements run against a bean, a {@code set} assigns the bean with
 * {@link BindUtil#set(Object, String, Object)}, and a {@code forEach} runs its body against a host for each element.
 *
 * <p>The elements that enclosing {@code forEach} statements name with {@code var} are EL variables of this host's
 * {@code {el:...}} expressions, beside {@code bean}, {@code user} and {@code stash}. Other expressions are evaluated as
 * {@link ExpressionEvaluator#evaluate(String, Bean)} evaluates them.
 *
 * <p>Threading: used by one thread.
 *
 * @since 12.0
 */
public final class BeanHost implements StatementHost {
	private static final String EL_EXPRESSION_START = '{' + ELExpressionEvaluator.EL_PREFIX + ':';

	private final Bean bean;
	private final Map<String, Object> variables;

	/**
	 * Creates the host of a behaviour run against a bean, with no variables.
	 *
	 * @param bean	the bean the statements run against
	 */
	public BeanHost(@Nonnull Bean bean) {
		this(bean, Map.of());
	}

	private BeanHost(@Nonnull Bean bean, @Nonnull Map<String, Object> variables) {
		this.bean = bean;
		this.variables = variables;
	}

	/**
	 * Returns the bean the statements run against: the action's bean, or the element of an enclosing {@code forEach}.
	 *
	 * @return	the current bean
	 */
	public @Nonnull Bean getBean() {
		return bean;
	}

	/**
	 * Evaluates an expression against the current bean; an {@code {el:...}} expression also sees the elements that
	 * enclosing {@code forEach} statements name.
	 *
	 * @param expression	a Skyve expression
	 * @return	the value, or {@code null}
	 */
	@Override
	public @Nullable Object evaluate(@Nonnull String expression) {
		if (variables.isEmpty() || (! expression.startsWith(EL_EXPRESSION_START)) || (! expression.endsWith("}"))) {
			return ExpressionEvaluator.evaluate(expression, bean);
		}
		ELProcessor processor = ELExpressionEvaluator.newSkyveEvaluationProcessor(bean);
		ELManager manager = processor.getELManager();
		variables.forEach(manager::defineBean);
		return processor.eval(expression.substring(EL_EXPRESSION_START.length(), expression.length() - 1).trim());
	}

	/**
	 * Assigns a binding of the current bean with {@link BindUtil#set(Object, String, Object)}, which coerces the value
	 * to the binding's type.
	 *
	 * @param binding	a binding of the current bean
	 * @param value	the value, or {@code null}
	 */
	@Override
	public void set(@Nonnull String binding, @Nullable Object value) {
		BindUtil.set(bean, binding, value);
	}

	/**
	 * Runs a body for each element of a snapshot of a collection binding of the current bean. A {@code null}
	 * collection, as a binding through an empty association gives, has no elements.
	 *
	 * @param binding	a collection binding of the current bean
	 * @param varName	the name {@code {el:...}} expressions in the body give the element, or {@code null} for none
	 * @param max	the most elements to run the body for
	 * @param body	the body, given a host whose current bean is the element
	 * @throws DomainException	when the collection holds more than {@code max} elements; the body has not run
	 * @throws MetaDataException	when the binding's value is not a collection, or an element is not a bean
	 */
	@Override
	public void forEach(@Nonnull String binding, @Nullable String varName, int max, @Nonnull Consumer<StatementHost> body) {
		Object value = BindUtil.get(bean, binding);
		if (value == null) {
			return;
		}
		if (! (value instanceof Collection<?> collection)) {
			throw new MetaDataException("forEach binding " + binding + " is not a collection but a " + value.getClass().getName());
		}
		List<Object> snapshot = new ArrayList<>(collection);
		int size = snapshot.size();
		if (size > max) {
			throw new DomainException("forEach over " + binding + " has " + size + " elements, more than its max of " + max, false);
		}
		for (Object element : snapshot) {
			if (! (element instanceof Bean elementBean)) {
				throw new MetaDataException("forEach binding " + binding + " holds a " +
												((element == null) ? "null" : element.getClass().getName()) +
												", not a bean");
			}
			Map<String, Object> elementVariables = variables;
			if (varName != null) {
				elementVariables = new LinkedHashMap<>(variables);
				elementVariables.put(varName, elementBean);
			}
			body.accept(new BeanHost(elementBean, elementVariables));
		}
	}
}
