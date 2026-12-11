package org.skyve.impl.metadata.behaviour;

import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

import org.skyve.domain.Bean;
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
 * {@link BindUtil#set(Object, String, Object)}, and a {@code forEach} runs its body against a host for each element
 * bean of a collection binding.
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

	/**
	 * Creates the host of a {@code forEach} body: the element bean, with the variables the body's expressions see.
	 *
	 * @param bean	the element bean
	 * @param variables	the names of enclosing {@code forEach} items; shared, never changed
	 */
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
	 * Returns a snapshot of the element beans of a collection binding of the current bean, every element checked to be
	 * a bean before any body runs. A {@code null} collection, as a binding through an empty association gives, has no
	 * elements.
	 *
	 * @param binding	a collection binding of the current bean
	 * @return	the element beans, in the collection's order
	 * @throws MetaDataException	when the binding's value is not a collection, or an element is not a bean
	 */
	@Override
	public @Nonnull List<Object> snapshot(@Nonnull String binding) {
		Object value = BindUtil.get(bean, binding);
		if (value == null) {
			return List.of();
		}
		if (! (value instanceof Collection<?> collection)) {
			throw new MetaDataException("forEach binding " + binding + " is not a collection but a " + value.getClass().getName());
		}
		List<Object> result = new ArrayList<>(collection);
		for (Object element : result) {
			if (! (element instanceof Bean)) {
				throw new MetaDataException("forEach binding " + binding + " holds a " +
												((element == null) ? "null" : element.getClass().getName()) +
												", not a bean");
			}
		}
		return result;
	}

	/**
	 * Runs a body against a host whose current bean is the item, with {@code varName} defined as the item beside this
	 * host's variables.
	 *
	 * @param item	an element bean of a {@link #snapshot(String)}
	 * @param varName	the name {@code {el:...}} expressions give the item, or {@code null} for none
	 * @param body	runs the body against the element's host
	 * @throws ClassCastException	when the item is not a bean
	 */
	@Override
	public void forItem(@Nonnull Object item, @Nullable String varName, @Nonnull Consumer<StatementHost> body) {
		Bean element = (Bean) item;
		Map<String, Object> elementVariables = variables;
		if (varName != null) {
			elementVariables = new LinkedHashMap<>(variables);
			elementVariables.put(varName, element);
		}
		body.accept(new BeanHost(element, elementVariables));
	}
}
