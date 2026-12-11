package org.skyve.impl.metadata.behaviour;

import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * JAXB-annotated assignment statement for the Skyve behaviour (business rules) DSL.
 *
 * <p>A {@code SetStatement} evaluates an {@code expression} (MVEL or Skyve EL) and
 * assigns the result to the attribute identified by {@code binding} on the current
 * {@link Bean} context.  The binding is a dot-separated Skyve binding path.
 *
 * <p>Precondition: {@code binding} must be a valid, writable Skyve binding path
 * on the current document; {@code expression} must evaluate to a type compatible
 * with the target attribute.
 *
 * <p>Threading: not thread-safe.  Instances are populated during JAXB unmarshalling
 * and are read-only once placed in the repository cache.
 *
 * @see IfStatement
 * @see org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData
 */
@XmlRootElement(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, name = "set")
@XmlType(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE,
			name ="set",
			propOrder = {"binding", "expression"})
public class SetStatement extends StatementMetaData {
	private static final long serialVersionUID = 7250058837673126971L;

	private String binding;
	private String expression;

	public @Nonnull String getBinding() {
		return binding;
	}
	
	@XmlAttribute(required = true)
	public void setBinding(@Nonnull String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}
	
	public @Nonnull String getExpression() {
		return expression;
	}
	
	@XmlAttribute(required = true)
	public void setExpression(@Nonnull String expression) {
		this.expression = UtilImpl.processStringValue(expression);
	}

	/**
	 * Assigns the expression's value, evaluated against the bean, to the bean's binding, against a {@link BeanHost}.
	 *
	 * @param bean	the bean to assign
	 */
	@Override
	public void execute(@Nonnull Bean bean) {
		execute(new BeanHost(bean));
	}

	/**
	 * Assigns the expression's value, evaluated in the host's scope, to the binding of the host's current bean.
	 *
	 * @param host	the host to run against
	 * @since 12.0
	 */
	@Override
	public void execute(@Nonnull StatementHost host) {
		StatementHost.runSet(host, binding, expression);
	}
}
