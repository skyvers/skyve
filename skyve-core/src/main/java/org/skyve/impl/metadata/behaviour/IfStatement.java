package org.skyve.impl.metadata.behaviour;

import java.util.ArrayList;
import java.util.List;

import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElementRef;
import jakarta.xml.bind.annotation.XmlElementRefs;
import jakarta.xml.bind.annotation.XmlElementWrapper;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * JAXB-annotated conditional statement for the Skyve behaviour (business rules) DSL.
 *
 * <p>An {@code IfStatement} evaluates a MVEL or Skyve {@code condition} expression
 * against the current {@link Bean} context and executes the {@code then} branch if
 * the expression is truthy, otherwise the {@code else} branch.  Both branches are
 * optional ordered lists of nested {@link StatementMetaData} instances.
 *
 * <p>Precondition: {@code condition} must be a valid expression that evaluates to
 * a {@code boolean}; a {@code null} condition is treated as {@code false}.
 *
 * <p>Threading: not thread-safe.  Instances are populated during JAXB unmarshalling
 * and are read-only once placed in the repository cache.
 *
 * @see SetStatement
 * @see org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData
 */
@XmlRootElement(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, name = "if")
@XmlType(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE,
			name ="if",
			propOrder = {"condition", "thenStatements", "elseStatements"})
public class IfStatement extends StatementMetaData {
	private static final long serialVersionUID = 7250058837673126971L;

	private String condition;

	@XmlElementWrapper(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, name = "then", required = true)
	@XmlElementRefs({@XmlElementRef(type = IfStatement.class),
						@XmlElementRef(type = SetStatement.class),
						@XmlElementRef(type = InvokeStatement.class),
						@XmlElementRef(type = InvokeStaticStatement.class),
						@XmlElementRef(type = ForEachStatement.class)})
	private List<StatementMetaData> thenStatements = new ArrayList<>();

	@XmlElementWrapper(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, name = "else")
	@XmlElementRefs({@XmlElementRef(type = IfStatement.class),
						@XmlElementRef(type = SetStatement.class),
						@XmlElementRef(type = InvokeStatement.class),
						@XmlElementRef(type = InvokeStaticStatement.class),
						@XmlElementRef(type = ForEachStatement.class)})
	private List<StatementMetaData> elseStatements = new ArrayList<>();

	public @Nonnull String getCondition() {
		return condition;
	}
	
	@XmlAttribute(required = true)
	public void setCondition(@Nonnull String condition) {
		this.condition = UtilImpl.processStringValue(condition);
	}

	public @Nonnull List<StatementMetaData> getThenStatements() {
		return thenStatements;
	}

	public @Nonnull List<StatementMetaData> getElseStatements() {
		return elseStatements;
	}

	/**
	 * Runs the then statements when the condition evaluates to {@link Boolean#TRUE} against the bean, else the else
	 * statements, against a {@link BeanHost}.
	 *
	 * @param bean	the bean to run against
	 */
	@Override
	public void execute(@Nonnull Bean bean) {
		execute(new BeanHost(bean));
	}

	/**
	 * Runs the then statements when the condition holds in the host's scope, else the else statements.
	 *
	 * @param host	the host to run against
	 * @since 12.0
	 */
	@Override
	public void execute(@Nonnull StatementHost host) {
		StatementHost.runIf(host, condition, thenStatements, elseStatements, (h, s) -> s.execute(h));
	}
}
