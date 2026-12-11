package org.skyve.impl.metadata.behaviour;

import java.util.ArrayList;
import java.util.List;

import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElementRef;
import jakarta.xml.bind.annotation.XmlElementRefs;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * JAXB-annotated loop statement for the Skyve behaviour (business rules) DSL.
 *
 * <p>A {@code ForEachStatement} runs its statements once for each element of a snapshot of a collection binding of
 * the current bean, each element the current bean of the statements, as a zoom in a view makes it:
 * {@code <set binding="amount" .../>} in the body sets the element's {@code amount}. {@code var} names the element in
 * the body's {@code {el:...}} expressions. A collection with more than {@code max} elements (default
 * {@value #DEFAULT_MAX}) fails the statement before the body runs.
 *
 * <p>Threading: not thread-safe. Instances are populated during JAXB unmarshalling and are read-only once placed in
 * the repository cache.
 *
 * @see StatementHost#runForEach(StatementHost, String, List, String, int, List, java.util.function.BiConsumer)
 * @since 12.0
 */
@XmlRootElement(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, name = "forEach")
@XmlType(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE,
			name = "forEach",
			propOrder = {"binding", "var", "max", "statements"})
public class ForEachStatement extends StatementMetaData {
	private static final long serialVersionUID = -2861570372815186905L;

	/**
	 * The most elements a behaviour {@code forEach} runs its body for when it does not say.
	 */
	public static final int DEFAULT_MAX = 1000;

	private String binding;
	private String varName;
	private Integer max;

	@XmlElementRefs({@XmlElementRef(type = IfStatement.class),
						@XmlElementRef(type = SetStatement.class),
						@XmlElementRef(type = InvokeStatement.class),
						@XmlElementRef(type = InvokeStaticStatement.class),
						@XmlElementRef(type = ForEachStatement.class)})
	private List<StatementMetaData> statements = new ArrayList<>();

	/**
	 * Returns the collection binding of the current bean to iterate.
	 *
	 * @return	the binding
	 */
	public @Nonnull String getBinding() {
		return binding;
	}

	/**
	 * Sets the collection binding of the current bean to iterate.
	 *
	 * @param binding	the binding
	 */
	@XmlAttribute(required = true)
	public void setBinding(@Nonnull String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}

	/**
	 * Returns the name the body's {@code {el:...}} expressions give the element.
	 *
	 * @return	the name, or {@code null} for none
	 */
	public @Nullable String getVar() {
		return varName;
	}

	/**
	 * Sets the name the body's {@code {el:...}} expressions give the element.
	 *
	 * @param varName	the name, a Java identifier other than {@code bean}, {@code user} and {@code stash}, or
	 * 					{@code null} for none
	 */
	@XmlAttribute(name = "var")
	public void setVar(@Nullable String varName) {
		this.varName = UtilImpl.processStringValue(varName);
	}

	/**
	 * Returns the most elements the body runs for, as the file says.
	 *
	 * @return	the most, or {@code null} for {@value #DEFAULT_MAX}
	 */
	public @Nullable Integer getMax() {
		return max;
	}

	/**
	 * Sets the most elements the body runs for.
	 *
	 * @param max	the most, at least 1, or {@code null} for {@value #DEFAULT_MAX}
	 */
	@XmlAttribute
	public void setMax(@Nullable Integer max) {
		this.max = max;
	}

	/**
	 * Returns the body: the statements run for each element.
	 *
	 * @return	the mutable statements
	 */
	public @Nonnull List<StatementMetaData> getStatements() {
		return statements;
	}

	/**
	 * Runs the body for each element of the collection, against a {@link BeanHost}.
	 *
	 * @param bean	the bean whose collection to iterate
	 */
	@Override
	public void execute(@Nonnull Bean bean) {
		execute(new BeanHost(bean));
	}

	/**
	 * Runs the body for each element of a snapshot of the collection, each element current for the host the body runs
	 * against.
	 *
	 * @param host	the host whose current bean has the collection
	 */
	@Override
	public void execute(@Nonnull StatementHost host) {
		int most = (max == null) ? DEFAULT_MAX : max.intValue();
		StatementHost.runForEach(host, "binding " + binding, host.snapshot(binding), varName, most, statements,
									(h, s) -> s.execute(h));
	}
}
