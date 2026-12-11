package org.skyve.impl.metadata.repository.behaviour;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.skyve.domain.Bean;
import org.skyve.impl.domain.types.jaxb.CDATAAdapter;
import org.skyve.impl.metadata.behaviour.ForEachStatement;
import org.skyve.impl.metadata.behaviour.IfStatement;
import org.skyve.impl.metadata.behaviour.InvokeStatement;
import org.skyve.impl.metadata.behaviour.InvokeStaticStatement;
import org.skyve.impl.metadata.behaviour.MethodArgument;
import org.skyve.impl.metadata.behaviour.SetStatement;
import org.skyve.impl.metadata.repository.ConvertibleMetaData;
import org.skyve.impl.metadata.repository.PropertyMapAdapter;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.DecoratedMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.NamedMetaData;
import org.skyve.metadata.ReloadableMetaData;
import org.skyve.metadata.controller.AgentPolicy;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlElementRef;
import jakarta.xml.bind.annotation.XmlElementRefs;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;

/**
 * JAXB root element for an action descriptor ({@code *.xml} in the module actions
 * package), converted to a runtime action metadata object.
 *
 * <p>An action descriptor names the action, provides documentation, and holds an
 * ordered list of {@link StatementMetaData} behaviour statements.  The
 * {@link ConvertibleMetaData} interface drives conversion to the runtime action
 * representation during repository bootstrap.
 *
 * <p>Threading: not thread-safe.  Instances are populated during JAXB unmarshalling
 * and are read-only once placed in the repository cache.
 *
 * @see BizletMetaData
 * @see StatementMetaData
 */
@XmlRootElement(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, name = "action")
@XmlType(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, 
			name = "action",
			propOrder = {"name", "documentation", "statements", "properties"})
public class ActionMetaData implements NamedMetaData, ConvertibleMetaData<ActionMetaData>, ReloadableMetaData, DecoratedMetaData {
	private static final long serialVersionUID = 226463757653299558L;

	/** The EL variables of a behaviour expression, which a forEach's var must not hide. */
	private static final Set<String> RESERVED_VARIABLES = Set.of("bean", "user", "stash");

	private String name;
	private String documentation;
	private AgentPolicy agentPolicy;

	@XmlElementRefs({@XmlElementRef(type = IfStatement.class),
						@XmlElementRef(type = SetStatement.class),
						@XmlElementRef(type = InvokeStatement.class),
						@XmlElementRef(type = InvokeStaticStatement.class),
						@XmlElementRef(type = ForEachStatement.class)})
	private List<StatementMetaData> statements = new ArrayList<>();

	private long lastModifiedMillis = Long.MAX_VALUE;
	private long lastCheckedMillis = System.currentTimeMillis();
	
	@XmlElement(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE)
	@XmlJavaTypeAdapter(PropertyMapAdapter.class)
	private Map<String, String> properties = new LinkedHashMap<>();

	/**
	 * Returns the logical action name declared in metadata.
	 *
	 * @return action name
	 */
	@Override
	public @Nonnull String getName() {
		return name;
	}

	/**
	 * Sets the logical action name declared in metadata.
	 *
	 * @param name action name, trimmed to {@code null} when blank
	 */
	@XmlAttribute(required = true)
	public void setName(@Nonnull String name) {
		this.name = UtilImpl.processStringValue(name);
	}

	/**
	 * Returns action-level documentation sourced from metadata.
	 *
	 * @return documentation text, or {@code null} when unspecified
	 */
	public @Nullable String getDocumentation() {
		return documentation;
	}
	
	/**
	 * Sets action-level documentation sourced from metadata.
	 *
	 * @param documentation documentation text, trimmed to {@code null} when blank
	 */
	@XmlElement(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE)
	@XmlJavaTypeAdapter(CDATAAdapter.class)
	public void setDocumentation(@Nullable String documentation) {
		this.documentation = UtilImpl.processStringValue(documentation);
	}

	/**
	 * Returns whether an agent may run this action, exactly as the descriptor's {@code agentPolicy} attribute says
	 * (see {@link org.skyve.metadata.controller.ServerSideAction#getAgentPolicy()}). It is not defaulted here, so that
	 * a descriptor without the attribute marshals back without it; the action that runs takes {@code null} as
	 * {@link AgentPolicy#allow}.
	 *
	 * @return the policy, or {@code null} when the descriptor does not say
	 * @since 12.0
	 */
	public @Nullable AgentPolicy getAgentPolicy() {
		return agentPolicy;
	}

	/**
	 * Sets whether an agent may run this action.
	 *
	 * @param agentPolicy the policy, or {@code null} to leave it unsaid (the default, {@link AgentPolicy#allow})
	 * @since 12.0
	 */
	@XmlAttribute
	public void setAgentPolicy(@Nullable AgentPolicy agentPolicy) {
		this.agentPolicy = agentPolicy;
	}

	/**
	 * Returns the ordered behaviour statements configured for this action.
	 *
	 * @return mutable statement list in declaration order
	 */
	public @Nonnull List<StatementMetaData> getStatements() {
		return statements;
	}

	/**
	 * Returns the source timestamp of the metadata resource backing this action.
	 *
	 * @return last-modified timestamp in milliseconds since epoch
	 */
	@Override
	public long getLastModifiedMillis() {
		return lastModifiedMillis;
	}

	/**
	 * Sets the source timestamp of the metadata resource backing this action.
	 *
	 * @param lastModifiedMillis last-modified timestamp in milliseconds since epoch
	 */
	@XmlTransient
	public void setLastModifiedMillis(long lastModifiedMillis) {
		this.lastModifiedMillis = lastModifiedMillis;
	}
	
	/**
	 * Returns the timestamp of the most recent reload check.
	 *
	 * @return last-checked timestamp in milliseconds since epoch
	 */
	@Override
	public long getLastCheckedMillis() {
		return lastCheckedMillis;
	}

	/**
	 * Sets the timestamp of the most recent reload check.
	 *
	 * @param lastCheckedMillis last-checked timestamp in milliseconds since epoch
	 */
	@Override
	@XmlTransient
	public void setLastCheckedMillis(long lastCheckedMillis) {
		this.lastCheckedMillis = lastCheckedMillis;
	}

	/**
	 * Validates and finalises this action descriptor after unmarshalling.
	 *
	 * @param metaDataName metadata path used in validation error messages
	 * @return this action metadata instance
	 * @throws MetaDataException if the action name is missing
	 */
	@Override
	public @Nonnull ActionMetaData convert(@Nonnull String metaDataName) {
		String theName = getName();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean nameMissing = (theName == null);
		if (nameMissing) {
			throw new MetaDataException(metaDataName + " : The action [name] is required for action " + metaDataName);
		}

		// validate statements recursively
		List<StatementMetaData> statementsToValidate = new ArrayList<>(statements);
		for (int i = 0; i < statementsToValidate.size(); i++) {
			StatementMetaData statement = statementsToValidate.get(i);
			if (statement instanceof IfStatement ifStatement) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean conditionMissing = (ifStatement.getCondition() == null);
				if (conditionMissing) {
					throw new MetaDataException(metaDataName + " : The if [condition] is required for action " + theName);
				}
				statementsToValidate.addAll(ifStatement.getThenStatements());
				statementsToValidate.addAll(ifStatement.getElseStatements());
			}
			else if (statement instanceof SetStatement setStatement) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean bindingMissing = (setStatement.getBinding() == null);
				if (bindingMissing) {
					throw new MetaDataException(metaDataName + " : The set [binding] is required for action " + theName);
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean expressionMissing = (setStatement.getExpression() == null);
				if (expressionMissing) {
					throw new MetaDataException(metaDataName + " : The set [expression] is required for action " + theName);
				}
			}
			else if (statement instanceof ForEachStatement forEachStatement) {
				convertForEach(metaDataName, theName, forEachStatement);
				statementsToValidate.addAll(forEachStatement.getStatements());
			}
			else if (statement instanceof InvokeStatement invokeStatement) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean classNameMissing = (invokeStatement instanceof InvokeStaticStatement invokeStaticStatement) &&
												(invokeStaticStatement.getClassName() == null);
				if (classNameMissing) {
					throw new MetaDataException(metaDataName + " : The invokeStatic [className] is required for action " + theName);
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean methodNameMissing = (invokeStatement.getMethodName() == null);
				if (methodNameMissing) {
					throw new MetaDataException(metaDataName + " : The invoke [method] is required for action " + theName);
				}
				for (MethodArgument argument : invokeStatement.getArguments()) {
					@SuppressWarnings("null") // metadata built in code bypasses the XSD
					boolean typeNameMissing = (argument.getTypeName() == null);
					if (typeNameMissing) {
						throw new MetaDataException(metaDataName + " : The argument [typeName] is required for action " + theName);
					}
					@SuppressWarnings("null") // metadata built in code bypasses the XSD
					boolean expressionMissing = (argument.getExpression() == null);
					if (expressionMissing) {
						throw new MetaDataException(metaDataName + " : The argument [expression] is required for action " + theName);
					}
				}
			}
		}
		
		return this;
	}
	
	/**
	 * Checks a {@code forEach} statement's attributes: the binding is required, {@code max} is at least 1, and
	 * {@code var} is a Java identifier that does not hide {@code bean}, {@code user} or {@code stash}.
	 *
	 * @param metaDataName metadata path used in error messages
	 * @param actionName the action's name
	 * @param forEach the statement
	 * @throws MetaDataException if an attribute is missing or not valid
	 */
	@SuppressWarnings("java:S2583") // the binding is @Nonnull by the XSD, but metadata built in code bypasses it
	private static void convertForEach(@Nonnull String metaDataName, @Nonnull String actionName, @Nonnull ForEachStatement forEach) {
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean bindingMissing = (forEach.getBinding() == null);
		if (bindingMissing) {
			throw new MetaDataException(metaDataName + " : The forEach [binding] is required for action " + actionName);
		}
		Integer max = forEach.getMax();
		if ((max != null) && (max.intValue() < 1)) {
			throw new MetaDataException(metaDataName + " : The forEach [max] of " + max + " is not at least 1 for action " + actionName);
		}
		String varName = forEach.getVar();
		if ((varName != null) && ((! isJavaIdentifier(varName)) || RESERVED_VARIABLES.contains(varName))) {
			throw new MetaDataException(metaDataName + " : The forEach [var] " + varName +
											" is not a Java identifier other than bean, user and stash for action " + actionName);
		}
	}

	/**
	 * Whether a name is a Java identifier: a Java identifier start followed by Java identifier parts.
	 *
	 * @param name the name, not empty
	 * @return {@code true} when it is
	 */
	private static boolean isJavaIdentifier(@Nonnull String name) {
		if (! Character.isJavaIdentifierStart(name.charAt(0))) {
			return false;
		}
		for (int i = 1, l = name.length(); i < l; i++) {
			if (! Character.isJavaIdentifierPart(name.charAt(i))) {
				return false;
			}
		}
		return true;
	}

	/**
	 * Returns decorator properties associated with this action metadata.
	 *
	 * @return mutable action property map
	 */
	@Override
	public @Nonnull Map<String, String> getProperties() {
		return properties;
	}
	
	/**
	 * Executes all configured statements against the supplied bean.
	 *
	 * <p>Statements run in declaration order.
	 *
	 * @param bean the document instance bound to this action execution
	 */
	public void execute(@Nonnull Bean bean) {
		statements.forEach(s -> s.execute(bean));
	}
}
