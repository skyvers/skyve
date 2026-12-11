package org.skyve.impl.metadata.repository.behaviour.statement;

import java.util.LinkedHashMap;
import java.util.Map;

import org.skyve.domain.Bean;
import org.skyve.impl.metadata.behaviour.BeanHost;
import org.skyve.impl.metadata.behaviour.StatementHost;
import org.skyve.impl.metadata.repository.PropertyMapAdapter;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.DecoratedMetaData;
import org.skyve.metadata.MetaDataException;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;

/**
 * JAXB base type for all behaviour statement elements in an action descriptor.
 *
 * <p>Concrete subclasses ({@link org.skyve.impl.metadata.behaviour.IfStatement},
 * {@link org.skyve.impl.metadata.behaviour.SetStatement}, etc.) add the
 * statement-specific properties.  Carries an open-ended property map for
 * future extensibility.
 *
 * <p>Threading: not thread-safe.  Instances are populated during JAXB unmarshalling
 * and are read-only once placed in the repository cache.
 *
 * @see org.skyve.impl.metadata.behaviour.IfStatement
 * @see org.skyve.impl.metadata.behaviour.SetStatement
 */
@XmlType(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE, propOrder = {"properties"})
public abstract class StatementMetaData implements DecoratedMetaData {
	private static final long serialVersionUID = 3100286315509858592L;
	
	@XmlElement(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE)
	@XmlJavaTypeAdapter(PropertyMapAdapter.class)
	private Map<String, String> properties = new LinkedHashMap<>();

	/**
	 * Returns decorator properties attached to this statement metadata.
	 *
	 * @return mutable statement property map
	 */
	@Override
	public @Nonnull Map<String, String> getProperties() {
		return properties;
	}

	/**
	 * Executes this statement against the supplied bean.
	 *
	 * @param bean the current document instance for statement evaluation
	 */
	public abstract void execute(@Nonnull Bean bean);

	/**
	 * Executes this statement against a host. A statement that runs the same in a behaviour and a task ({@code if},
	 * {@code set}, {@code forEach}) overrides this with the meaning {@link StatementHost} gives it. This default suits
	 * a statement that runs only against a bean: it executes against a {@link BeanHost}'s current bean.
	 *
	 * @param host the host to run against
	 * @throws MetaDataException when the host is not a {@link BeanHost}
	 * @since 12.0
	 */
	public void execute(@Nonnull StatementHost host) {
		if (host instanceof BeanHost beanHost) {
			execute(beanHost.getBean());
		}
		else {
			throw new MetaDataException(getClass().getSimpleName() + " runs only in a behaviour, against a bean");
		}
	}
}
