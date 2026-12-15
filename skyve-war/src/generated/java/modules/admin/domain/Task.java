package modules.admin.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlEnum;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import modules.admin.Task.TaskExtension;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Enumeration;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.util.Util;

/**
 * Agent Task
 * <br/>
 * An agent task kept in the database: a user's saved task (namespace saved, keyed
			saved:<module>.<Name>@<owner bizId> in the agent's catalogue, never masking a task file), or an
			administrator's override of a task file for the row's customer (namespace system, keyed <module>.<Name> as the
			file is). Its XML is the same text a task file holds, validated on every save against the customer's metadata
			with the rules of a stored task (P18), at startup, in the build (validateStoredDefinitions) and before every
			run. The owner (bizUserId) edits their own rows; sharing is changed only by the Share action and an override
			written only by the Override action, both of which an agent's call holds for a person.
 * 
 * @depend - - - Effect
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public abstract class Task extends StoredDefinition {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	@SuppressWarnings("hiding")
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	@SuppressWarnings("hiding")
	public static final String DOCUMENT_NAME = "Task";

	/** @hidden */
	public static final String effectPropertyName = "effect";

	/** @hidden */
	public static final String shareTargetPropertyName = "shareTarget";

	/**
	 * Effect
	 * <br/>
	 * The effect the task's XML declares, which the validator has checked is at least what its steps can do; derived on each save, for the catalogue.
	 **/
	@XmlEnum
	@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
	public enum Effect implements Enumeration {
		reads("reads", "admin.task.effect.reads.description"),
		creates("creates", "admin.task.effect.creates.description"),
		updates("updates", "admin.task.effect.updates.description"),
		deletes("deletes", "admin.task.effect.deletes.description"),
		external("external", "admin.task.effect.external.description");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Effect::toDomainValue).collect(Collectors.toUnmodifiableList());

		private Effect(String code, String description) {
			this.code = code;
			this.description = description;
			this.domainValue = new DomainValue(code, description);
		}

		@Override
		public String toCode() {
			return code;
		}

		@Override
		public String toLocalisedDescription() {
			return Util.nullSafeI18n(description);
		}

		@Override
		public DomainValue toDomainValue() {
			return domainValue;
		}

		public static Effect fromCode(String code) {
			Effect result = null;

			for (Effect value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static Effect fromLocalisedDescription(String description) {
			Effect result = null;

			for (Effect value : values()) {
				if (value.toLocalisedDescription().equals(description)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static List<DomainValue> toDomainValues() {
			return domainValues;
		}
	}

	/**
	 * Effect
	 * <br/>
	 * The effect the task's XML declares, which the validator has checked is at least what its steps can do; derived on each save, for the catalogue.
	 **/
	private Effect effect = Effect.reads;

	/**
	 * Shared With, in Words
	 * <br/>
	 * Whom the sharing and target name, in words: "the user Bob Smith", "the group Finance", "the role
					Kitchen Sink Dev", "everyone in the customer" or "no one". Never stored. The getter is overridden in
					the extension class. The Share action's agentConfirm names it, so that a person asked to confirm an
					agent's share sees whom it shares with.
	 **/
	private String shareTarget;

	@Override
	@XmlTransient
	public String getBizModule() {
		return Task.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return Task.DOCUMENT_NAME;
	}

	public static TaskExtension newInstance() {
		try {
			return AdminDocument.TASK.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
		}
		catch (RuntimeException e) {
			throw e;
		}
		catch (Exception e) {
			throw new DomainException(e);
		}
	}

	@Override
	@XmlTransient
	public String getBizKey() {
		try {
			return org.skyve.util.Binder.formatMessage("{module}.{name}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #effect} accessor.
	 * @return	The value.
	 **/
	public Effect getEffect() {
		return effect;
	}

	/**
	 * {@link #effect} mutator.
	 * @param effect	The new value.
	 **/
	@XmlElement
	public void setEffect(Effect effect) {
		preset(effectPropertyName, effect);
		this.effect = effect;
	}

	/**
	 * {@link #shareTarget} accessor.
	 * @return	The value.
	 **/
	public String getShareTarget() {
		return shareTarget;
	}

	/**
	 * {@link #shareTarget} mutator.
	 * @param shareTarget	The new value.
	 **/
	@XmlElement
	public void setShareTarget(String shareTarget) {
		this.shareTarget = shareTarget;
	}

	/**
	 * Shared with one user, group or role, which sharedWith names.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isSharedWithOne() {
		return (Sharing.user.equals(getSharing()) || Sharing.group.equals(getSharing()) || Sharing.role.equals(getSharing()));
	}

	/**
	 * {@link #isSharedWithOne} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotSharedWithOne() {
		return (! isSharedWithOne());
	}

	/**
	 * An administrator's override of a task file.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isSystem() {
		return (Namespace.system.equals(getNamespace()));
	}

	/**
	 * {@link #isSystem} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotSystem() {
		return (! isSystem());
	}

	/**
	 * Valid when last checked.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isValid() {
		return (State.valid.equals(getState()));
	}

	/**
	 * {@link #isValid} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotValid() {
		return (! isValid());
	}
}
