package modules.admin.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlSchemaType;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.domain.AbstractTransientBean;
import org.skyve.impl.domain.types.jaxb.TimestampMapper;

/**
 * Channel List
 * <br/>
 * This transient document describes the rows of the administrators' read-only list of the customer's cockpit channels: one channel with its owner and members.
			It holds no message text: administrators list channels and their members but read no message.
 * 
 * @stereotype "transient"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class MessageChannelList extends AbstractTransientBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "MessageChannelList";

	/** @hidden */
	public static final String titlePropertyName = "title";

	/** @hidden */
	public static final String ownerNamePropertyName = "ownerName";

	/** @hidden */
	public static final String memberCountPropertyName = "memberCount";

	/** @hidden */
	public static final String memberNamesPropertyName = "memberNames";

	/** @hidden */
	public static final String lastMessageTimePropertyName = "lastMessageTime";

	/**
	 * Channel
	 * <br/>
	 * The channel's name.
	 **/
	private String title;

	/**
	 * Owner
	 * <br/>
	 * The owner's name.
	 **/
	private String ownerName;

	/**
	 * Members
	 * <br/>
	 * How many members the channel has, the owner included.
	 **/
	private Integer memberCount;

	/**
	 * Member Names
	 * <br/>
	 * The members' names, joined and cut at 200 characters.
	 **/
	private String memberNames;

	/**
	 * Last Message
	 * <br/>
	 * The time of the channel's newest message, or its creation time while it has none (admin.MessageThread keeps no other creation time).
	 **/
	private Timestamp lastMessageTime;

	@Override
	@XmlTransient
	public String getBizModule() {
		return MessageChannelList.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return MessageChannelList.DOCUMENT_NAME;
	}

	public static MessageChannelList newInstance() {
		try {
			return AdminDocument.MESSAGE_CHANNEL_LIST.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("Channel List", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #title} accessor.
	 * @return	The value.
	 **/
	public String getTitle() {
		return title;
	}

	/**
	 * {@link #title} mutator.
	 * @param title	The new value.
	 **/
	@XmlElement
	public void setTitle(String title) {
		preset(titlePropertyName, title);
		this.title = title;
	}

	/**
	 * {@link #ownerName} accessor.
	 * @return	The value.
	 **/
	public String getOwnerName() {
		return ownerName;
	}

	/**
	 * {@link #ownerName} mutator.
	 * @param ownerName	The new value.
	 **/
	@XmlElement
	public void setOwnerName(String ownerName) {
		preset(ownerNamePropertyName, ownerName);
		this.ownerName = ownerName;
	}

	/**
	 * {@link #memberCount} accessor.
	 * @return	The value.
	 **/
	public Integer getMemberCount() {
		return memberCount;
	}

	/**
	 * {@link #memberCount} mutator.
	 * @param memberCount	The new value.
	 **/
	@XmlElement
	public void setMemberCount(Integer memberCount) {
		preset(memberCountPropertyName, memberCount);
		this.memberCount = memberCount;
	}

	/**
	 * {@link #memberNames} accessor.
	 * @return	The value.
	 **/
	public String getMemberNames() {
		return memberNames;
	}

	/**
	 * {@link #memberNames} mutator.
	 * @param memberNames	The new value.
	 **/
	@XmlElement
	public void setMemberNames(String memberNames) {
		preset(memberNamesPropertyName, memberNames);
		this.memberNames = memberNames;
	}

	/**
	 * {@link #lastMessageTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getLastMessageTime() {
		return lastMessageTime;
	}

	/**
	 * {@link #lastMessageTime} mutator.
	 * @param lastMessageTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setLastMessageTime(Timestamp lastMessageTime) {
		preset(lastMessageTimePropertyName, lastMessageTime);
		this.lastMessageTime = lastMessageTime;
	}
}
