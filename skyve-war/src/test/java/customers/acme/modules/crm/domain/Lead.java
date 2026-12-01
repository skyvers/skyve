package customers.acme.modules.crm.domain;

import org.skyve.impl.domain.AbstractPersistentBean;

import modules.test.domain.OverrideLinkTarget;

/**
 * The domain class of the fixture customers' lead, which the domain generator does not make for a module that only a
 * customer has.
 */
public class Lead extends AbstractPersistentBean {
	private static final long serialVersionUID = 1L;

	private String text;
	private OverrideLinkTarget target;

	@Override
	public String getBizModule() {
		return "crm";
	}

	@Override
	public String getBizDocument() {
		return "Lead";
	}

	@Override
	public String getBizKey() {
		return String.valueOf(text);
	}

	public String getText() {
		return text;
	}

	public void setText(String text) {
		preset("text", text);
		this.text = text;
	}

	public OverrideLinkTarget getTarget() {
		return target;
	}

	public void setTarget(OverrideLinkTarget target) {
		preset("target", target);
		this.target = target;
	}
}
