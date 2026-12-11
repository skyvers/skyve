package modules.admin.Tag;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Condition;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.ExpressionEvaluator;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import modules.admin.Jobs.JobsBizlet;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Tag;
import modules.admin.domain.Tag.FilterAction;
import modules.admin.domain.Tag.FilterOperator;

/**
 * Provides dynamic domain values, defaults, and rerender rules for admin tag editing.
 */
public class TagBizlet extends Bizlet<TagExtension> {
	public static final String SYSTEM_TAG_ACTION_NOTIFICATION = "SYSTEM Tag Action Notification";
	public static final String SYSTEM_TAG_ACTION_DEFAULT_SUBJECT = "Perform Document Action for Tag - Complete";
	public static final String SYSTEM_TAG_ACTION_DEFAULT_BODY = "The action for Tag {name} is complete."
			+ JobsBizlet.SYSTEM_JOB_NOTIFICATION_LINK_TO_JOBS;

	/**
	 * Computes dynamic domain values for module, document, condition, attribute, and action fields.
	 *
	 * @param attributeName The attribute requiring dynamic choices.
	 * @param bean The current tag bean context.
	 * @return Dynamic domain values for the requested attribute.
	 * @throws Exception If metadata resolution fails.
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public List<DomainValue> getDynamicDomainValues(String attributeName, TagExtension bean) throws Exception {
		Persistence pers = CORE.getPersistence();
		List<DomainValue> result = new ArrayList<>();

		Customer customer = pers.getUser().getCustomer();

		if (Tag.actionDocumentNamePropertyName.equals(attributeName)
				&& bean.getActionModuleName() != null) {
			Module module = customer.getModule(bean.getActionModuleName());
			for (String documentName : module.getDocumentRefs().keySet()) {
				Document document = module.getDocument(customer, documentName);
				result.add(new DomainValue(document.getName(), document.getLocalisedSingularAlias()));
			}
			result.sort(Comparator.comparing(DomainValue::getLocalisedDescription));
		}

		if (Tag.uploadDocumentNamePropertyName.equals(attributeName)
				&& bean.getUploadModuleName() != null) {
			Module module = customer.getModule(bean.getUploadModuleName());
			for (String documentName : module.getDocumentRefs().keySet()) {
				Document document = module.getDocument(customer, documentName);
				result.add(new DomainValue(document.getName(), document.getLocalisedSingularAlias()));
			}
			result.sort(Comparator.comparing(DomainValue::getLocalisedDescription));
		}

		if (Tag.attributeNamePropertyName.equals(attributeName)
				&& bean.getUploadModuleName() != null && bean.getUploadDocumentName() != null) {
			Module module = customer.getModule(bean.getUploadModuleName());
			Document document = module.getDocument(customer, bean.getUploadDocumentName());
			for (Attribute attribute : document.getAllAttributes(customer)) {
				result.add(new DomainValue(attribute.getName(), attribute.getLocalisedDisplayName()));
			}
			result.sort(Comparator.comparing(DomainValue::getLocalisedDescription));
		}

		if (Tag.operandTagPropertyName.equals(attributeName)) {
			// look for OTHER tags
			DocumentQuery q = pers.newDocumentQuery(AdminDocument.TAG);
			q.getFilter().addNotEquals(Bean.DOCUMENT_ID, bean.getBizId());
			q.addBoundOrdering(Tag.namePropertyName);

			List<Tag> tags = q.beanResults();
			for (Tag t : tags) {
				result.add(new DomainValue(t.getBizId(), t.getName()));
			}
			result.sort(Comparator.comparing(DomainValue::getLocalisedDescription));
		}

		if (Tag.documentActionPropertyName.equals(attributeName)
				&& bean.getActionModuleName() != null && bean.getActionDocumentName() != null) {
			Module module = customer.getModule(bean.getActionModuleName());
			Document document = module.getDocument(customer, bean.getActionDocumentName());
			for (String act : document.getDefinedActionNames()) {
				result.add(new DomainValue(act));
			}

			// add default save action
			result.addAll(TagDefaultAction.toDomainValues());
			result.sort(Comparator.comparing(DomainValue::getLocalisedDescription));
		}

		if (Tag.documentConditionPropertyName.equals(attributeName)
				&& bean.getActionModuleName() != null && bean.getActionDocumentName() != null) {
			Module module = customer.getModule(bean.getActionModuleName());
			Document document = module.getDocument(customer, bean.getActionDocumentName());
			for (String act : document.getConditionNames()) {
				Condition condition = document.getCondition(act);
				result.add(new DomainValue(act, (condition.getDescription() == null ? act : condition.getDescription())));
			}
			result.sort(Comparator.comparing(DomainValue::getLocalisedDescription));
		}

		return result;
	}

	/**
	 * Applies edit-time defaults and delete-time cleanup behavior.
	 *
	 * @param actionName The implicit action being executed.
	 * @param bean The current tag bean.
	 * @param parentBean Optional parent bean.
	 * @param webContext The current web context.
	 * @return The updated bean.
	 * @throws Exception If setup or cleanup fails.
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public TagExtension preExecute(ImplicitActionName actionName, TagExtension bean, Bean parentBean, WebContext webContext)
			throws Exception {
		if (ImplicitActionName.Edit.equals(actionName)) {
			if (bean.getUploadModuleName() == null) {
				Module homeModule = CORE.getUser().getCustomer().getHomeModule();
				bean.setUploadModuleName(homeModule.getName());
				bean.setUploadDocumentName(homeModule.getHomeDocumentName());
			}
			if (bean.getActionModuleName() == null) {
				Module homeModule = CORE.getUser().getCustomer().getHomeModule();
				bean.setActionModuleName(homeModule.getName());
				bean.setActionDocumentName(homeModule.getHomeDocumentName());
			}
			if (bean.getFileHasHeaders() == null) {
				bean.setFileHasHeaders(Boolean.TRUE);
			}
			if (bean.getFilterOperator() == null) {
				bean.setFilterOperator(FilterOperator.equals);
			}
			if (bean.getFilterAction() == null) {
				bean.setFilterAction(FilterAction.tagRecordsThatMatch);
			}
			if (bean.getFilterColumn() == null) {
				bean.setFilterColumn(Integer.valueOf(1));
			}
			bean.setCopyToUserTagName(bean.getName());

			// set counters
			TagExtension operandTag = bean.getOperandTag();
			bean.setOperandTagCount(Long.valueOf((operandTag == null) ? 0L : operandTag.count()));
			bean.setUploadTagged(Long.valueOf(bean.countDocument(bean.getUploadModuleName(), bean.getUploadDocumentName())));
			bean.setTotalTagged(Long.valueOf(bean.count()));

			bean.originalValues().clear();
		}

		if (ImplicitActionName.Delete.equals(actionName)) {
			EXT.getTagManager().clear(bean.getBizId());
		}

		return bean;
	}

	/**
	 * Returns module selections for upload/action module fields.
	 *
	 * @param attributeName The field requiring variant values.
	 * @return Module domain values for supported fields.
	 * @throws Exception If customer metadata cannot be read.
	 */
	@Override
	public List<DomainValue> getVariantDomainValues(String attributeName) throws Exception {
		List<DomainValue> result = new ArrayList<>();

		Customer customer = CORE.getUser().getCustomer();
		if (Tag.uploadModuleNamePropertyName.equals(attributeName) || Tag.actionModuleNamePropertyName.equals(attributeName)) {
			for (Module module : customer.getModules()) {
				result.add(new DomainValue(module.getName(), module.getLocalisedTitle()));
			}
		}

		return result;
	}

	/**
	 * Clears dependent fields when module/document source selections change.
	 *
	 * @param source The source field that triggered rerender.
	 * @param bean The current tag bean.
	 * @param webContext The current web context.
	 * @throws Exception If superclass rerender processing fails.
	 */
	@Override
	public void preRerender(String source, TagExtension bean, WebContext webContext) throws Exception {

		switch (source) {
			case Tag.uploadModuleNamePropertyName:
				bean.setUploadDocumentName(null);
				//$FALL-THROUGH$
			case Tag.uploadDocumentNamePropertyName:
				bean.setAttributeName(null);
				bean.setDocumentCondition(null);
				bean.setUploadTagged(Long.valueOf(bean.countDocument(bean.getUploadModuleName(), bean.getUploadDocumentName())));
				break;
			case Tag.actionModuleNamePropertyName:
				bean.setActionDocumentName(null);
				//$FALL-THROUGH$
			case Tag.actionDocumentNamePropertyName:
				bean.setDocumentAction(null);
				break;
			default:
				break;
		}
		super.preRerender(source, bean, webContext);
	}

	/**
	 * Validates an inline expression in the tag's condition. The condition is text from data, so the expression is
	 * validated with {@link ExpressionEvaluator#validateData(String, Class, Customer, Module, Document)} against the
	 * action document when it is chosen: a method call on a bean, a class or an assignment is an error. A condition
	 * name, a boolean binding, {@code true} or {@code false} is left to the action, which evaluates it.
	 *
	 * @param bean The tag.
	 * @param e Collects the error.
	 * @throws Exception If the metadata cannot be read.
	 */
	@Override
	public void validate(TagExtension bean, ValidationException e) throws Exception {
		String error = conditionError(bean);
		if (error != null) {
			// the error quotes the expression the user typed
			e.getMessages().add(new Message(Tag.documentConditionPropertyName, Objects.requireNonNull(OWASP.escapeHtml(error))));
		}
		super.validate(bean, e);
	}

	/**
	 * Validates the tag's condition when it is an inline expression, plain or negated.
	 *
	 * @param bean	The tag.
	 * @return	The error, or {@code null} when the condition is valid or not an inline expression.
	 */
	private static String conditionError(TagExtension bean) {
		String condition = bean.getDocumentCondition();
		if (condition == null) {
			return null;
		}
		boolean negated = BindUtil.isNegatedSkyveExpression(condition);
		if (! (negated || BindUtil.isSkyveExpression(condition))) {
			return null;
		}
		Customer customer = CORE.getCustomer();
		String moduleName = bean.getActionModuleName();
		Module module = (moduleName == null) ? null : customer.getModule(moduleName);
		Document document = actionDocument(customer, module, bean.getActionDocumentName());
		return ExpressionEvaluator.validateData(negated ? condition.substring(3) : condition, null, customer, module, document);
	}

	/**
	 * Returns the tag action's document, when its module and name are chosen.
	 *
	 * @param customer	The customer.
	 * @param module	The action module, or {@code null}.
	 * @param documentName	The action document name, or {@code null}.
	 * @return	The document, or {@code null} when it is not chosen.
	 */
	private static Document actionDocument(Customer customer, Module module, String documentName) {
		return ((module == null) || (documentName == null)) ? null : module.getDocument(customer, documentName);
	}
}
