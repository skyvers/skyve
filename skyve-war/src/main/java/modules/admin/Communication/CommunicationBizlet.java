package modules.admin.Communication;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.stream.Collectors;

import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.Communication.FormatType;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.inject.Inject;
import modules.admin.Jobs.JobsBizlet;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Communication;
import modules.admin.domain.CommunicationTemplate;
import modules.admin.domain.Tag;

/**
 * Applies validation and lifecycle rules for communication generation and sending.
 */
public class CommunicationBizlet extends Bizlet<Communication> {
	public static final String SYSTEM_COMMUNICATION_JOB_NOTIFICATION = "SYSTEM Communication Job Notification";
	public static final String SYSTEM_COMMUNICATION_JOB_DEFAULT_SUBJECT = "Bulk Communication Job for '{description}' - Complete";
	public static final String SYSTEM_COMMUNICATION_JOB_DEFAULT_BODY = "The bulk communication job '{description}' for Tag '{tag.name}' is complete."
			+ JobsBizlet.SYSTEM_JOB_NOTIFICATION_LINK_TO_JOBS;

	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient CommunicationService communicationService;

	/**
	 * Performs the newInstance operation.
	 * @param communication the communication value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	public Communication newInstance(Communication communication) throws Exception {

		// set defaults
		Communication bean = communication;
		bean.setFormatType(FormatType.email);
		bean = communicationService.setLinks(bean);

		return super.newInstance(bean);
	}

	/**
	 * Performs the preExecute operation.
	 * @param actionName the actionName value
	 * @param communication the communication value
	 * @param parentBean the parentBean value
	 * @param webContext the webContext value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	public Communication preExecute(ImplicitActionName actionName, Communication communication, Bean parentBean,
			WebContext webContext) throws Exception {
		Communication bean = communication;

		if (ImplicitActionName.Edit.equals(actionName)) {
			bean = communicationService.setLinks(bean);
		}
		return super.preExecute(actionName, bean, parentBean, webContext);
	}

	/**
	 * Performs the checkForUnsavedData operation.
	 * @param communication the communication value
	 * @throws Exception if the operation fails
	 */
	public static void checkForUnsavedData(Communication communication) throws Exception {
		if (!communication.originalValues().isEmpty()) {
			// find if any field except results
			for (String s : communication.originalValues().keySet()) {
				if (!Communication.resultsPropertyName.equals(s)) {
					throw new ValidationException(
							new Message("You have unsaved changes. The Job cannot be run until data is saved." + s));
				}
			}
		}
	}

	/**
	 * Performs the getDynamicDomainValues operation.
	 * @param attributeName the attributeName value
	 * @param bean the bean value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	public List<DomainValue> getDynamicDomainValues(String attributeName, Communication bean) throws Exception {

		Persistence pers = CORE.getPersistence();
		List<DomainValue> result = new ArrayList<>();

		Customer customer = pers.getUser().getCustomer();

		if (Communication.documentNamePropertyName.equals(attributeName)) {
			if (bean.getModuleName() != null) {
				Module module = customer.getModule(bean.getModuleName());
				for (String documentName : module.getDocumentRefs().keySet()) {
					Document document = module.getDocument(customer, documentName);
					result.add(new DomainValue(document.getName(), document.getLocalisedSingularAlias()));
				}
				result.sort(Comparator.comparing(DomainValue::getLocalisedDescription));
			}
		}

		return result;
	}

	/**
	 * Performs the getVariantDomainValues operation.
	 * @param attributeName the attributeName value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	public List<DomainValue> getVariantDomainValues(String attributeName) throws Exception {

		List<DomainValue> result = new ArrayList<>();
		Persistence pers = CORE.getPersistence();

		Customer customer = pers.getUser().getCustomer();
		if (Communication.moduleNamePropertyName.equals(attributeName)) {
			for (Module module : customer.getModules()) {
				result.add(new DomainValue(module.getName(), module.getLocalisedTitle()));
			}
		}

		if (Communication.tagPropertyName.equals(attributeName)) {

			// look for OTHER tags
			DocumentQuery q = pers.newDocumentQuery(AdminDocument.TAG);
			q.addBoundOrdering(Tag.namePropertyName);

			List<Tag> tags = q.beanResults();
			for (Tag t : tags) {
				result.add(new DomainValue(t.getBizId(), t.getName()));
			}
		} else if (Communication.templatePropertyName.equals(attributeName)) {
			DocumentQuery q = pers.newDocumentQuery(AdminDocument.COMMUNICATION_TEMPLATE);
			List<CommunicationTemplate> templates = q.beanResults();
			result.addAll(templates.stream()
					.map(t -> new DomainValue(t.getBizId(), t.getBizKey()))
					.collect(Collectors.toList()));
		}

		return result;
	}

	/**
	 * Validates the expressions in the communication's templates: the sender, addressees, subject, body and calendar
	 * texts. They are data, so a method call, a class or an assignment in an expression is an error. The beans a
	 * communication is sent with are known only when it is sent, so the bindings are not checked.
	 *
	 * @param bean the communication
	 * @param e collects an error per refused template
	 * @throws Exception if the operation fails
	 */
	@Override
	public void validate(Communication bean, ValidationException e) throws Exception {
		validateTemplate(Communication.sendFromPropertyName, bean.getSendFrom(), e);
		validateTemplate(Communication.sendToPropertyName, bean.getSendTo(), e);
		validateTemplate(Communication.ccToPropertyName, bean.getCcTo(), e);
		validateTemplate(Communication.subjectPropertyName, bean.getSubject(), e);
		validateTemplate(Communication.bodyPropertyName, bean.getBody(), e);
		validateTemplate(Communication.calendarTitleExpressionPropertyName, bean.getCalendarTitleExpression(), e);
		validateTemplate(Communication.calendarDescriptionExpressionPropertyName, bean.getCalendarDescriptionExpression(), e);
		super.validate(bean, e);
	}

	/**
	 * Adds an error against the property when its template has an invalid or refused expression.
	 *
	 * @param propertyName the template's property
	 * @param template the template, or null
	 * @param e collects the error
	 */
	private static void validateTemplate(@Nonnull String propertyName, @Nullable String template, @Nonnull ValidationException e) {
		if (template != null) {
			String error = Binder.validateMessageData(template);
			if (error != null) {
				// the error quotes the expression the user typed
				e.getMessages().add(new Message(propertyName, Objects.requireNonNull(OWASP.escapeHtml(error))));
			}
		}
	}

	/**
	 * Performs the preDelete operation.
	 * @param bean the bean value
	 * @throws Exception if the operation fails
	 */
	@Override
	public void preDelete(Communication bean) throws Exception {
		if (bean.isLocked()) {

			Persistence pers = CORE.getPersistence();
			User user = pers.getUser();
			Customer customer = user.getCustomer();
			Document document = AdminDocument.COMMUNICATION.toDocument(customer);

			StringBuilder sb = new StringBuilder(64);
			@SuppressWarnings("null")
			String su = document.getAttribute(Communication.systemUsePropertyName).getLocalisedDisplayName();
			sb.append(su).append(' ').append(document.getLocalisedPluralAlias());
			sb.append(" may not be deleted unless ");
			sb.append(su).append(" is set to FALSE.");

			throw new ValidationException(new Message(sb.toString()));
		}
		super.preDelete(bean);
	}

	/**
	 * Performs the preRerender operation.
	 * @param source the source value
	 * @param bean the bean value
	 * @param webContext the webContext value
	 * @throws Exception if the operation fails
	 */
	@Override
	public void preRerender(String source, Communication bean, WebContext webContext) throws Exception {

		if (Communication.moduleNamePropertyName.equals(source)) {
			bean.setDocumentName(null);
		}

		super.preRerender(source, bean, webContext);
	}

}
