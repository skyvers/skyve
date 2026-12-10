package modules.admin.Tag;

import java.util.Date;
import java.util.Iterator;
import java.util.List;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.job.Job;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.tag.TagManager;
import org.skyve.util.BeanValidator;
import org.skyve.util.CommunicationUtil;
import org.skyve.util.CommunicationUtil.ResponseMode;
import org.skyve.util.PushMessage;

import jakarta.annotation.Nonnull;
import jakarta.inject.Inject;
import modules.admin.domain.DataMaintenance.EvictOption;

/**
 * Job that executes server-side actions on tagged items with optional
 * condition evaluation. Iterates through all items tagged with a specific tag and
 * performs the configured action on each item that meets the optional condition criteria.
 * 
 * <p>
 * Supports both custom document actions defined in the module and default tag actions:
 * <ul>
 * <li>tagDelete - Untags and permanently deletes the item</li>
 * <li>tagValidate - Validates the item against its document schema</li>
 * <li>tagUpsert - Updates or inserts the item using upsert operation</li>
 * </ul>
 * 
 * <p>
 * Features configurable cache eviction options and can automatically untag
 * successfully processed items. Optionally sends email notifications upon completion.
 */
public class PerformDocumentActionForTagJob extends Job {
	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient TagService tagService;

	/**
	 * Indicates cancellation is not implemented for this job.
	 *
	 * @return Always {@code null}.
	 */
	@Override
	public String cancel() {
		return null;
	}

	/**
	 * Executes the configured action against each tagged bean in scope that meets the tag's condition.
	 * The condition must be one the action document declares.
	 *
	 * @throws DomainException If the condition is not one of the document's conditions.
	 * @throws Exception If metadata lookup or action execution fails.
	 */
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public void execute() throws Exception {

		List<String> log = getLog();

		TagExtension tag = (TagExtension) getBean();
		log.add("Started Document Action for Tagged Items Job at " + new Date());

		if (tag.getDocumentAction() != null) {

			// get relevant document to action
			Persistence pers = CORE.getPersistence();
			User user = pers.getUser();
			Customer customer = user.getCustomer();
			Module module = customer.getModule(tag.getActionModuleName());
			Document document = module.getDocument(customer, tag.getActionDocumentName());

			// The condition is chosen from the document's conditions, but the server does not check a dynamic domain,
			// so refuse any other text: an inline expression would run with the full expression language
			String condition = tag.getDocumentCondition();
			if ((condition != null) && (document.getCondition(condition) == null)) {
				throw new DomainException("The condition " + condition + " is not a condition of " + module.getName() + '.' +
											document.getName() + ", so the tag action cannot run", false);
			}

			// get action from actionname
			ServerSideAction<Bean> act = null;
			EvictOption evict = tag.getEvictOption();

			// retrieve action for non-default actions only
			if (!TagDefaultAction.isDefaultTagAction(tag.getDocumentAction())) {
				act = document.getServerSideAction(customer, tag.getDocumentAction(), true);
			}

			List<Bean> beans = tagService.getTaggedItemsForDocument(tag, tag.getActionModuleName(), tag.getActionDocumentName());

			int size = beans.size();
			int processed = 0;
			Iterator<Bean> it = beans.iterator();
			TagManager tm = EXT.getTagManager();
			boolean retrieve = false;
			while (it.hasNext()) {
				PersistentBean pb = (PersistentBean) it.next();

				StringBuilder sb = new StringBuilder();
				sb.append("Action request for [").append(tag.getDocumentAction());
				sb.append("] for document [").append(tag.getActionDocumentName()).append("] - ");
				if (condition != null) {
					sb.append(" with condition [").append(condition).append("] - ");
				} else {
					sb.append(" unconditionally ");
				}
				try {
					if (retrieve) {
						pb = retrieve(pers, pb);
					}
					// Inside the try, since a bizKey can lazy load
					sb.append("'").append(pb.getBizKey()).append("'");
					boolean conditionSatisfied = true;
					if (condition != null) {
						conditionSatisfied = pb.evaluateCondition(condition);
					}
					if (conditionSatisfied) {
						if (act != null) {
							CustomerImpl internalCustomer = (CustomerImpl) customer;
							boolean vetoed = internalCustomer.interceptBeforeServerSideAction(document, tag.getDocumentAction(), pb,
									null);
							if (!vetoed) {
								ServerSideActionResult<Bean> result = act.execute(pb, null);
								internalCustomer.interceptAfterServerSideAction(document, tag.getDocumentAction(), result, null);
								pb = (PersistentBean) result.getBean();
							}
						}

						if (TagDefaultAction.tagDelete.equals(TagDefaultAction.fromCode(tag.getDocumentAction()))) {
							// remove from tag and delete
							tm.untag(tag.getBizId(), pb);
							pers.delete(pb);
						} else if (TagDefaultAction.tagValidate.equals(TagDefaultAction.fromCode(tag.getDocumentAction()))) {
							BeanValidator.validateBeanAgainstDocument(document, pb);
						} else if (TagDefaultAction.tagUpsert.equals(TagDefaultAction.fromCode(tag.getDocumentAction()))) {
							pers.upsertBeanTuple(pb);
						} else {
							pers.save(pb);
						}

						// untag successfully processed beans
						if (Boolean.TRUE.equals(tag.getUnTagSuccessful())) {
							tm.untag(tag.getBizId(), pb);
						}

						pers.commit(false);
						if (EvictOption.bean.equals(evict)) {
							pers.evictCached(pb);
						} else if (EvictOption.all.equals(evict)) {
							pers.evictAllCached();
						}
						pers.begin();

						sb.append(" - Successful");

					} else {
						sb.append(" - Condition not satisfied");
					}

				} catch (Exception e) {
					// Roll back this item's work, or the next item's commit would roll back with it.
					// That detaches the items still to come, so retrieve them from now on.
					pers.rollback();
					pers.begin();
					retrieve = true;
					sb.append(" - Unsuccessful");
					sb.append("\n").append(e.getMessage());
				}
				processed++;
				setPercentComplete((int) (((float) processed) / ((float) size) * 100F));

				log.add(sb.toString());
			}

			if (Boolean.TRUE.equals(tag.getNotification())) {

				// send email notification for completion of Job
				CommunicationUtil.sendFailSafeSystemCommunication(TagBizlet.SYSTEM_TAG_ACTION_NOTIFICATION,
						TagBizlet.SYSTEM_TAG_ACTION_DEFAULT_SUBJECT, TagBizlet.SYSTEM_TAG_ACTION_DEFAULT_BODY, ResponseMode.SILENT,
						null, tag);
			}
		}

		setPercentComplete(100);
		log.add("Finished Document Action for Tagged Items Job at " + new Date());
		EXT.push(new PushMessage().user(CORE.getUser()).growl(MessageSeverity.info, "Tag action Job completed."));
	}

	/**
	 * Retrieve a tagged item again, after a rollback has detached it.
	 * Also used by {@link DeleteAllTaggedDataForTagJob}.
	 */
	static @Nonnull PersistentBean retrieve(@Nonnull Persistence pers, @Nonnull PersistentBean item) {
		PersistentBean result = pers.retrieve(item.getBizModule(), item.getBizDocument(), item.getBizId());
		if (result == null) {
			throw new NoResultsException();
		}
		return result;
	}
}
