package modules.admin.Communication.actions;

import java.util.List;

import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.Communication.ActionType;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.util.CommunicationUtil;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.inject.Inject;
import modules.admin.Tag.TagService;
import modules.admin.User.UserService;
import modules.admin.domain.Communication;
import modules.admin.domain.Contact;

/**
 * Server-side action for testing communication sending by overriding the recipient
 * to the current user's email address and sending to the first tagged item.
 */
public class TestSend implements ServerSideAction<Communication> {
	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient TagService tagService;
	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient UserService userService;

	/**
	 * Performs the execute operation.
	 * @param communication the communication value
	 * @param webContext the webContext value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	public ServerSideActionResult<Communication> execute(Communication communication, WebContext webContext) throws Exception {

		communication.setActionType(ActionType.sendImmediately);

		// set send to our own address
		Contact me = userService.currentAdminUserProxy().getContact();

		// Get First tagged item to test
		List<Bean> beans = tagService.getTaggedItemsForDocument(communication.getTag(), communication.getModuleName(),
				communication.getDocumentName());

		if (beans.isEmpty()) {
			throw new ValidationException(
					new Message("There are no tagged items - tag at least 1 (one) item to test this communication."));
		}

		String previousSendToOverride = communication.getSendToOverride();

		// override the recipient to the current logged in user's email address
		try {
			communication.setSendToOverride(me.getEmail1());
			CommunicationUtil.send(webContext, communication, CommunicationUtil.RunMode.ACTION,
					CommunicationUtil.ResponseMode.EXPLICIT, null, beans.get(0));
		} finally {
			// revert the recipient if there was one
			communication.setSendToOverride(previousSendToOverride);
		}

		return new ServerSideActionResult<>(communication);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
