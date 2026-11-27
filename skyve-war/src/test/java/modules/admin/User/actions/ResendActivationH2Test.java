package modules.admin.User.actions;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.web.WebContext;

import jakarta.inject.Inject;
import modules.admin.Contact.ContactExtension;
import modules.admin.User.UserExtension;
import util.AbstractH2Test;

/**
 * Tests the growl of the User ResendActivation action. The action needs the thread's persistence; the user and its
 * contact are mocks, as saving the activation and sending the email are not what is tested.
 */
@SuppressWarnings("java:S5786") // Weld injects only into a public test class
public class ResendActivationH2Test extends AbstractH2Test {
	@Inject
	private ResendActivation action;

	/** The growl is markup, so the email address in it is escaped. */
	@Test
	void theGrowlEscapesTheEmailAddress() throws Exception {
		ContactExtension contact = mock(ContactExtension.class);
		when(contact.getEmail1()).thenReturn("<b>someone</b>@example.com");
		UserExtension user = mock(UserExtension.class);
		when(user.getContact()).thenReturn(contact);
		WebContext webContext = mock(WebContext.class);

		action.execute(user, webContext);

		verify(user).generateActivationDetailsAndSave(any());
		verify(user).sendUserRegistrationEmail();
		verify(webContext).growl(MessageSeverity.info, "Activation email sent to &lt;b&gt;someone&lt;/b&gt;@example.com.");
	}
}
