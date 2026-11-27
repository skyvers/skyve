package modules.admin.User.actions;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.web.WebContext;

import modules.admin.Contact.ContactExtension;
import modules.admin.User.UserExtension;
import util.AbstractH2Test;

/**
 * Tests the growl of the User ResendActivation action, which needs the thread's persistence.
 */
class ResendActivationH2Test extends AbstractH2Test {
	/** The growl is markup, so the email address in it is escaped. */
	@Test
	@SuppressWarnings("static-method")
	void theGrowlEscapesTheEmailAddress() throws Exception {
		ContactExtension contact = new ContactExtension();
		contact.setEmail1("<b>someone</b>@example.com");
		// the user's activation and email are not what is tested: a mock does neither
		UserExtension user = mock(UserExtension.class);
		when(user.getContact()).thenReturn(contact);
		WebContext webContext = mock(WebContext.class);

		new ResendActivation().execute(user, webContext);

		verify(user).generateActivationDetailsAndSave(any());
		verify(webContext).growl(MessageSeverity.info, "Activation email sent to &lt;b&gt;someone&lt;/b&gt;@example.com.");
	}
}
