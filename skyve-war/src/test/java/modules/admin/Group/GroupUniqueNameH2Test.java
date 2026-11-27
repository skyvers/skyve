package modules.admin.Group;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import util.AbstractH2Test;

/**
 * The group's unique name message is markup, so the name a user typed in it is escaped ({@code {name|EscapedHTML}}).
 */
class GroupUniqueNameH2Test extends AbstractH2Test {
	private static final String TYPED = "<b>typed</b>";

	@Test
	@SuppressWarnings({"static-method", "java:S1854"}) // the saved group is not read again
	void aDuplicateNameMessageEscapesTheTypedName() {
		Persistence p = CORE.getPersistence();
		DataBuilder db = new DataBuilder().fixture(FixtureType.crud);
		GroupExtension first = db.build(AdminDocument.GROUP);
		first.setName(TYPED);
		first = p.save(first);
		GroupExtension second = db.build(AdminDocument.GROUP);
		second.setName(TYPED);

		UniqueConstraintViolationException e = assertThrows(UniqueConstraintViolationException.class, () -> p.save(second));

		assertEquals("The group &lt;b&gt;typed&lt;/b&gt; already exists.", e.getMessages().get(0).getText());
	}
}
