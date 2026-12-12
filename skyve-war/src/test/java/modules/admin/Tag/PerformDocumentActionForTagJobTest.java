package modules.admin.Tag;

import static org.hamcrest.CoreMatchers.allOf;
import static org.hamcrest.CoreMatchers.containsString;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.User;
import util.AbstractH2Test;

/**
 * Tests simple job branches for tagged document actions.
 */
@SuppressWarnings("static-method")
class PerformDocumentActionForTagJobTest extends AbstractH2Test {
	@Test
	void cancelReturnsNull() {
		assertNull(new PerformDocumentActionForTagJob().cancel());
	}

	@Test
	void executeWithNoDocumentActionCompletesWithoutProcessingItems() throws Exception {
		PerformDocumentActionForTagJob job = new PerformDocumentActionForTagJob();
		job.setBean(new TagExtension());

		job.execute();

		assertEquals(100, job.getPercentComplete());
		assertEquals(2, job.getLog().size());
		assertThat(job.getLog().get(0), containsString("Started Document Action"));
		assertThat(job.getLog().get(1), containsString("Finished Document Action"));
	}

	@Test
	void executeWithDefaultActionAndNoTaggedItemsLogsLifecycleAndCompletes() throws Exception {
		TagService tagService = mock(TagService.class);
		when(tagService.getTaggedItemsForDocument(any(), eq(User.MODULE_NAME), eq(User.DOCUMENT_NAME)))
				.thenReturn(List.<Bean>of());

		TagExtension tag = new TagExtension();
		tag.setDocumentAction(TagDefaultAction.tagValidate.toCode());
		tag.setActionModuleName(User.MODULE_NAME);
		tag.setActionDocumentName(User.DOCUMENT_NAME);
		tag.setNotification(Boolean.FALSE);
		PerformDocumentActionForTagJob job = new PerformDocumentActionForTagJob();
		job.setBean(tag);
		injectTagService(job, tagService);

		job.execute();

		assertEquals(100, job.getPercentComplete());
		assertEquals(2, job.getLog().size());
		assertThat(job.getLog().get(0), containsString("Started Document Action"));
		assertThat(job.getLog().get(1), containsString("Finished Document Action"));
	}

	/**
	 * Each form of condition a tag can hold is evaluated as data: literals, declared conditions and their inverse,
	 * boolean attributes and safe expressions work, and a method call on the bean fails the item with the reason.
	 */
	@Test
	void executeEvaluatesEachFormOfConditionAsData() {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName("safe");
		user.setActivated(Boolean.TRUE);
		String satisfied = " - Successful";
		String unsatisfied = " - Condition not satisfied";
		assertAll(() -> assertThat(run("true", user), containsString(satisfied)),
					() -> assertThat(run("false", user), containsString(unsatisfied)),
					() -> assertThat(run("created", user), containsString(unsatisfied)),
					() -> assertThat(run("notCreated", user), containsString(satisfied)),
					() -> assertThat(run(User.activatedPropertyName, user), containsString(satisfied)),
					() -> assertThat(run("{el:bean.userName == 'safe'}", user), containsString(satisfied)),
					() -> assertThat(run("not{el:bean.userName == 'safe'}", user), containsString(unsatisfied)),
					() -> assertThat(run("{el:bean.getClass() != null}", user),
										allOf(containsString(" - Unsuccessful"),
												containsString("Expression bean.getClass() != null is refused in text from data: [beanMethod] At line 1, column 6: an expression calls no method on a admin.User: read its attributes."))),
					() -> assertThat(run("el:bean.getClass()", user),
										allOf(containsString(" - Unsuccessful"), containsString("an expression calls no method on a admin.User: read its attributes."))),
					() -> assertThat(run("{el:1}'${(f -> f(f))(f -> f(f))}'${1}", user),
										allOf(containsString(" - Unsuccessful"), containsString("At line 1, column 2: a `}` outside a string would end the expression early."))),
					() -> assertThat(run("not{el:1}'${(f -> f(f))(f -> f(f))}'${1}", user),
										allOf(containsString(" - Unsuccessful"), containsString("At line 1, column 2: a `}` outside a string would end the expression early."))));
	}

	/**
	 * Runs a validate action for a tag with the condition over the one bean.
	 *
	 * @return	the job's log line for the bean
	 */
	private static String run(String condition, Bean bean) throws Exception {
		TagService tagService = mock(TagService.class);
		when(tagService.getTaggedItemsForDocument(any(), eq(User.MODULE_NAME), eq(User.DOCUMENT_NAME)))
				.thenReturn(List.of(bean));

		TagExtension tag = new TagExtension();
		tag.setDocumentAction(TagDefaultAction.tagValidate.toCode());
		tag.setActionModuleName(User.MODULE_NAME);
		tag.setActionDocumentName(User.DOCUMENT_NAME);
		tag.setDocumentCondition(condition);
		tag.setNotification(Boolean.FALSE);
		PerformDocumentActionForTagJob job = new PerformDocumentActionForTagJob();
		job.setBean(tag);
		injectTagService(job, tagService);

		job.execute();

		List<String> log = job.getLog();
		assertEquals(3, log.size(), condition);
		String result = log.get(1);
		assertThat(result, containsString("with condition [" + condition + "]"));
		return result;
	}

	private static void injectTagService(PerformDocumentActionForTagJob job, TagService tagService) throws Exception {
		Field field = PerformDocumentActionForTagJob.class.getDeclaredField("tagService");
		field.setAccessible(true);
		field.set(job, tagService);
	}
}
