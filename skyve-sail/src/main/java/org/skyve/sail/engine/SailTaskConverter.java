package org.skyve.sail.engine;

import java.util.List;

import org.skyve.CORE;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.sail.language.Automation;

import jakarta.annotation.Nonnull;

/**
 * Converts a SAIL script to task drafts, without running it (plan_agent_mcp_3.md, scope item 17; P20; research R5.4):
 * each step becomes the calls the engine executor ({@link SailEngineExecutor}) makes for it, carries nothing (a check,
 * a login, a context step, a tab), or cannot cross (a step a task cannot take, such as a browser-only navigation, or
 * whose value only a run would know). The calls are {@link org.skyve.impl.web.service.agent.draft.DraftCall}s that are
 * not answered, and a step that cannot cross is a
 * {@link org.skyve.impl.web.service.agent.draft.DraftUnresolved}, which the task draft builder writes as an
 * {@code <unresolved>} element that the validator refuses in every runnable task. The executor is the oracle: a test
 * runs the kitchen-sink and converters scripts through it and asserts that the calls are the same, with each difference
 * named.
 *
 * <p>The converter writes only the plan's statements (decision 44): a SAIL step name reaches a draft only as the name of
 * an {@code <unresolved>} step. It never writes a literal bizId as a value a run would know: a record a lookup, list or
 * grid row found by text, the row a grid's New made, and a value a {@code captureValue} kept are
 * {@code DraftCall.answerOf(n)} of the call whose answer gives it, with the text that chose it in the call's
 * {@code shown}. A value with {@code {run}} or a {@code {var:x}} the script does not capture is kept as written, as a
 * candidate input. A value typed as display text is typed with the attribute's converter as the executor types it
 * ({@link DisplayText}), so a number typed with more places than its converter shows is the number as shown, as a
 * browser stores it; the report says so.
 *
 * <p>The unit of a draft is a part of the script: an interaction with its before and after steps, or the automation's
 * before or after steps. The converter follows the contexts across the whole automation as the executor does, but a
 * step in a conversation another part opened, or using a value another part captured, cannot cross: a task opens its
 * own records.
 *
 * <p>Threading: stateless; each call converts on the calling thread, which must have a user of the customer
 * ({@code CORE.getUser()}), as the executor's thread has, since a list's driving document is resolved as the executor
 * resolves it.
 */
public final class SailTaskConverter {
	/**
	 * Prevents instances.
	 */
	private SailTaskConverter() {
	}

	/**
	 * Converts an automation, part by part.
	 *
	 * <p>Complexity: O(s) in the automation's steps, each reading the metadata of its view.
	 *
	 * @param customer the customer whose metadata types the values and finds the documents and views; never
	 * 			{@code null}
	 * @param automation the automation, as {@code XMLMetaData.unmarshalSAILScenarioString} reads it; never
	 * 			{@code null}
	 * @return the parts: the automation's before steps if it has any, each interaction, then its after steps if it has
	 * 			any; never {@code null}
	 * @throws IllegalArgumentException if the thread's user is not of the customer
	 */
	public static @Nonnull List<SailConversion> convert(@Nonnull Customer customer, @Nonnull Automation automation) {
		String customerName = customer.getName();
		String userCustomerName = CORE.getUser().getCustomerName();
		if (! customerName.equals(userCustomerName)) {
			throw new IllegalArgumentException("The SAIL converter converts for customer " + customerName +
												" on a thread whose user is of customer " + userCustomerName);
		}
		return new SailStepMapper(customer).convert(automation);
	}
}
