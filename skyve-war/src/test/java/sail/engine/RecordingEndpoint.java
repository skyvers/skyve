package sail.engine;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.IntSupplier;

import org.skyve.agent.AgentAnswer;
import org.skyve.sail.engine.AgentEndpoint;
import org.skyve.sail.engine.InProcessAgentEndpoint;
import org.skyve.sail.engine.SailEngineExecutor;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A test-only endpoint that reaches the engine in this JVM ({@link InProcessAgentEndpoint}) and records every call, a
 * person's confirmation and a person's answer the executor makes, each with its answer and the index of the step whose
 * result the executor records next (so the step that made it), for the SAIL converter's oracle test. It is a test's
 * recorder, not the plan's second mapper (which would run a script to draft a task).
 *
 * <p>Threading: not thread-safe; the executor's thread uses it.
 */
final class RecordingEndpoint implements AgentEndpoint {
	/**
	 * One recorded call.
	 *
	 * @param automation the index of the automation that made it, from 0
	 * @param step the index of the executor's result of the step that made it
	 * @param kind {@code call}, {@code confirm} or {@code answer}
	 * @param tool the tool
	 * @param arguments the arguments, as the executor sent them
	 * @param answer the engine's answer
	 */
	record Recorded(int automation,
					int step,
					@Nonnull String kind,
					@Nonnull String tool,
					@Nonnull Map<String, Object> arguments,
					@Nonnull AgentAnswer answer) {}

	/** The endpoint the calls go to. */
	private final AgentEndpoint engine = new InProcessAgentEndpoint();
	/** The calls, in the order they were made. */
	private final List<Recorded> calls = new ArrayList<>();
	/** The executor's result count at the end of each automation, in order. */
	private final List<Integer> automationEnds = new ArrayList<>();
	/** The executor's result count now, or nothing before {@link #watch}. */
	private @Nullable IntSupplier results;

	/**
	 * Watches an executor's results, so that each call is put down to the step that made it.
	 *
	 * @param executor the executor that calls through this endpoint; never {@code null}
	 */
	void watch(@Nonnull SailEngineExecutor executor) {
		results = () -> executor.getResults().size();
	}

	/**
	 * Returns the recorded calls.
	 *
	 * @return the calls, in order; never {@code null}
	 */
	@Nonnull List<Recorded> calls() {
		return calls;
	}

	/**
	 * Returns the executor's result count at the end of each automation.
	 *
	 * @return the counts, in order; never {@code null}
	 */
	@Nonnull List<Integer> automationEnds() {
		return automationEnds;
	}

	/**
	 * Returns the index of the step being executed.
	 *
	 * @return the executor's result count now
	 */
	private int step() {
		IntSupplier supplier = results;
		if (supplier == null) {
			throw new IllegalStateException("The recording endpoint watches no executor");
		}
		return supplier.getAsInt();
	}

	@Override
	public @Nullable String signIn(@Nullable String customerName,
									@Nonnull String userName,
									@Nonnull String password,
									@Nullable List<String> roleNames) {
		return engine.signIn(customerName, userName, password, roleNames);
	}

	@Override
	public void signOut() {
		engine.signOut();
	}

	@Override
	public void endAutomation() {
		automationEnds.add(Integer.valueOf(step()));
		engine.endAutomation();
	}

	@Override
	public @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return kept("call", tool, arguments, engine.call(tool, arguments));
	}

	@Override
	public @Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return kept("confirm", tool, arguments, engine.confirm(id, tool, arguments));
	}

	@Override
	public @Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return kept("answer", tool, arguments, engine.answer(id, code, tool, arguments));
	}

	/**
	 * Records a call.
	 *
	 * @param kind {@code call}, {@code confirm} or {@code answer}; never {@code null}
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments; never {@code null}
	 * @param answer the answer; never {@code null}
	 * @return the answer; never {@code null}
	 */
	private @Nonnull AgentAnswer kept(@Nonnull String kind, @Nonnull String tool, @Nonnull Map<String, Object> arguments, @Nonnull AgentAnswer answer) {
		calls.add(new Recorded(automationEnds.size(), step(), kind, tool, arguments, answer));
		return answer;
	}
}
