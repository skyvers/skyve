package modules.kitchensink;

import java.util.LinkedHashMap;
import java.util.Map;

import org.skyve.metadata.task.TaskContext;
import org.skyve.metadata.task.TaskImplementation;

import jakarta.annotation.Nonnull;

/**
 * The kitchen sink's Java task, {@code kitchensink.JavaClaim}: works out the tax on an amount through a new agent
 * fixture's view, as its claim would, then cancels the record, saving nothing. Each step is one engine call through
 * the task context, as the run's user and through the view guard; with {@code probeHidden} it first sets Internal Code,
 * which is not on the view, so the guard refuses the call and the run fails.
 */
public class JavaClaimTask implements TaskImplementation {
	/** The conversation argument and result field. */
	private static final String C = "c";
	/** The argument naming a field. */
	private static final String BINDING = "binding";
	/** The argument holding a field's value, and {@code get}'s result field. */
	private static final String VALUE = "value";

	/**
	 * Opens a new agent fixture, sets its kind and amount, reads its tax and cancels it.
	 *
	 * @param context the run's engine calls; never {@code null}
	 * @param inputs {@code amount} and {@code probeHidden}; never {@code null}
	 * @return the output {@code tax}; never {@code null}
	 */
	@Override
	public @Nonnull Map<String, Object> run(@Nonnull TaskContext context, @Nonnull Map<String, Object> inputs) {
		Map<String, Object> open = new LinkedHashMap<>();
		open.put("module", "kitchensink");
		open.put("document", "AgentFixture");
		String c = (String) context.call("open", open).get(C);
		c = set(context, c, "kind", "Travel");
		if (Boolean.TRUE.equals(inputs.get("probeHidden"))) {
			c = set(context, c, "internalCode", "Hidden");
		}
		c = set(context, c, "amount", inputs.get("amount"));
		Map<String, Object> get = new LinkedHashMap<>();
		get.put(C, c);
		get.put(BINDING, "amountTax");
		Object tax = context.call("get", get).get(VALUE);
		Map<String, Object> cancel = new LinkedHashMap<>();
		cancel.put(C, c);
		context.call("cancel", cancel);
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("tax", tax);
		return result;
	}

	/**
	 * Sets a field of the record.
	 *
	 * @param context the run's engine calls; never {@code null}
	 * @param c the conversation; never {@code null}
	 * @param binding the field; never {@code null}
	 * @param value its value
	 * @return the conversation after the call; never {@code null}
	 */
	private static @Nonnull String set(@Nonnull TaskContext context, @Nonnull String c, @Nonnull String binding, Object value) {
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(C, c);
		arguments.put(BINDING, binding);
		arguments.put(VALUE, value);
		return (String) context.call("set", arguments).get(C);
	}
}
