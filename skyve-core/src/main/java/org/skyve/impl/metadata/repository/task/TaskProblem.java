package org.skyve.impl.metadata.repository.task;

import jakarta.annotation.Nonnull;

/**
 * One problem the task validator found in a task or a behaviour action file.
 *
 * <p>The codes are the constants of this record: stable words that a test, a client or {@code describeTask}'s
 * {@code invalid} list can match, where the message is for the author.
 *
 * <p>Threading: immutable.
 *
 * @param path where the problem is, as the file's elements and attributes name it, such as
 * 			{@code steps[3].set@binding}, {@code steps[1].if.then[0].action@name} or {@code inputs[0]@attribute};
 * 			never {@code null}
 * @param code what kind of problem it is, one of this record's constants; never {@code null}
 * @param message the problem, in plain text for the author; never {@code null}
 */
public record TaskProblem(@Nonnull String path, @Nonnull String code, @Nonnull String message) {
	/**
	 * The task could not be read: its file is not well formed, not valid against {@code task.xsd}, or its
	 * {@code name} is not its file's name.
	 */
	public static final String LOAD = "load";
	/**
	 * The file's validation threw an exception it did not expect, which the problem names; the customer's other files
	 * are still validated.
	 */
	public static final String FAILED = "failed";
	/** A required attribute is missing (a model built in code), so the rest of its statement is not checked. */
	public static final String REQUIRED = "required";
	/** A view that the steps show a record in cannot be read. */
	public static final String VIEW = "view";
	/** The task has both or neither of {@code <steps>} and {@code <java>}. */
	public static final String IMPLEMENTATION = "implementation";
	/** The declared {@code effect} is less than the effect the steps derive. */
	public static final String EFFECT = "effect";
	/** The task's {@code confirm} is less than its effect or its steps need (P10). */
	public static final String CONFIRM = "confirm";
	/** A module that does not exist or that the customer does not have. */
	public static final String MODULE = "module";
	/** A document that does not exist in its module. */
	public static final String DOCUMENT = "document";
	/** A binding that does not resolve on the current document, or that the statement cannot use. */
	public static final String BINDING = "binding";
	/** An action that does not exist on the current document, or that an agent may never run. */
	public static final String ACTION = "action";
	/** A role that is not a role of the task's module. */
	public static final String ROLE = "role";
	/** An input that is neither bound nor typed, or both, or that misuses a collection input's parts. */
	public static final String INPUT = "input";
	/** An input's {@code default} that is not a literal of its type. */
	public static final String DEFAULT = "default";
	/** An output that is neither bound nor typed, or both, or that no {@code get}, {@code find} or {@code call} assigns. */
	public static final String OUTPUT = "output";
	/** A variable that is not defined where it is used. */
	public static final String VARIABLE = "variable";
	/**
	 * A name that is reserved for expressions ({@code bean}, {@code user}, {@code stash}), or is an expression
	 * function's, which it would hide.
	 */
	public static final String RESERVED = "reserved";
	/**
	 * An input or output bound to an attribute an agent is never told of: a {@code secret} one, or one whose usage is
	 * {@code view}.
	 */
	public static final String HIDDEN = "hidden";
	/** A name that is given twice. */
	public static final String DUPLICATE = "duplicate";
	/** An expression that cannot be typed (or, in a behaviour action file, does not validate). */
	public static final String EXPRESSION = "expression";
	/** An expression that uses a form the task mode refuses (P5). */
	public static final String EXPRESSION_REFUSED = "expressionRefused";
	/** An expression whose type the statement cannot use, such as a condition that is not a boolean. */
	public static final String TYPE = "type";
	/** A {@code find} that is neither a lookup nor a list, or that names a query or column that does not exist. */
	public static final String FIND = "find";
	/** An {@code ask} with no option, with an option code given twice, or that an {@code onFailure} reaches. */
	public static final String ASK = "ask";
	/** A {@code forEach} whose source is not exactly one collection. */
	public static final String FOR_EACH = "forEach";
	/** A {@code call} whose callee does not exist, or whose {@code with} or {@code result} does not match it. */
	public static final String CALL = "call";
	/** A {@code call} that reaches the calling task again. */
	public static final String CALL_CYCLE = "callCycle";
	/** A {@code call} that nests deeper than {@link TaskValidator#MAX_CALL_DEPTH}. */
	public static final String CALL_DEPTH = "callDepth";
	/** A {@code <java className>} that names no class implementing the task contract. */
	public static final String JAVA = "java";
	/** A statement that needs an open record where the steps have none. */
	public static final String NO_RECORD = "noRecord";
	/** A save, OK or delete below the record, where the engine refuses them. */
	public static final String ZOOMED_IN = "zoomedIn";
	/** A {@code zoomOut} where nothing is zoomed into. */
	public static final String ZOOM_OUT = "zoomOut";
	/** An {@code if}'s branches, or a {@code forEach}'s body, that leave the steps on different documents. */
	public static final String BRANCHES = "branches";
	/** A stored task with a Java implementation (P18). */
	public static final String STORED_JAVA = "storedJava";
	/** A stored task with a literal bizId, or a UUID-shaped literal (P18). */
	public static final String STORED_BIZ_ID = "storedBizId";
	/** A stored task that confirms a view's confirmation text itself (P18). */
	public static final String STORED_CONFIRMED = "storedConfirmed";
	/** A stored task with a {@code surface} (P18). */
	public static final String STORED_SURFACE = "storedSurface";
	/**
	 * A {@code call} of a saved task (P18): a task file, or an administrator's override of one, may not call one, and a
	 * saved task's call of one cannot be resolved when the task is validated, as it would be resolved with the
	 * caller's visibility, which no validation has.
	 */
	public static final String STORED_CALL = "storedCall";
	/**
	 * An {@code <unresolved>} placeholder: a step a draft could not make a statement of. Refused in every task, file
	 * or stored, so that a task still holding one never runs.
	 */
	public static final String UNRESOLVED = "unresolved";
	/**
	 * A surfaced file task whose tool name, {@code <module>_<Name>}, is not a valid MCP tool name: more than 128
	 * characters, a character other than an ASCII letter, digit or underscore, or an underscore in the task's name.
	 */
	public static final String SURFACE_NAME = "surfaceName";
}
