package org.skyve.impl.web.service.agent.draft;

import java.util.List;
import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * One engine call a task draft is made from: as the session log kept it from the gate, or as the SAIL converter
 * derived it from a script step (the call the engine executor makes for that step, without running it).
 *
 * <p>What the call's answer showed is known only for a call the gate answered ({@code answered}). A call derived from a
 * script is not answered: it has empty {@code changes}, {@code shown} and {@code rows} and no {@code refusal}, and the
 * builder treats each value it sets as a candidate input (a script's {@code {var:x}} from outside and {@code {run}}
 * included: they are plain values).
 *
 * <p><b>A value only a run would know</b> (seam decision S-3): in a call not answered, a value that a run takes from an
 * earlier call's answer is written {@link #answerOf(int) answerOf(n)}, where {@code n} is that call's sequence: the
 * record a {@code find} answered, set into a lookup; the row an {@code add} made, as a later call's {@code row}; the
 * row a {@code rows} or {@code query} page offered, as a later {@code zoomIn}'s, {@code select}'s or {@code remove}'s
 * {@code row}; the value a {@code get} read, as a later {@code set}'s value. The text that chose it (a lookup's picked
 * description, a {@code rowContaining}) is in {@code shown} under the binding (for a grid row, the grid's binding).
 * {@link #answeredBy(Object)} reads it back.
 *
 * <p><b>Conversations.</b> An answered call's {@code conversation} is the engine's key; an unanswered call's is a label
 * the source makes up, the same for every call of one conversation. {@code openedFrom} names the conversation whose
 * call opened this one; the builder ties a child to the latest call of that conversation before the child's first.
 *
 * <p><b>What an answer showed.</b> For a call that enters a frame ({@code open}, {@code zoomIn}, {@code add} of a row
 * it zooms into), {@code changes} holds every field the new frame shows, its value when the frame was entered; for any
 * other call, the fields whose value its answer changed. An {@code add}'s new row is the one entry of {@code rows}
 * ({@code bizId}); a {@code find}'s candidates and a {@code rows} or {@code query} page are {@code rows}. Which values
 * are {@code personal} or stricter is read from the attribute's metadata ({@code module}, {@code document}, the
 * binding), for answered and unanswered calls alike: no component marks it.
 *
 * <p><b>Sequence.</b> The order the log recorded the calls, after each answered: a task run's own calls ({@code taskRun}
 * set) come before the {@code runTask} or {@code endTask} call that made them, which the builder keeps in their place.
 *
 * <p>Never held here: a principal key, a token, {@code actedBy}, or a file's bytes. The maps and lists may hold
 * {@code null} values (a call that clears a field); whoever makes a {@code DraftCall} does not change them after.
 *
 * <p>Threading: the record is immutable once made, as above.
 *
 * @param sequence the call's place in its session or script, from 1, increasing; a decision names calls by it
 * @param answered {@code true} for a call the gate answered (the session log's), {@code false} for one derived from a
 * 			script without running it
 * @param conversation the key of the conversation the call acted in (for an {@code open}, the one it answered; the
 * 			{@code c} without any bizId part), or {@code null} for a call outside any conversation (a read tool)
 * @param openedFrom the key of the conversation this one was opened from, or {@code null} for one opened by the agent
 * @param module the module of the document the call acted on (for an {@code open}, the one it opened), or {@code null}
 * 			for a call outside any conversation
 * @param document the name of the document the call acted on, or {@code null} as for {@code module}
 * @param tool the tool called, such as {@code set}; never {@code null}
 * @param arguments the call's arguments as sent, but for content: an {@code attach}'s file is its {@code fileName},
 * 			{@code contentType}, {@code size} and {@code sha256}, never its bytes; never {@code null}
 * @param refusal the refusal's code, or {@code null} for a call that answered
 * @param taskRun the id of the task run that made the call, or {@code null} for a call the agent made itself
 * @param personConfirmed whether the call carried a person's confirmation of a held call
 * @param answerCode the code of the person's answer to a question the call carried, or {@code null} for none
 * @param changes the values, encoded as the tools send them, by binding: every field of a frame the call entered, else
 * 			the fields its answer showed changed (see above); empty when not known; never {@code null}
 * @param shown the text the answer showed for each changed field that refers to a record (a lookup's description), by
 * 			binding; in a call not answered, the text that chose an {@link #answerOf(int)} value; empty when not known;
 * 			never {@code null}
 * @param rows the rows the answer offered or made (a {@code find}'s candidates, a {@code rows} or {@code query} page,
 * 			an {@code add}'s new row), each its {@code bizId} and the cells or description shown; empty when not known;
 * 			never {@code null}
 */
public record DraftCall(int sequence,
						boolean answered,
						@Nullable String conversation,
						@Nullable String openedFrom,
						@Nullable String module,
						@Nullable String document,
						@Nonnull String tool,
						@Nonnull Map<String, Object> arguments,
						@Nullable String refusal,
						@Nullable String taskRun,
						boolean personConfirmed,
						@Nullable String answerCode,
						@Nonnull Map<String, Object> changes,
						@Nonnull Map<String, String> shown,
						@Nonnull List<Map<String, Object>> rows) implements DraftStep {
	/** How {@link #answerOf(int)} starts. */
	private static final String ANSWER_PREFIX = "{answer:";

	/**
	 * Returns the value, in a call not answered, that stands for what an earlier call's answer gave a run (seam
	 * decision S-3).
	 *
	 * @param sequence the earlier call's sequence, from 1
	 * @return the value, such as <code>{answer:3}</code>; never {@code null}
	 */
	public static @Nonnull String answerOf(int sequence) {
		return ANSWER_PREFIX + sequence + '}';
	}

	/**
	 * Returns the earlier call a value stands for, if it is one {@link #answerOf(int)} made.
	 *
	 * @param value an argument's value, or {@code null}
	 * @return the earlier call's sequence, or {@code null} if the value is not one {@link #answerOf(int)} made
	 */
	public static @Nullable Integer answeredBy(@Nullable Object value) {
		if ((value instanceof String text) && text.startsWith(ANSWER_PREFIX) && text.endsWith("}")) {
			String digits = text.substring(ANSWER_PREFIX.length(), text.length() - 1);
			if ((! digits.isEmpty()) && (digits.length() < 10) && digits.chars().allMatch(Character::isDigit)) {
				return Integer.valueOf(digits);
			}
		}
		return null;
	}
}
