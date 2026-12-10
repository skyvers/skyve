package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.impl.dialog.DialogsProtocol.Answer;
import org.skyve.impl.web.service.agent.AgentWebContext.Asked;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingQuestion;
import org.skyve.impl.web.service.agent.AgentWebContext.Replay;
import org.skyve.impl.web.service.agent.DefaultAgentService.Reply;

/**
 * A pending question, its replay and the reply that answers it print without the question's id, the replayed call's
 * arguments or the answers given so far, so that logging one never shows what lets a caller answer the question or
 * what the agent may not log.
 */
class AgentQuestionTextTest {
	/** The pending question's id, which no text may show. */
	private static final String QUESTION_ID = "question-id-secret";
	/** A value in the replayed call's arguments, which no text may show. */
	private static final String ARGUMENT = "argument-secret";
	/** The id of an answer given so far, which no text may show. */
	private static final String ANSWER_ID = "answer-id-secret";

	/** A replay of a save with one answer given so far. */
	private final Replay replay = new Replay("save", "{\"c\":\"" + ARGUMENT + "\"}", List.of(new Answer(ANSWER_ID, "YES")));
	/** A reply answering the pending question Yes. */
	private final Reply reply = new Reply(QUESTION_ID, true, "YES");

	/**
	 * A replay shows its tool and how many answers it carries, not its arguments or answers.
	 */
	@Test
	void aReplayShowsItsToolAndHowManyAnswersOnly() {
		String text = replay.toString();

		assertAll(() -> assertEquals("Replay[tool=save, answers=1]", text),
					() -> assertFalse(text.contains(ARGUMENT), text),
					() -> assertFalse(text.contains(ANSWER_ID), text));
	}

	/**
	 * A pending question shows its tool, record, expiry, replay and title, not its id, digest, lock, message or
	 * buttons.
	 */
	@Test
	void aPendingQuestionShowsNoIdOrArguments() {
		Asked asked = new Asked("skyve-question", "Contact Jo", "Contact Jo: Send it?", List.of("YES", "NO"), List.of());
		PendingQuestion question = new PendingQuestion(QUESTION_ID, "save", "digest-secret", "biz", "lock-secret", 42L,
														replay, Map.of(), asked);
		String text = question.toString();

		assertAll(() -> assertEquals("PendingQuestion[tool=save, bizId=biz, expires=42, replay=Replay[tool=save, answers=1], title=Contact Jo]",
										text),
					() -> assertFalse(text.contains(QUESTION_ID), text),
					() -> assertFalse(text.contains("digest-secret"), text),
					() -> assertFalse(text.contains("lock-secret"), text));
	}

	/**
	 * A reply shows whether it answers a question and its code, not the id it carries.
	 */
	@Test
	void aReplyShowsNoId() {
		String text = reply.toString();

		assertAll(() -> assertEquals("Reply[question=true, code=YES]", text),
					() -> assertFalse(text.contains(QUESTION_ID), text));
	}
}
