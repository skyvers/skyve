package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Base64;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.stream.IntStream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.cache.AgentConversationCacheConfig;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * The session log ({@link AgentSessionLog}, item 15 of 3c): what it keeps of each call through the gate, for whom, how
 * many and for how long. Another key's entries are never returned; the 501st entry drops the first, as does a call
 * past the key's character budget; an idle log is
 * gone once the conversations' idle time has passed (by the time passed in, never by waiting); a file's bytes are
 * never kept, only its name, type, size and hash; a run's calls take no place in the log, but feed the diffs of what
 * the agent saw, and draftTask's replays leave nothing; a refused call keeps no value,
 * so a {@code secret} value an agent sent is never kept; an observation is kept as what changed; and keeping a call
 * never throws.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentSessionLogH2Test extends AbstractSkyveTest {
	private static final long NOW = 1_000_000L;
	/** The refusal of a binding the view does not show, as a guard answers it. */
	private static final String NOT_ON_VIEW = "notOnView";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentPrincipal principal;

	/**
	 * Lets the customer's users use agents, switches access control off and makes a principal.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		principal = AgentFixtures.principal(agentUser(AGENT_USER, DEV));
	}

	/**
	 * Forgets every log, then restores access control, the customer's agent roles and the test user.
	 */
	@AfterEach
	void restore() {
		AgentSessionLog.forget(Long.MAX_VALUE);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/** One key's log is never another's: each reads only its own calls, and a key with none reads nothing. */
	@Test
	void anotherKeysEntriesAreNeverReturned() {
		AgentPrincipal other = AgentFixtures.principal(agentUser(AGENT_USER, DEV));
		keep(principal, "mine");
		keep(other, "theirs");

		assertAll(() -> assertEquals(List.of("mine"), texts(AgentSessionLog.kept(principal.key(), NOW).steps())),
					() -> assertEquals(List.of("theirs"), texts(AgentSessionLog.kept(other.key(), NOW).steps())),
					() -> assertEquals(List.of(), AgentSessionLog.kept("nobody", NOW).steps()));
	}

	/** A key keeps its last {@value AgentSessionLog#MAX_ENTRIES} calls: the 501st drops the first. */
	@Test
	void theFiveHundredAndFirstEntryDropsTheFirst() {
		for (int i = 1; i <= AgentSessionLog.MAX_ENTRIES + 1; i++) {
			keep(principal, "call" + i);
		}
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), NOW).steps();

		assertAll(() -> assertEquals(AgentSessionLog.MAX_ENTRIES, steps.size()),
					() -> assertEquals(2, steps.get(0).sequence(), "the first is dropped"),
					() -> assertEquals("call2", texts(steps).get(0)),
					() -> assertEquals(AgentSessionLog.MAX_ENTRIES + 1, steps.get(steps.size() - 1).sequence()));
	}

	/**
	 * A key's calls hold at most {@value AgentSessionLog#MAX_KEY_CHARACTERS} characters of text in all: past it the
	 * oldest are dropped first, and no more of them than it takes.
	 */
	@Test
	void theKeysCharacterBudgetHoldsAndDropsTheOldestFirst() {
		int calls = 100;
		for (int i = 1; i <= calls; i++) {
			keep(principal, i + "-" + "x".repeat(60_000));
		}
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), NOW).steps();
		int size = steps.size();
		long held = steps.stream().mapToLong(AgentSessionLog::characters).sum();
		// the oldest kept holds as many characters as any dropped, or one more
		long oldest = AgentSessionLog.characters(steps.get(0));
		List<Integer> sequences = steps.stream().map(DraftStep::sequence).toList();
		List<Integer> newest = IntStream.rangeClosed(calls - size + 1, calls).boxed().toList();

		assertAll(() -> assertTrue(size < calls, "some were dropped"),
					() -> assertTrue(held <= AgentSessionLog.MAX_KEY_CHARACTERS, held + " characters held"),
					() -> assertTrue(held + oldest > AgentSessionLog.MAX_KEY_CHARACTERS, "no more dropped than it takes"),
					() -> assertEquals(newest, sequences, "the oldest dropped first"));
	}

	/**
	 * A log idle as long as a conversation may be is forgotten, key and all: read a moment before, it is there; at the
	 * expiry, it is gone.
	 */
	@Test
	void anIdleLogIsGoneAfterTheExpiry() {
		long idle = AgentSessionLog.idleMillis();
		keep(principal, "idle");

		String key = principal.key();
		List<DraftStep> before = AgentSessionLog.kept(key, NOW + idle - 1).steps();
		List<DraftStep> after = AgentSessionLog.kept(key, NOW + idle).steps();

		AgentConversationCacheConfig cache = Objects.requireNonNull(UtilImpl.AGENT_CONVERSATION_CACHE);

		assertAll(() -> assertEquals(cache.getExpiryInMinutes() * 60_000L, idle, "the conversations' idle time"),
					() -> assertTrue(idle > 0),
					() -> assertEquals(1, before.size()),
					() -> assertEquals(List.of(), after));
	}

	/** An attach keeps its file's name, type, size and SHA-256, never its bytes. */
	@Test
	void noBytesOfAnAttachAreKept() throws NoSuchAlgorithmException {
		byte[] bytes = "a receipt's bytes".getBytes(StandardCharsets.UTF_8);
		String base64 = Base64.getEncoder().encodeToString(bytes);
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.BINDING_KEY, "receipt");
		arguments.put(AgentContent.FILE_NAME_KEY, "receipt.txt");
		arguments.put(AgentContent.CONTENT_TYPE_KEY, "text/plain");
		arguments.put(AgentToolNames.BASE64_KEY, base64);
		AgentSessionLog.keep(principal, AgentToolNames.ATTACH, arguments, null, new AgentAnswer(Map.of(), null, null), NOW);

		DraftCall call = (DraftCall) AgentSessionLog.kept(principal.key(), NOW).steps().get(0);
		Map<String, Object> kept = call.arguments();
		String hash = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));

		assertAll(() -> assertFalse(kept.containsKey(AgentToolNames.BASE64_KEY), kept::toString),
					() -> assertFalse(call.toString().contains(base64), call::toString),
					() -> assertEquals("receipt.txt", kept.get(AgentContent.FILE_NAME_KEY)),
					() -> assertEquals("text/plain", kept.get(AgentContent.CONTENT_TYPE_KEY)),
					() -> assertEquals(Long.valueOf(bytes.length), kept.get(AgentContent.SIZE_KEY)),
					() -> assertEquals(hash, kept.get(AgentContent.SHA256_KEY)));
	}

	/**
	 * A task run's own calls take no place in the log, however many: 600 of them, more than the log keeps, leave the
	 * agent's earlier call kept, with nothing dropped.
	 */
	@Test
	void aRunsCallsTakeNoPlaceInTheLog() {
		keep(principal, "before");
		AgentPrincipal run = principal.withTaskRun("run-1 kitchensink.MakeClaim");
		for (int i = 0; i < 600; i++) {
			keep(run, "byTheRun");
		}
		keep(principal, "after");
		AgentSessionLog.Kept kept = AgentSessionLog.kept(principal.key(), NOW);

		assertAll(() -> assertEquals(List.of("before", "after"), texts(kept.steps())),
					() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(2)), sequences(kept.steps())),
					() -> assertNull(kept.droppedAtHead()),
					() -> assertNull(kept.droppedLoose()));
	}

	/**
	 * A task run's observation still feeds the diffs of what the agent saw: after a run saw a field change, the agent's
	 * next observation of the conversation shows no change the agent did not make.
	 */
	@Test
	void aRunsObservationFeedsTheDiffs() {
		String webId = "r".repeat(36) + "-b1";
		Map<String, Object> arguments = Map.of(AgentToolNames.CONVERSATION_KEY, webId);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, arguments, null, observation(webId, field("reference", "A")), NOW);
		AgentSessionLog.keep(principal.withTaskRun("run-1 kitchensink.MakeClaim"), AgentToolNames.OBSERVE, arguments, null,
								observation(webId, field("reference", "B")), NOW + 1);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, arguments, null, observation(webId, field("reference", "B")), NOW + 2);
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), NOW + 2).steps();

		assertAll(() -> assertEquals(2, steps.size(), steps::toString),
					() -> assertEquals(Map.of(), ((DraftCall) steps.get(1)).changes(), "the run saw B"));
	}

	/**
	 * A call of draftTask's own preview replay leaves nothing: no entry, and no observation for the diffs, so a replay
	 * cannot crowd out what the agent saw.
	 */
	@Test
	void aReplaysCallsLeaveNothing() {
		String webId = "p".repeat(36) + "-b1";
		Map<String, Object> arguments = Map.of(AgentToolNames.CONVERSATION_KEY, webId);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, arguments, null, observation(webId, field("reference", "A")), NOW);
		AgentSessionLog.keep(principal.withTaskRun(DefaultTaskRunner.taskRun("draft:" + UUID.randomUUID(), "draft:kitchensink.MakeClaim")),
								AgentToolNames.OBSERVE, arguments, null, observation(webId, field("reference", "B")), NOW + 1);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, arguments, null, observation(webId, field("reference", "B")), NOW + 2);
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), NOW + 2).steps();

		assertAll(() -> assertEquals(2, steps.size(), steps::toString),
					() -> assertEquals(Map.of("reference", "B"), ((DraftCall) steps.get(1)).changes(), "the replay's observation was not kept"));
	}

	/**
	 * A refused call is kept with its refusal and no value: a {@code secret} field's value an agent sent, refused
	 * {@code notOnView} by the tool, is never in the log, though the call is.
	 */
	@Test
	void aSecretValueSentIsRefusedAndNeverKept() {
		AgentConversationClient client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		String conversation = client.conversation(AgentGridFixture.DOCUMENT_NAME);
		Map<String, Object> added = ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, AgentGridFixture.linesPropertyName)));
		String row = lineOf(added);
		AgentAnswer refused = client.call(AgentToolNames.SET, args(c(added), AgentToolNames.GRID_KEY, AgentGridFixture.linesPropertyName, AgentToolNames.ROW_KEY, row,
																	AgentToolNames.BINDING_KEY, "pin", AgentToolNames.VALUE_KEY, "4321-secret"));
		List<DraftStep> steps = AgentSessionLog.kept(client.principal().key(), System.currentTimeMillis()).steps();
		DraftCall last = (DraftCall) steps.get(steps.size() - 1);

		assertAll(() -> assertEquals(NOT_ON_VIEW, refused.code(), refused::message),
					() -> assertEquals(NOT_ON_VIEW, last.refusal()),
					() -> assertFalse(last.arguments().containsKey(AgentToolNames.VALUE_KEY), last::toString),
					() -> assertFalse(steps.toString().contains("4321-secret"), "no step keeps the value"));
	}

	/**
	 * An observation is kept as what changed: every field of the frame an {@code open} entered, then only what a
	 * {@code set} changed (the amount, and the tax the view worked out from it).
	 */
	@Test
	void anObservationIsKeptAsWhatChanged() {
		AgentConversationClient client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		client.setOk(conversation, AgentFixture.amountPropertyName, DraftSessions.AMOUNT);
		List<DraftStep> steps = AgentSessionLog.kept(client.principal().key(), System.currentTimeMillis()).steps();
		DraftCall open = (DraftCall) steps.get(0);
		DraftCall set = (DraftCall) steps.get(1);

		assertAll(() -> assertTrue(open.changes().containsKey(AgentFixture.referencePropertyName), open::toString),
					() -> assertEquals(Set.of(AgentFixture.amountPropertyName, AgentFixture.amountExTaxPropertyName, AgentFixture.amountTaxPropertyName),
										set.changes().keySet(), set::toString),
					() -> assertEquals(List.of(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME), List.of(set.module(), set.document())),
					() -> assertEquals(AgentConversationClient.key(conversation), set.conversation()));
	}

	/**
	 * A call with more text than the log keeps for one is kept as a step that says so, so that a draft of it says it
	 * cannot carry it.
	 */
	@Test
	void aCallTooLargeToKeepIsKeptAsUnresolved() {
		Map<String, Object> arguments = Map.of(AgentToolNames.VALUE_KEY, "x".repeat(AgentSessionLog.MAX_ENTRY_CHARACTERS + 1));
		AgentSessionLog.keep(principal, AgentToolNames.SET, arguments, null, new AgentAnswer(Map.of(), null, null), NOW);
		DraftStep step = AgentSessionLog.kept(principal.key(), NOW).steps().get(0);

		assertAll(() -> assertInstanceOf(DraftUnresolved.class, step),
					() -> assertEquals(AgentToolNames.SET, ((DraftUnresolved) step).step()));
	}

	/**
	 * Keeping a call never throws, whatever the call holds: the call's answer stands, and the log goes on. An answered
	 * call or a refused call it fails to keep is a step that says it could not keep the call, so that a draft names the
	 * gap; a task run's call whose answer it fails to read leaves nothing, as a run's calls take no place in the log.
	 */
	@Test
	void keepingACallNeverThrows() {
		Map<String, Object> broken = new LinkedHashMap<>() {
			private static final long serialVersionUID = 1L;

			@Override
			public Set<Map.Entry<String, Object>> entrySet() {
				throw new IllegalStateException("broken");
			}

			@Override
			public Object get(Object key) {
				throw new IllegalStateException("broken");
			}
		};
		AgentPrincipal run = principal.withTaskRun("run-1 kitchensink.MakeClaim");

		assertAll(() -> assertDoesNotThrow(() -> AgentSessionLog.recordCall(principal, AgentToolNames.SET, broken, null, new AgentAnswer(Map.of(), null, null))),
					() -> assertDoesNotThrow(() -> AgentSessionLog.recordCall(principal, AgentToolNames.SET, broken, null,
																				new AgentAnswer(null, NOT_ON_VIEW, "refused"))),
					() -> assertDoesNotThrow(() -> AgentSessionLog.recordCall(run, AgentToolNames.OBSERVE, Map.of(), null, new AgentAnswer(broken, null, null))));
		keep(principal, "after");
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), NOW).steps();

		assertAll(() -> assertEquals(3, steps.size(), steps::toString),
					() -> assertTrue(steps.subList(0, 2).stream().allMatch(step -> (step instanceof DraftUnresolved unkept) &&
																					unkept.reason().contains("could not keep this call")),
										steps::toString),
					() -> assertEquals(List.of("after"), texts(steps.subList(2, 3))));
	}

	/**
	 * A call whose step cannot be kept is still kept under the conversation it acted in, so that it stays in that
	 * conversation's draft and out of any other's.
	 */
	@Test
	void aCallThatCannotBeKeptStaysInItsConversation() {
		String webId = "k".repeat(36) + "-b1";
		Map<String, Object> unlisted = new LinkedHashMap<>() {
			private static final long serialVersionUID = 1L;

			@Override
			public Set<Map.Entry<String, Object>> entrySet() {
				throw new IllegalStateException("broken");
			}
		};
		unlisted.put(AgentToolNames.CONVERSATION_KEY, webId);
		AgentSessionLog.keep(principal, AgentToolNames.SET, unlisted, null, new AgentAnswer(null, NOT_ON_VIEW, "refused"), NOW);
		AgentSessionLog.Kept kept = AgentSessionLog.kept(principal.key(), NOW);

		assertAll(() -> assertTrue((kept.steps().get(0) instanceof DraftUnresolved unkept) && unkept.reason().contains("could not keep this call"),
									kept.steps()::toString),
					() -> assertEquals(Map.of(Integer.valueOf(1), AgentSessionLog.conversationKey(webId)), kept.unresolvedIn()));
	}

	/** A call with no answer keeps nothing: the gate always gives one, and nothing else is a call to keep. */
	@Test
	void aCallWithNoAnswerKeepsNothing() {
		AgentSessionLog.keep(principal, AgentToolNames.QUERY, Map.of(AgentToolNames.TEXT_KEY, "unanswered"), null, null, NOW);

		assertEquals(List.of(), AgentSessionLog.kept(principal.key(), NOW).steps());
	}

	/** When the conversations never expire (an idle time of 0), neither do the logs. */
	@Test
	void aLogNeverExpiresWhenTheConversationsDoNot() {
		AgentConversationCacheConfig original = UtilImpl.AGENT_CONVERSATION_CACHE;
		try {
			UtilImpl.AGENT_CONVERSATION_CACHE = new AgentConversationCacheConfig(100, 0);
			keep(principal, "kept");

			assertEquals(List.of("kept"), texts(AgentSessionLog.kept(principal.key(), Long.MAX_VALUE).steps()));
		}
		finally {
			UtilImpl.AGENT_CONVERSATION_CACHE = original;
		}
	}

	/**
	 * A call whose rows alone take it past what the log keeps for one is kept without its rows, rather than as a step
	 * too large to keep.
	 */
	@Test
	void rowsTooLargeToKeepAreDroppedAndTheCallKept() {
		List<Map<String, Object>> rows = List.of(Map.of("bizId", "a", "name", "x".repeat(AgentSessionLog.MAX_ENTRY_CHARACTERS)));
		AgentSessionLog.keep(principal, AgentToolNames.QUERY, Map.of(AgentToolNames.TEXT_KEY, "wide"), null,
								new AgentAnswer(Map.of(AgentToolNames.ROWS_KEY, rows), null, null), NOW);
		DraftStep step = AgentSessionLog.kept(principal.key(), NOW).steps().get(0);

		assertAll(() -> assertInstanceOf(DraftCall.class, step),
					() -> assertEquals(List.of(), ((DraftCall) step).rows()),
					() -> assertEquals(List.of("wide"), texts(List.of(step))));
	}

	/**
	 * A file's base64 that does not decode (which the tools refuse, so no answered call has one) is kept as a step that
	 * says so, never silently left out, and no size or hash is made up for it; a {@code base64} beside no
	 * {@code fileName} is no file, and is kept as the text sent.
	 */
	@Test
	void aFileThatIsNotBase64IsUnresolvedAndOtherBase64IsText() {
		Map<String, Object> file = Map.of(AgentToolNames.BINDING_KEY, "receipt", AgentContent.FILE_NAME_KEY, "receipt.pdf",
											AgentToolNames.BASE64_KEY, "abcde"); // five characters: no whole bytes
		Map<String, Object> text = Map.of(AgentToolNames.BASE64_KEY, "abcde");
		AgentAnswer answer = new AgentAnswer(Map.of(), null, null);

		assertDoesNotThrow(() -> AgentSessionLog.recordCall(principal, AgentToolNames.ATTACH, file, null, answer));
		assertDoesNotThrow(() -> AgentSessionLog.recordCall(principal, "kitchensink_EncodedNote", text, null, answer));
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), System.currentTimeMillis()).steps();
		assertEquals(2, steps.size(), steps::toString);
		DraftStep attach = steps.get(0);
		DraftStep surfaced = steps.get(1);
		assertAll(() -> assertTrue((attach instanceof DraftUnresolved unresolved) && unresolved.reason().contains("not base64"), attach::toString),
					() -> assertEquals(text, ((DraftCall) surfaced).arguments()));
	}

	/**
	 * A step kept as unresolved belongs to its own conversation: an {@code open} too large to keep, of Y, made while X
	 * was being worked in, is Y's, and is in Y's span and not in X's, wherever it lies.
	 */
	@Test
	void anUnresolvedStepIsTakenByItsOwnConversation() {
		String x = "x".repeat(36) + "-b1";
		String y = "y".repeat(36) + "-b1";
		AgentAnswer done = new AgentAnswer(Map.of(), null, null);
		AgentSessionLog.keep(principal, AgentToolNames.SET, args(x, AgentToolNames.BINDING_KEY, "reference", AgentToolNames.VALUE_KEY, "A"), null, done, NOW);
		AgentSessionLog.keep(principal, AgentToolNames.OPEN, Map.of(AgentToolNames.MODULE_KEY, AgentFixture.MODULE_NAME, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME),
								null, observation(y, field("notes", "y".repeat(AgentSessionLog.MAX_ENTRY_CHARACTERS + 1))), NOW + 1);
		AgentSessionLog.keep(principal, AgentToolNames.SET, args(x, AgentToolNames.BINDING_KEY, "reference", AgentToolNames.VALUE_KEY, "B"), null, done, NOW + 2);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, args(y), null, done, NOW + 3);
		AgentSessionLog.Kept kept = AgentSessionLog.kept(principal.key(), NOW + 3);
		String xKey = AgentSessionLog.conversationKey(x);
		String yKey = AgentSessionLog.conversationKey(y);

		assertAll(() -> assertInstanceOf(DraftUnresolved.class, kept.steps().get(1), "too large to keep"),
					() -> assertEquals(Map.of(Integer.valueOf(2), yKey), kept.unresolvedIn()),
					() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(3)), sequences(AgentDrafts.span(kept, xKey)), "X's span"),
					() -> assertEquals(List.of(Integer.valueOf(2), Integer.valueOf(4)), sequences(AgentDrafts.span(kept, yKey)), "Y's span"));
	}

	/**
	 * Dropping a {@value AgentToolNames#DRAFT_TASK} call notes nothing, as no span holds one: a span that starts with the
	 * first call kept after it lost nothing, and has no gap.
	 */
	@Test
	void droppingADraftTaskLeavesNoGap() {
		String a = "a".repeat(36) + "-b1";
		String b = "b".repeat(36) + "-b1";
		AgentAnswer done = new AgentAnswer(Map.of(), null, null);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, args(a), null, done, NOW);
		AgentSessionLog.keep(principal, AgentToolNames.DRAFT_TASK, Map.of(), null, done, NOW);
		// two past the bound: the observe of A and the draftTask are dropped
		for (int i = 0; i < AgentSessionLog.MAX_ENTRIES; i++) {
			AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, args(b), null, done, NOW);
		}
		AgentSessionLog.Kept kept = AgentSessionLog.kept(principal.key(), NOW);
		List<DraftStep> span = AgentDrafts.span(kept, null);

		assertAll(() -> assertEquals(3, kept.steps().get(0).sequence(), "the first two were dropped"),
					() -> assertNull(kept.droppedAtHead()),
					() -> assertNull(kept.droppedLoose()),
					() -> assertEquals(Map.of(), kept.dropped(), "A is named by no kept call"),
					() -> assertEquals(AgentSessionLog.MAX_ENTRIES, span.size()),
					() -> assertEquals(3, span.get(0).sequence(), "no gap in front"));
	}

	/**
	 * A refused call keeps only the arguments that are never data, at any depth: not a search's text, not an argument
	 * the log does not know (a task input sent by name), not a value inside a set's values; a refused surfaced task's
	 * call keeps none of its arguments, whatever their names.
	 */
	@Test
	void aRefusedCallKeepsOnlyWhatIsNeverData() {
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.CONVERSATION_KEY, "c-1");
		arguments.put(AgentToolNames.BINDING_KEY, "category");
		arguments.put(AgentToolNames.TEXT_KEY, "searched");
		arguments.put("pin", "4321");
		arguments.put(AgentToolNames.VALUES_KEY, List.of(Map.of(AgentToolNames.BINDING_KEY, "kind", AgentToolNames.VALUE_KEY, "sent")));
		AgentAnswer refusal = new AgentAnswer(null, NOT_ON_VIEW, "refused");
		AgentSessionLog.keep(principal, AgentToolNames.FIND, arguments, null, refusal, NOW);
		AgentSessionLog.keep(principal, "kitchensink_SurfacedClaim", Map.of("name", "Fares", "code", "4321"), null, refusal, NOW + 1);
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), NOW + 1).steps();
		DraftCall find = (DraftCall) steps.get(0);
		DraftCall surfaced = (DraftCall) steps.get(1);

		assertAll(() -> assertEquals(Map.of(AgentToolNames.CONVERSATION_KEY, "c-1", AgentToolNames.BINDING_KEY, "category",
											AgentToolNames.VALUES_KEY, List.of(Map.of(AgentToolNames.BINDING_KEY, "kind"))),
										find.arguments()),
					() -> assertEquals(Map.of(), surfaced.arguments()),
					() -> assertEquals(List.of(NOT_ON_VIEW, NOT_ON_VIEW), List.of(find.refusal(), surfaced.refusal())));
	}

	/**
	 * The last observation of a conversation is kept for the diffs only within the bound of one call: past it, the
	 * next observation's every field counts as changed, though it changed nothing.
	 */
	@Test
	void anObservationTooLargeToKeepIsNotKeptForTheDiffs() {
		String webId = "k".repeat(36) + "-b1";
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, Map.of(AgentToolNames.CONVERSATION_KEY, webId), null,
								observation(webId, field("notes", "x".repeat(AgentSessionLog.MAX_ENTRY_CHARACTERS + 1)), field("reference", "R")), NOW);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, Map.of(AgentToolNames.CONVERSATION_KEY, webId), null,
								observation(webId, field("reference", "R")), NOW + 1);
		AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, Map.of(AgentToolNames.CONVERSATION_KEY, webId), null,
								observation(webId, field("reference", "R")), NOW + 2);
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), NOW + 2).steps();

		assertAll(() -> assertInstanceOf(DraftUnresolved.class, steps.get(0), "too large to keep"),
					() -> assertEquals(Map.of("reference", "R"), ((DraftCall) steps.get(1)).changes(), "the large one was not kept"),
					() -> assertEquals(Map.of(), ((DraftCall) steps.get(2)).changes(), "the small one was"));
	}

	/**
	 * A call whose arguments nest deeper than the log keeps is kept as a step that says so, and keeping it does not
	 * throw, however deep it nests (here deep enough to overflow a recursive copy).
	 */
	@Test
	void argumentsNestedTooDeepAreKeptAsUnresolved() {
		Object nested = "bottom";
		for (int i = 0; i < 100_000; i++) {
			nested = List.of(nested);
		}
		Map<String, Object> arguments = Map.of(AgentToolNames.VALUE_KEY, nested);
		AgentAnswer answer = new AgentAnswer(Map.of(), null, null);

		assertDoesNotThrow(() -> AgentSessionLog.recordCall(principal, AgentToolNames.SET, arguments, null, answer));
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), System.currentTimeMillis()).steps();
		assertAll(() -> assertEquals(1, steps.size()),
					() -> assertInstanceOf(DraftUnresolved.class, steps.get(0)));
	}

	// helpers

	/** Keeps a query call whose text argument names it, at {@link #NOW}. */
	private static void keep(AgentPrincipal principal, String text) {
		AgentSessionLog.keep(principal, AgentToolNames.QUERY, Map.of(AgentToolNames.TEXT_KEY, text), null,
								new AgentAnswer(Map.of(AgentToolNames.ROWS_KEY, List.of()), null, null), NOW);
	}

	/** Makes an observation of a claim's frame in a conversation, by its web id, of the fields given. */
	@SafeVarargs
	private static AgentAnswer observation(String webId, Map<String, Object>... fields) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.CONVERSATION_KEY, webId);
		result.put(AgentToolNames.MODULE_KEY, AgentFixture.MODULE_NAME);
		result.put(AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME);
		result.put("bizId", "b1");
		result.put(AgentToolNames.FIELDS_KEY, List.of(fields));
		return new AgentAnswer(result, null, null);
	}

	/** Makes an observation's field. */
	private static Map<String, Object> field(String binding, Object value) {
		return Map.of(AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value);
	}

	/** Returns the steps' sequences. */
	private static List<Integer> sequences(List<DraftStep> steps) {
		return steps.stream().map(DraftStep::sequence).toList();
	}

	/** Returns the text argument of each call. */
	private static List<String> texts(List<DraftStep> steps) {
		return steps.stream().map(step -> (String) ((DraftCall) step).arguments().get(AgentToolNames.TEXT_KEY)).toList();
	}

	/** Returns the bizId of the one line an observation's Lines grid shows. */
	private static String lineOf(Map<String, Object> observation) {
		for (Map<String, Object> grid : AgentFixtures.list(observation, "grids")) {
			if (AgentGridFixture.linesPropertyName.equals(grid.get(AgentToolNames.BINDING_KEY))) {
				return (String) AgentFixtures.list(grid, AgentToolNames.ROWS_KEY).get(0).get("bizId");
			}
		}
		throw new AssertionError("no lines grid in " + observation);
	}
}
