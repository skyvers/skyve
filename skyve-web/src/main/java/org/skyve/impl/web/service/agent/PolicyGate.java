package org.skyve.impl.web.service.agent;

import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.domain.Bean;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.task.AgentViewWidgets;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View;
import org.skyve.util.OWASP;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The agent policy of the actions one call on a conversation reaches, and the hold of the call for the person's own
 * confirmation, for {@link ConversationEngine}: an action tagged {@code never} ({@link ServerSideAction#getAgentPolicy()})
 * is refused wherever it is reached; a handler list is checked whole before any of it runs (what the engine cannot run,
 * {@code never}, the user's right to run each action, then the runs of actions tagged {@code human}); each action is
 * checked again as it runs; and a delete, or an action tagged {@code human} that would run more times than the person
 * confirmed for the call, holds the call ({@link #getHold()}), with the question the person is asked and the record it
 * names.
 *
 * <p>Threading: thread-confined; one instance per call, with its engine.
 */
final class PolicyGate {
	/**
	 * The view action property whose value (an i18n key, or text) is the person's question for the action when an
	 * agent's call is held for them, in place of the action's {@code confirm} text: it may name what the action will do
	 * to the record with {@code {binding}} parts, formatted against the record as it is when the person confirms. The
	 * browsers never show it, so their {@code confirm} text stays free of bindings, which they do not format.
	 */
	static final String AGENT_CONFIRM_PROPERTY = "agentConfirm";

	/** How long the person has to confirm a held call (a delete, or a call that reaches an action tagged human). */
	static final long CONFIRMATION_MILLIS = 5L * 60L * 1000L;

	/** What a server event action's class must be, for a failure. */
	static final String EVENT_ACTION_CLASS = "The event's action class";

	/** The requesting user. */
	private final @Nonnull User user;
	/** The user's customer. */
	private final @Nonnull CustomerImpl customer;

	/**
	 * What the person confirmed for this call: how many times it may run each action tagged {@code human},
	 * by its key ({@link #operationKey}), and {@value ConversationEngine#DELETE_ACTION} once, without asking again.
	 */
	private final @Nonnull Map<String, Integer> confirmedRuns;

	/** How many times this call has run each action tagged {@code human}, by its key. */
	private final @Nonnull Map<String, Integer> humanRuns = new HashMap<>();

	/** What the call holds for the person's confirmation, or {@code null} if it holds nothing. */
	private @Nullable Hold hold;

	/**
	 * What a call holds for the person's confirmation: the operations, and what the person is asked.
	 *
	 * @param operations how many times the call runs each action tagged {@code human} it reached, by its
	 * 			key ({@link #operationKey}), or {@value ConversationEngine#DELETE_ACTION} once, with those the person confirmed already;
	 * 			never {@code null} or empty
	 * @param message what the person is asked, naming the operations, in plain text; never {@code null}
	 * @param title a short plain-text title of the record the operation is on; never {@code null}
	 */
	record Hold(@Nonnull Map<String, Integer> operations, @Nonnull String message, @Nonnull String title) {}

	/**
	 * An action tagged {@code human} that a call reaches, as the person is asked about it.
	 *
	 * @param action the view's action, whose label and confirmation text the person is shown; never {@code null}
	 * @param runs how many times the call runs it in all
	 */
	record Held(@Nonnull Action action, int runs) {}

	/**
	 * Creates the gate for one call on a conversation.
	 *
	 * @param user the requesting user; must not be {@code null}
	 * @param customer the user's customer; must not be {@code null}
	 * @param confirmedRuns what the person confirmed for this call (how many times each held operation may run, by its
	 * 			key), empty for a call they were not asked about; must not be {@code null}
	 */
	PolicyGate(@Nonnull User user, @Nonnull CustomerImpl customer, @Nonnull Map<String, Integer> confirmedRuns) {
		this.user = user;
		this.customer = customer;
		this.confirmedRuns = confirmedRuns;
	}

	/**
	 * Returns what the call holds for the person's confirmation, once it was refused
	 * {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED}.
	 *
	 * @return the hold, or {@code null} if the call holds nothing
	 */
	@Nullable Hold getHold() {
		return hold;
	}

	/**
	 * Holds a delete for the person's confirmation unless they confirmed it for this call ({@link #hold}).
	 *
	 * @param message what the person is asked, the view's confirmation text of the delete, in plain text; must not be
	 * 			{@code null}
	 * @param document the record's document; must not be {@code null}
	 * @param subject the record's stored copy, which is what is deleted and what the title names; must not be
	 * 			{@code null}
	 * @throws AgentRefusal {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} with the hold set, if the person has not
	 * 			confirmed the delete
	 */
	void holdDelete(@Nonnull String message, @Nonnull Document document, @Nonnull Bean subject) {
		if (! confirmedRuns.containsKey(ConversationEngine.DELETE_ACTION)) {
			throw hold(Map.of(ConversationEngine.DELETE_ACTION, Integer.valueOf(1)), message, document, subject,
						"The person must confirm this delete: ask them to delete it in Skyve");
		}
	}

	/**
	 * Holds the call for the person's confirmation: sets the hold, for the caller to keep as a pending confirmation,
	 * single use and good for {@link #CONFIRMATION_MILLIS} milliseconds, on the conversation as it was before the call;
	 * titled from the record the operation is on (its business key, if an agent may see what it reads): for a delete
	 * its stored copy, which is what is deleted; for an action the bean it runs on, with a set's own values set
	 * (the engine's {@code checkSetHandlers}), as the replayed call will have changed it, so that what the person is asked to
	 * confirm is what would change.
	 *
	 * @param operations the operations to confirm, by key, each with how many times the call runs it; must not be
	 * 			{@code null} or empty
	 * @param message what the person is asked, naming the operations, in plain text; must not be {@code null}
	 * @param document the record's document; must not be {@code null}
	 * @param subject the record the title names; must not be {@code null}
	 * @param refusal what the agent is told, in plain text; must not be {@code null}
	 * @return the {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} refusal to throw; never {@code null}
	 */
	private @Nonnull AgentRefusal hold(@Nonnull Map<String, Integer> operations,
										@Nonnull String message,
										@Nonnull Document document,
										@Nonnull Bean subject,
										@Nonnull String refusal) {
		String title = title(document, subject);
		Map<String, Integer> all = new LinkedHashMap<>(confirmedRuns);
		for (Map.Entry<String, Integer> operation : operations.entrySet()) {
			String key = operation.getKey();
			Integer runs = operation.getValue();
			Integer confirmed = all.get(key);
			if ((confirmed == null) || (confirmed.intValue() < runs.intValue())) {
				all.put(key, runs);
			}
		}
		hold = new Hold(all, message, title);
		return new AgentRefusal(AgentRefusal.HUMAN_CONFIRMATION_REQUIRED, refusal);
	}

	/**
	 * Returns a short plain-text title of a record for the person or the agent's client: the document's singular
	 * alias, then its business key if an agent may see what the key reads.
	 *
	 * @param document the record's document; must not be {@code null}
	 * @param subject the record; must not be {@code null}
	 * @return the title; never {@code null}
	 */
	@Nonnull String title(@Nonnull Document document, @Nonnull Bean subject) {
		String alias = document.getLocalisedSingularAlias();
		// a bizKey that reads what an agent may not see is left out: the title goes to the agent's client
		String bizKey = AgentDiscovery.isBizKeyDescribed(customer, document) ? subject.getBizKey() : null;
		return (bizKey == null) ? alias : alias + ": " + OWASP.messageText(bizKey);
	}

	/**
	 * Checks a handler list before any of it runs: refuses what the engine cannot run ({@link #refuseUnrunnable}), an
	 * action tagged {@code never} ({@value AgentRefusal#NOT_FOR_AGENTS}), and an action the user may not
	 * run, all across the whole list first; then holds the call for the person when the list runs an action tagged
	 * {@code human} more times than the person confirmed for this call, counting the runs the call has made already,
	 * titled with the record the handlers run on. An action tagged {@code allow} runs as in a browser: the widget's
	 * event is what fires it.
	 *
	 * @param binding the widget's binding; must not be {@code null}
	 * @param document the document of the bean the handlers run against; must not be {@code null}
	 * @param bean the bean the handlers run against: the view's, below the frame being left on a zoom out or a zoomed-in
	 * 			remove; must not be {@code null}
	 * @param view the view whose widget's handlers hold the event actions; must not be {@code null}
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED}, {@value AgentRefusal#NOT_FOR_AGENTS}, or
	 * 			{@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} with the hold set
	 * @throws SecurityException if the user may not run an action of the list
	 */
	void checkHandlers(@Nonnull String binding,
								@Nonnull Document document,
								@Nonnull Bean bean,
								@Nonnull View view,
								@Nonnull List<EventAction> actions) {
		Map<String, Held> human = new LinkedHashMap<>();
		refuseHandlers(binding, document, view, actions, human);
		holdUnconfirmed(document, bean, human);
	}

	/**
	 * Refuses a handler list that runs what the engine cannot run, an action tagged {@code never}, or an
	 * action the user may not run, and counts the runs of each action tagged {@code human} in it.
	 *
	 * @param binding the widget's binding; must not be {@code null}
	 * @param document the document of the bean the handlers run against; must not be {@code null}
	 * @param view the view whose widget's handlers hold the event actions; must not be {@code null}
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @param human the actions tagged human by key, each with how many times the lists counted so far run it, which
	 * 			this adds to; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} or {@value AgentRefusal#NOT_FOR_AGENTS}
	 * @throws SecurityException if the user may not run an action of the list
	 */
	void refuseHandlers(@Nonnull String binding,
								@Nonnull Document document,
								@Nonnull View view,
								@Nonnull List<EventAction> actions,
								@Nonnull Map<String, Held> human) {
		refuseUnrunnable(binding, view, actions);
		for (EventAction action : actions) {
			if (action instanceof ServerSideActionEventAction server) {
				Action viewAction = viewAction(view, server);
				String className = Objects.requireNonNull(viewAction.getResourceName(), EVENT_ACTION_CLASS);
				AgentPolicy policy = policy(document, className);
				refuseNever(policy, className);
				// as runAction would refuse it, so that the person is never asked about an action the user cannot run
				if (! user.canExecuteAction(document, className)) {
					throw new SecurityException(className, user.getName());
				}
				if (policy == AgentPolicy.human) {
					String key = operationKey(document, className);
					Held counted = human.get(key);
					human.put(key, (counted == null) ? new Held(viewAction, 1) : new Held(counted.action(), counted.runs() + 1));
				}
			}
		}
	}

	/**
	 * Holds the call for the person when it is about to run actions tagged {@code human} more times than
	 * the person confirmed: the runs counted, after those the call has made already.
	 *
	 * @param document the document of the record the actions run on; must not be {@code null}
	 * @param bean the record the actions run on; must not be {@code null}
	 * @param human the actions tagged human about to run by key, each with how many times; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} with the hold set, naming every action
	 * 			with how many times the call runs it in all
	 */
	private void holdUnconfirmed(@Nonnull Document document, @Nonnull Bean bean, @Nonnull Map<String, Held> human) {
		Map<String, Held> unconfirmed = unconfirmed(human);
		if (unconfirmed != null) {
			throw holdActions(document, bean, unconfirmed);
		}
	}

	/**
	 * Decides whether actions tagged {@code human} about to run would run more times than the person
	 * confirmed, counting the runs the call has made already.
	 *
	 * @param human the actions tagged human about to run by key, each with how many times; must not be {@code null}
	 * @return every action by key with how many times the call runs it in all, if one would run unconfirmed; else
	 * 			{@code null}
	 */
	@Nullable Map<String, Held> unconfirmed(@Nonnull Map<String, Held> human) {
		boolean result = false;
		Map<String, Held> all = new LinkedHashMap<>();
		for (Map.Entry<String, Held> entry : human.entrySet()) {
			String key = entry.getKey();
			Held held = entry.getValue();
			int runs = ranAlready(key) + held.runs();
			result = result || (runs > confirmedRuns.getOrDefault(key, Integer.valueOf(0)).intValue());
			all.put(key, new Held(held.action(), runs));
		}
		return result ? all : null;
	}

	/**
	 * Returns how many times this call has run an action tagged {@code human}.
	 *
	 * @param key the action's key ({@link #operationKey}); must not be {@code null}
	 * @return the runs; 0 for none
	 */
	private int ranAlready(@Nonnull String key) {
		return humanRuns.getOrDefault(key, Integer.valueOf(0)).intValue();
	}

	/**
	 * Returns the key the person's confirmation names an action by: its module, document and class, so that an action
	 * of the same class name on another document is another operation.
	 *
	 * @param document the document the action is on; must not be {@code null}
	 * @param className the action's class (resource) name; must not be {@code null}
	 * @return {@code <module>.<document>.<class>}; never {@code null}
	 */
	private static @Nonnull String operationKey(@Nonnull Document document, @Nonnull String className) {
		return document.getOwningModuleName() + '.' + document.getName() + '.' + className;
	}

	/**
	 * Returns the view's action that a {@code server} event action names.
	 *
	 * @param view the view the handler is in; must not be {@code null}
	 * @param server the event action; must not be {@code null}
	 * @return the action; never {@code null}
	 */
	static @Nonnull Action viewAction(@Nonnull View view, @Nonnull ServerSideActionEventAction server) {
		// the view validator requires an event's action to be declared in the view the handler is in
		return Objects.requireNonNull(view.getAction(server.getActionName()), "The event's view action");
	}

	/**
	 * Returns an action's {@link ServerSideAction#getAgentPolicy() agent policy}, read from the action the customer
	 * resolves, Java or metadata.
	 *
	 * @param document the document the action is on; must not be {@code null}
	 * @param className the action's class (resource) name; must not be {@code null}
	 * @return the policy; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the class is not a server-side action of the document:
	 * 			a policy that cannot be read is never taken as {@code allow}
	 */
	@Nonnull AgentPolicy policy(@Nonnull Document document, @Nonnull String className) {
		return serverSideAction(document, className).getAgentPolicy();
	}

	/**
	 * Returns a document's server-side action by its class name.
	 *
	 * @param document the document the action is on; must not be {@code null}
	 * @param className the action's class (resource) name; must not be {@code null}
	 * @return the action; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the class is not a server-side action of the document
	 */
	@Nonnull ServerSideAction<Bean> serverSideAction(@Nonnull Document document, @Nonnull String className) {
		try {
			return document.getServerSideAction(customer, className, true);
		}
		catch (@SuppressWarnings("unused") MetaDataException | ClassCastException e) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, className + " is not a server-side action");
		}
	}

	/**
	 * Checks an action as it is about to run: refuses one tagged {@code never}, and for one tagged
	 * {@code human}, counts the run, holding the call for the person when it is one more than they confirmed.
	 *
	 * @param document the document of the bean the action runs on; must not be {@code null}
	 * @param bean the bean the action runs on; must not be {@code null}
	 * @param className the action's class name; must not be {@code null}
	 * @param viewAction the view's action, for the person's question; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOR_AGENTS}, or {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED}
	 * 			with the hold set
	 */
	void checkPolicy(@Nonnull Document document, @Nonnull Bean bean, @Nonnull String className, @Nonnull Action viewAction) {
		AgentPolicy policy = policy(document, className);
		refuseNever(policy, className);
		if (policy == AgentPolicy.human) {
			countRun(document, bean, className, viewAction);
		}
	}

	/**
	 * Counts a run of an action tagged {@code human} that is about to run, holding the call for the
	 * person when the run is one more than they confirmed for it.
	 *
	 * @param document the document of the bean the action runs on; must not be {@code null}
	 * @param bean the bean the action runs on; must not be {@code null}
	 * @param className the action's class name; must not be {@code null}
	 * @param viewAction the view's action, for the person's question; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} with the hold set
	 */
	void countRun(@Nonnull Document document, @Nonnull Bean bean, @Nonnull String className, @Nonnull Action viewAction) {
		String key = operationKey(document, className);
		int runs = ranAlready(key) + 1;
		if (runs > confirmedRuns.getOrDefault(key, Integer.valueOf(0)).intValue()) {
			throw holdActions(document, bean, Map.of(key, new Held(viewAction, runs)));
		}
		humanRuns.put(key, Integer.valueOf(runs));
	}

	/**
	 * Refuses an action tagged {@code never}.
	 *
	 * @param policy the action's policy; must not be {@code null}
	 * @param className the action's class name; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOR_AGENTS} if the policy is {@code never}
	 */
	static void refuseNever(@Nonnull AgentPolicy policy, @Nonnull String className) {
		if (policy == AgentPolicy.never) {
			throw new AgentRefusal(AgentRefusal.NOT_FOR_AGENTS, className + " is not for agents: only a person can run it in Skyve");
		}
	}

	/**
	 * Returns the first action tagged {@code never} that a handler list runs.
	 *
	 * @param document the document of the bean the handlers run against; must not be {@code null}
	 * @param view the view whose widget's handlers hold the event actions; must not be {@code null}
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @return the action's class name, or {@code null} if the list runs none
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if an action's class is not a server-side action
	 */
	@Nullable String neverAction(@Nonnull Document document, @Nonnull View view, @Nonnull List<EventAction> actions) {
		for (EventAction action : actions) {
			if (action instanceof ServerSideActionEventAction server) {
				String className = viewAction(view, server).getResourceName();
				if ((className != null) && (policy(document, className) == AgentPolicy.never)) {
					return className;
				}
			}
		}
		return null;
	}

	/**
	 * Refuses to open a frame the agent could not leave: one whose zoom out runs an action tagged
	 * {@code never} in the handlers of the view it is opened from, as {@code zoomOut} would then always
	 * be refused, and {@code cancel} would end the whole conversation.
	 *
	 * @param source the grid's name or the lookup's binding, for the message; must not be {@code null}
	 * @param document the document of the view the frame is opened from; must not be {@code null}
	 * @param view the view the frame is opened from; must not be {@code null}
	 * @param exitActions the event actions zooming out of the frame runs on that view; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOR_AGENTS} naming the action
	 */
	void refuseStranding(@Nonnull String source, @Nonnull Document document, @Nonnull View view, @Nonnull List<EventAction> exitActions) {
		String never = neverAction(document, view, exitActions);
		if (never != null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOR_AGENTS,
									source + " is not for agents to zoom into: zooming out runs " + never + ", which only a person can run in Skyve");
		}
	}

	/**
	 * Holds the call for the person's confirmation of actions tagged {@code human}: asks them to run the
	 * actions, by their labels, each with how many times the call runs it when more than once, with their questions
	 * ({@link #question}), on the record the call works on, as it is when they run (for a set, with its own values set).
	 *
	 * @param document the document of the record the actions run on; must not be {@code null}
	 * @param bean the record the actions run on, which titles the question; must not be {@code null}
	 * @param actions the actions by key, in order, each with how many times the call runs it in all; must not be
	 * 			{@code null} or empty
	 * @return the {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} refusal to throw; never {@code null}
	 */
	@Nonnull AgentRefusal holdActions(@Nonnull Document document, @Nonnull Bean bean, @Nonnull Map<String, Held> actions) {
		StringBuilder labels = new StringBuilder(64);
		StringBuilder texts = new StringBuilder(128);
		Map<String, Integer> operations = new LinkedHashMap<>();
		for (Map.Entry<String, Held> entry : actions.entrySet()) {
			Held held = entry.getValue();
			Action action = held.action();
			int runs = held.runs();
			operations.put(entry.getKey(), Integer.valueOf(runs));
			String displayName = action.getLocalisedDisplayName();
			if (! labels.isEmpty()) {
				labels.append(", ");
			}
			labels.append(OWASP.messageText((displayName == null) ? String.valueOf(action.getResourceName()) : displayName));
			if (runs > 1) {
				labels.append(" (").append(runs).append(" times)");
			}
			String question = question(document, bean, action);
			if (question != null) {
				texts.append(' ').append(question);
			}
		}
		return hold(operations,
					"Run " + labels + '?' + texts,
					document,
					bean,
					"The person must confirm " + labels + ": ask them, or ask them to run it in Skyve");
	}

	/**
	 * Refuses, before anything runs, a set whose handlers hold event actions the engine cannot run: one that moves a
	 * file or runs a report ({@link #transferKind}), and server actions that name another built-in action (such as Save
	 * or Delete), which the browser runs by name and the engine does not. Client-only event actions ({@code setDisabled},
	 * {@code setInvisible}, {@code toggleDisabled}, {@code toggleVisibility}) run: the engine applies them as SmartClient
	 * does ({@code ConversationEngine.runHandlers}).
	 *
	 * @param binding the binding whose handlers hold the event actions; must not be {@code null}
	 * @param view the view whose widget's handlers hold the event actions; must not be {@code null}
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} naming the first action that moves a file or runs a
	 * 			report, and its kind, if there is one; else naming the built-in actions, if there are any
	 */
	static void refuseUnrunnable(@Nonnull String binding, @Nonnull View view, @Nonnull List<EventAction> actions) {
		Set<String> implicit = new LinkedHashSet<>();
		for (EventAction action : actions) {
			if (action instanceof ServerSideActionEventAction server) {
				String actionName = server.getActionName();
				Action viewAction = viewAction(view, server);
				String kind = transferKind(viewAction);
				if (kind != null) {
					throw transferRefusal(binding + "'s event action " + actionName, kind);
				}
				if (viewAction.getResourceName() == null) {
					implicit.add(actionName);
				}
			}
		}
		if (! implicit.isEmpty()) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " has event actions that run built-in actions: " + implicit);
		}
	}

	/**
	 * Names the kind of a view action that moves a file or runs a report, which agents cannot run yet: a download,
	 * upload, BizPort export or import, report or print action, by the validator's rule
	 * ({@link AgentViewWidgets#transferKind}).
	 *
	 * @param action the view action; must not be {@code null}
	 * @return the kind, as a refusal names it, or {@code null} for any other action
	 */
	static @Nullable String transferKind(@Nonnull Action action) {
		return AgentViewWidgets.transferKind(action.getImplicitName());
	}

	/**
	 * Builds the refusal of an action that moves a file or runs a report, naming its kind and saying that nothing ran.
	 *
	 * @param what the action, as the agent asked for it or as a handler names it; must not be {@code null}
	 * @param kind the action's kind ({@link #transferKind}); must not be {@code null}
	 * @return the {@value AgentRefusal#UNSUPPORTED} refusal to throw; never {@code null}
	 */
	static @Nonnull AgentRefusal transferRefusal(@Nonnull String what, @Nonnull String kind) {
		String article = (kind.charAt(0) == 'u') ? " is an " : " is a ";
		return new AgentRefusal(AgentRefusal.UNSUPPORTED,
								what + article + kind + " action, which agents cannot run yet: nothing ran");
	}

	/**
	 * Returns the person's question for a held action, as plain text: its {@value #AGENT_CONFIRM_PROPERTY} property,
	 * localised and formatted against the record, when every part in braces reads only what an agent may see
	 * ({@link AgentDiscovery#isExpressionDescribed}, as the record's title), so that the question never shows the
	 * person's agent client a {@code secret} or view-only value; otherwise its confirmation text
	 * ({@link #confirmation}). A value formatted into the question is data: the question is sanitised to plain text.
	 *
	 * @param document the record's document; must not be {@code null}
	 * @param bean the record, as it is when the person runs the action; must not be {@code null}
	 * @param action the held action; must not be {@code null}
	 * @return the question, or {@code null} when the action has neither
	 */
	@Nullable String question(@Nonnull Document document, @Nonnull Bean bean, @Nonnull Action action) {
		String template = action.getProperties().get(AGENT_CONFIRM_PROPERTY);
		if (template != null) {
			String localised = Util.nullSafeI18n(template);
			if (AgentDiscovery.isExpressionDescribed(customer, document, localised)) {
				return OWASP.messageText(BindUtil.formatMessage(localised, bean));
			}
		}
		return confirmation(action);
	}

	/**
	 * Returns an action's confirmation text, localised, as plain text.
	 *
	 * @param action the action, or {@code null} for none
	 * @return the text, or {@code null} when the action asks for no confirmation
	 */
	static @Nullable String confirmation(@Nullable Action action) {
		String text = (action == null) ? null : action.getLocalisedConfirmationText();
		return (text == null) ? null : OWASP.messageText(text);
	}
}
