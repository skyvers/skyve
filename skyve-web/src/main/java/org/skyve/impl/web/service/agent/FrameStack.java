package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Objects;
import java.util.Set;

import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.view.ViewGuard.ClientOverrides;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.service.agent.AgentWebContext.Frame;
import org.skyve.impl.web.service.agent.AgentWebContext.FrameKind;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Inverse;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.user.User;
import org.skyve.util.BeanVisitor;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The zoom stack of one call on a conversation, for {@link ConversationEngine}: the frames the agent zoomed into below
 * the record ({@link AgentWebContext#getFrames()}), the current bean and its parent walked from the record through
 * them, pushing and popping, putting a bean that application code returned in place, and leaving a list grid's record
 * opened in the conversation (the check that nothing below is lost, and the re-read of what is below).
 *
 * <p>Threading: thread-confined; one instance per call, with its engine.
 */
final class FrameStack {
	/** What a frame's parent is called when it must be there. */
	static final String FRAME_PARENT = "A zoomed-in frame's parent";

	/** The requesting user. */
	private final @Nonnull User user;
	/** The user's customer. */
	private final @Nonnull CustomerImpl customer;
	/** The conversation, which holds the record and the frames. */
	private final @Nonnull AgentWebContext webContext;
	/** The conversation's persistence, begun for this request and the thread's. */
	private final @Nonnull AbstractPersistence persistence;
	/** Whether reading the conversation below a list grid's record again ended the conversation. */
	private boolean ended;

	/**
	 * Collects the beans a bean's graph reaches, as {@link Bean#hasChanged()} walks it (inverses only where they
	 * cascade), stopping at given beans.
	 */
	private static final class Reached extends BeanVisitor {
		private final @Nonnull Set<Bean> stops;
		private final @Nonnull Set<Bean> beans = Collections.newSetFromMap(new IdentityHashMap<>());

		/**
		 * Creates the visitor.
		 *
		 * @param stops the beans the walk neither collects nor goes through, by identity; must not be {@code null}
		 */
		Reached(@Nonnull Set<Bean> stops) {
			super(true, false);
			this.stops = stops;
		}

		/**
		 * Collects a bean that is not a stop, and goes on into its relations the first time it is reached.
		 *
		 * @return {@code true} to visit the bean's relations
		 */
		@Override
		protected boolean accept(@Nonnull String binding,
									@Nonnull Document document,
									@Nullable Document owningDocument,
									@Nullable Relation owningRelation,
									@Nonnull Bean bean) {
			return cascades(owningRelation) && (! stops.contains(bean)) && beans.add(bean);
		}

		/**
		 * Returns the beans reached.
		 *
		 * @return the beans, by identity; never {@code null}
		 */
		@Nonnull Set<Bean> beans() {
			return beans;
		}
	}

	/**
	 * Decides, as {@link Bean#hasChanged()} does, whether a graph walk goes through a relation: an inverse only when
	 * it cascades.
	 *
	 * @param relation the relation the walk reached a bean by, or {@code null} for the walk's first bean
	 * @return {@code true} to go through it
	 */
	private static boolean cascades(@Nullable Relation relation) {
		return (! (relation instanceof Inverse inverse)) || Boolean.TRUE.equals(inverse.getCascade());
	}

	/**
	 * Decides, as {@link Bean#hasChanged()} does, whether a bean's graph has a changed bean, leaving out beans that
	 * another graph reaches, and their relations.
	 */
	private static final class ChangedOutside extends BeanVisitor {
		private final @Nonnull Set<Bean> excluded;
		private boolean changed;

		/**
		 * Creates the visitor.
		 *
		 * @param excluded the beans left out, by identity; must not be {@code null}
		 */
		ChangedOutside(@Nonnull Set<Bean> excluded) {
			super(true, false);
			this.excluded = excluded;
		}

		/**
		 * Notes a changed bean that is not left out, and goes on into the relations of an unchanged one.
		 *
		 * @return {@code true} to visit the bean's relations
		 */
		@Override
		protected boolean accept(@Nonnull String binding,
									@Nonnull Document document,
									@Nullable Document owningDocument,
									@Nullable Relation owningRelation,
									@Nonnull Bean bean) {
			if ((! cascades(owningRelation)) || excluded.contains(bean)) {
				return false;
			}
			if (bean.isChanged()) {
				changed = true;
				return false;
			}
			return true;
		}

		/**
		 * Indicates whether the graph has a changed bean that is not left out.
		 *
		 * @return {@code true} if it has
		 */
		boolean isChanged() {
			return changed;
		}
	}

	/**
	 * Creates the stack for one call on a conversation.
	 *
	 * @param user the requesting user; must not be {@code null}
	 * @param customer the user's customer; must not be {@code null}
	 * @param webContext the conversation; must not be {@code null}
	 * @param persistence the conversation's persistence, begun; must not be {@code null}
	 */
	FrameStack(@Nonnull User user,
				@Nonnull CustomerImpl customer,
				@Nonnull AgentWebContext webContext,
				@Nonnull AbstractPersistence persistence) {
		this.user = user;
		this.customer = customer;
		this.webContext = webContext;
		this.persistence = persistence;
	}

	/**
	 * Indicates whether reading the conversation below a list grid's record again found that it cannot go on: a record,
	 * row or association below is gone, or the user may no longer read a record below.
	 *
	 * @return {@code true} if the conversation has ended
	 */
	boolean isEnded() {
		return ended;
	}

	/**
	 * Indicates whether nothing is zoomed into: the conversation is at its record.
	 *
	 * @return {@code true} if the stack is empty
	 */
	boolean isEmpty() {
		return webContext.getFrames().isEmpty();
	}

	/**
	 * Returns the frames, outermost first, for the caller to read.
	 *
	 * @return the frames, unmodifiable; never {@code null}
	 */
	@Nonnull List<Frame> frames() {
		return Collections.unmodifiableList(webContext.getFrames());
	}

	/**
	 * Returns the top frame, the one zoomed into last.
	 *
	 * @return the frame; never {@code null}
	 * @throws IndexOutOfBoundsException if nothing is zoomed into
	 */
	@Nonnull Frame top() {
		List<Frame> frames = webContext.getFrames();
		return frames.get(frames.size() - 1);
	}

	/**
	 * Returns what the client-only event actions changed on the current view since its last server answer: the top
	 * frame's record, or the record's (the root's) when nothing is zoomed in.
	 *
	 * @return the record, which the caller changes in place; never {@code null}
	 */
	@Nonnull ClientOverrides overrides() {
		List<Frame> frames = webContext.getFrames();
		int size = frames.size();
		return (size == 0) ? webContext.getClientOverrides() : frames.get(size - 1).overrides();
	}

	/**
	 * Pushes a frame zoomed into from the top frame (or the record).
	 *
	 * @param frame the frame; must not be {@code null}
	 */
	void push(@Nonnull Frame frame) {
		webContext.getFrames().add(frame);
	}

	/**
	 * Pops the top frame, going back to the frame (or the record) below it.
	 *
	 * @throws IndexOutOfBoundsException if nothing is zoomed into
	 */
	void pop() {
		List<Frame> frames = webContext.getFrames();
		frames.remove(frames.size() - 1);
	}

	/**
	 * Pops every frame, going back to the record.
	 */
	void clear() {
		webContext.getFrames().clear();
	}

	/**
	 * Resolves the document of a bean, from the bean itself.
	 *
	 * @param bean the bean; must not be {@code null}
	 * @return the document; never {@code null}
	 */
	private @Nonnull Document document(@Nonnull Bean bean) {
		return customer.getModule(bean.getBizModule()).getDocument(customer, bean.getBizDocument());
	}

	/**
	 * Returns the bean the conversation's operations work on: the top frame's bean, or the record (the conversation's
	 * current bean) when nothing is zoomed in.
	 *
	 * @return the bean; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if a frame's row or association is no longer there, as
	 * 			application code removed it while zoomed in
	 */
	@Nonnull Bean currentBean() {
		Bean result = webContext.getCurrentBean();
		for (Frame frame : webContext.getFrames()) {
			result = frameBean(result, frame);
		}
		return result;
	}

	/**
	 * Returns the beans the conversation shows in a frame: the record, then each frame's bean, in order.
	 *
	 * @return a new list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} as {@link #currentBean()} throws it
	 */
	@Nonnull List<Bean> frameBeans() {
		List<Bean> result = new ArrayList<>();
		Bean bean = webContext.getCurrentBean();
		result.add(bean);
		for (Frame frame : webContext.getFrames()) {
			bean = frameBean(bean, frame);
			result.add(bean);
		}
		return result;
	}

	/**
	 * Returns every bean of the conversation's graph, as {@link Bean#hasChanged()} walks it (inverses only where they
	 * cascade): from the record, and from each list grid's record opened in the conversation.
	 *
	 * @return the beans, by identity; never {@code null}
	 */
	@Nonnull Set<Bean> graph() {
		Reached reached = new Reached(Set.of());
		Bean current = webContext.getCurrentBean();
		reached.visit(document(current), current, customer);
		for (Frame frame : webContext.getFrames()) {
			Bean listed = frame.bean();
			if (listed != null) {
				reached.visit(document(listed), listed, customer);
			}
		}
		return reached.beans();
	}

	/**
	 * Returns the bean of the frame below the top frame, the one the top frame was zoomed into from.
	 *
	 * @return the bean, or {@code null} when nothing is zoomed in
	 */
	@Nullable Bean parentBean() {
		List<Frame> frames = webContext.getFrames();
		int size = frames.size();
		if (size == 0) {
			return null;
		}
		Bean result = webContext.getCurrentBean();
		for (Frame frame : frames.subList(0, size - 1)) {
			result = frameBean(result, frame);
		}
		return result;
	}

	/**
	 * Returns a frame's bean, given the bean of the frame below it.
	 *
	 * @param parent the bean of the frame below; must not be {@code null}
	 * @param frame the frame; must not be {@code null}
	 * @return the frame's bean; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the frame's row or association is no longer there, as
	 * 			application code removed it during the call, which is then rolled back
	 */
	static @Nonnull Bean frameBean(@Nonnull Bean parent, @Nonnull Frame frame) {
		Bean result = frame.bean();
		String binding = frame.binding();
		if (result == null) {
			String row = frame.row();
			result = (row == null) ? (Bean) BindUtil.get(parent, binding) : BindUtil.getElementInCollection(parent, binding, row);
		}
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND,
									"The zoomed-in " + binding + " is no longer there: application code removed it, so nothing was changed");
		}
		return result;
	}

	/**
	 * Puts a bean in the place of the one the operations work on, as application code may replace a bean: the
	 * record, a list grid's frame's bean, a row of the collection below, or the association below.
	 *
	 * @param replacement the bean; must not be {@code null}
	 */
	void replaceCurrentBean(@Nonnull Bean replacement) {
		List<Frame> frames = webContext.getFrames();
		int top = frames.size() - 1;
		if (top < 0) {
			webContext.setCurrentBean(replacement);
			return;
		}
		Bean parent = Objects.requireNonNull(parentBean(), FRAME_PARENT);
		Frame frame = frames.get(top);
		Bean old = frameBean(parent, frame);
		if (old == replacement) {
			return;
		}
		String binding = frame.binding();
		FrameKind kind = frame.kind();
		if (kind == FrameKind.ROW) {
			@SuppressWarnings("unchecked")
			List<Bean> rows = (List<Bean>) Objects.requireNonNull(BindUtil.get(parent, binding), "A zoomed-in row's collection");
			rows.set(rows.indexOf(old), replacement);
		}
		else if (kind != FrameKind.LIST_ROW) {
			BindUtil.setAssociation(parent, binding, replacement);
		}
		frames.set(top, frame.with(replacement));
	}

	/**
	 * Decides whether the conversation is zoomed in below a record: into a data grid's row or an association, not a
	 * list grid's record opened in the conversation, which is a record of its own.
	 *
	 * @return {@code true} if the top frame is a row or an association
	 */
	boolean isZoomed() {
		List<Frame> frames = webContext.getFrames();
		return (! frames.isEmpty()) && (frames.get(frames.size() - 1).kind() != FrameKind.LIST_ROW);
	}

	/**
	 * Refuses an operation of the record itself (save, ok or delete) while zoomed in below it: in a data grid's row or
	 * an association. A list grid's record opened in the conversation is a record of its own, as the browser shows it
	 * in a window of its own.
	 *
	 * @param operation the operation, for the message; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ZOOMED_IN} if the top frame is not a list grid's record
	 */
	void refuseZoomedIn(@Nonnull String operation) {
		if (isZoomed()) {
			throw new AgentRefusal(AgentRefusal.ZOOMED_IN, operation + " works on the record itself: zoom out first");
		}
	}

	/**
	 * Decides whether the conversation has unsaved changes, as SmartClient's {@code _changed} decides for a view
	 * ({@code ViewJSONManipulator}: {@link Bean#hasChanged()} of the conversation's bean): the record, or a list grid's
	 * record opened in the conversation, or anything reachable from either (a row zoomed into is in its record's
	 * graph), changed since it was read or saved.
	 *
	 * @return {@code true} if the conversation has unsaved changes
	 */
	boolean hasUnsavedChanges() {
		if (webContext.getCurrentBean().hasChanged()) {
			return true;
		}
		for (Frame frame : webContext.getFrames()) {
			Bean bean = frame.bean();
			if ((bean != null) && bean.hasChanged()) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Refuses to leave a list grid's record opened in the conversation when reading the conversation below it again
	 * would lose a change: as the conversation below had no unsaved changes when the record was opened
	 * (the engine's {@code openListed}), any change below now was made while the record was open. One the record's own graph reaches
	 * (the same category as the record below's, say) is the record's own, which leaving it discards; its graph stops at
	 * the records below (the record, and each frame's record or row), which a listed record usually references, as its
	 * grid is filtered by the record below. A change it does not reach, made by application code, is not its own, and is
	 * never silently lost.
	 *
	 * @param operation the operation, for the message; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if a record below has a change the list grid's record does
	 * 			not reach
	 */
	void refuseLosingBelow(@Nonnull String operation) {
		List<Frame> frames = webContext.getFrames();
		int top = frames.size() - 1;
		Bean listed = Objects.requireNonNull(frames.get(top).bean(), "A list grid's record");
		Bean root = webContext.getCurrentBean();
		Set<Bean> stops = Collections.newSetFromMap(new IdentityHashMap<>());
		stops.add(root);
		List<Bean> below = new ArrayList<>(top + 1);
		below.add(root);
		Bean frameBean = root;
		for (Frame frame : frames.subList(0, top)) {
			frameBean = frameBean(frameBean, frame);
			stops.add(frameBean);
			if (frame.bean() != null) {
				below.add(frameBean);
			}
		}
		// a record opened from itself is its own
		stops.remove(listed);
		Reached reached = new Reached(stops);
		Document listedDocument = document(listed);
		reached.visit(listedDocument, listed, customer);
		for (Bean bean : below) {
			ChangedOutside outside = new ChangedOutside(reached.beans());
			outside.visit(document(bean), bean, customer);
			if (outside.isChanged()) {
				String alias = listedDocument.getLocalisedSingularAlias();
				throw new AgentRefusal(AgentRefusal.UNSUPPORTED,
										operation + " would lose changes below this " + alias + " that are not its own, so nothing was changed: " +
											AgentToolNames.OK + " saves them with it");
			}
		}
	}

	/**
	 * Reads the conversation below a list grid's record left by a cancel or delete again from the database, after the
	 * conversation's session was cleared as the browsers clear it for a delete, so that nothing the record changed or
	 * reached stays in the session for a later save of the record below to write: the record and each list grid's
	 * record below, as {@link #refuseLosingBelow} found them without unsaved changes; the rows and associations zoomed
	 * into below are found again in them. A record never saved is kept as it is: none of it was in the session.
	 *
	 * <p>Side effects: each record's bizlet {@code postLoad} runs again, as for any read.
	 *
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if a record, row or association below is no longer there,
	 * 			or {@value AgentRefusal#SECURITY} if the user may no longer read a record below, either ending the
	 * 			conversation
	 */
	void rereadBelow() {
		Bean root = webContext.getCurrentBean();
		if (root.isPersisted()) {
			webContext.setCurrentBean(reread(root));
		}
		List<Frame> frames = webContext.getFrames();
		for (int i = 0, l = frames.size(); i < l; i++) {
			Frame frame = frames.get(i);
			Bean bean = frame.bean();
			if ((bean != null) && bean.isPersisted()) {
				frames.set(i, frame.with(reread(bean)));
			}
		}
		try {
			currentBean();
		}
		catch (AgentRefusal e) {
			ended = true;
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "The record below is no longer as it was, so the conversation has ended: " + e.getMessage());
		}
	}

	/**
	 * Reads a record of the conversation again from the database.
	 *
	 * @param bean the record; must not be {@code null}
	 * @return the record as stored; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if it is no longer there, or
	 * 			{@value AgentRefusal#SECURITY} if the user can no longer read it, either ending the conversation
	 */
	private @Nonnull Bean reread(@Nonnull Bean bean) {
		Document document = document(bean);
		PersistentBean result = persistence.retrieve(document, bean.getBizId());
		if (result == null) {
			ended = true;
			throw new AgentRefusal(AgentRefusal.NOT_FOUND,
									"The " + document.getLocalisedSingularAlias() + " below is no longer there, so the conversation has ended and nothing was changed");
		}
		if (! user.canReadBean(result.getBizId(),
								result.getBizModule(),
								result.getBizDocument(),
								result.getBizCustomer(),
								result.getBizDataGroupId(),
								result.getBizUserId())) {
			ended = true;
			throw new AgentRefusal(AgentRefusal.SECURITY,
									"You may no longer read the " + document.getLocalisedSingularAlias() + " below, so the conversation has ended and nothing was changed");
		}
		return result;
	}
}
