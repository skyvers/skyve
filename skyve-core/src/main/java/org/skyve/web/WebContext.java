package org.skyve.web;

import java.io.Serializable;

import org.skyve.domain.Bean;
import org.skyve.domain.messages.MessageSeverity;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Per-conversation server-side context for view rendering and action execution.
 *
 * <p>A {@code WebContext} represents a single conversation — typically one browser tab
 * or popup window — and holds the conversation's current state: the current bean under
 * edit, any pending messages or growls, and the cached bean map indexed by {@code bizId}.
 *
 * <p>Actions that need to display messages, trigger background work, or access the
 * current conversation bean receive a {@code WebContext} via
 * {@link org.skyve.metadata.controller.ServerSideAction#execute(org.skyve.domain.Bean, WebContext)}.
 *
 * <p>Threading: a {@code WebContext} instance is confined to a single HTTP request
 * thread at a time. The framework ensures this via the conversation cache mechanism
 * ({@link #cacheConversation()}). Never share a {@code WebContext} across threads.
 *
 * @see BackgroundTask
 * @see org.skyve.metadata.controller.ServerSideAction
 */
public interface WebContext extends Serializable {
	/**
	 * The name of the web session attribute representing the logged in user.
	 */
	public static final String USER_SESSION_ATTRIBUTE_NAME = "user";

	/**
	 * Returns the unique conversation key that identifies this context in the conversation cache.
	 * The key is stable for the lifetime of the conversation.
	 */
	public @Nonnull String getKey();
	
	/**
	 * Sets the conversation key.
	 *
	 * @param key the unique cache key; must not be {@code null}
	 */
	public void setKey(@Nonnull String key);
	
	/**
	 * Returns the bean with the given {@code bizId} from this conversation's bean map,
	 * or {@code null} if no such bean exists in this conversation.
	 *
	 * @param bizId the {@link org.skyve.domain.Bean#getBizId() bizId} to look up
	 */
	public @Nullable Bean getBean(@Nonnull String bizId);
	
	/**
	 * Return the bean currently under view or edit within this context.
	 * This can change when zooming or other navigation.
	 * Although the current bean can be null within the context's life cycle it is guaranteed to be defined
	 * during the requests.
	 * @return	The current bean for this context.
	 * @throws IllegalStateException	If the current bean is null.
	 */
	public @Nonnull Bean getCurrentBean()
	throws IllegalStateException;
	
	/**
	 * Sets the current bean under view or edit.
	 *
	 * @param currentBean the bean to make current; may be {@code null} during transitions
	 */
	public void setCurrentBean(@Nullable Bean currentBean);
	
	/**
	 * The context key and the current bizId smashed together.
	 * @return
	 */
	public @Nonnull String getWebId();
	
	/**
	 * Returns the action binding name for the current request, or {@code null} if none is set.
	 */
	public @Nullable String getAction();
	
	/**
	 * Sets the action binding name for the current request.
	 *
	 * @param action the action name, or {@code null} to clear
	 */
	public void setAction(@Nullable String action);

	// TODO - implement view push/pop/replace/parent refresh
	// This class should have methods to accomplish the following
	// push a new view - ie popup on client-side, or render on server-side stack
	// pop a view off
	// get an action to be able to refresh its parent (what about refresh the parent's parent)
	// get a view to change its binding?
	// does an edit view needs its list view as a parent?
	// should the state of the views (ie history) be available for server-side interrogation?
	
	/**
	 * Add a message to the current view to be displayed.
	 *
	 * <p>The message is markup: Skyve's PrimeFaces and SmartClient web contexts keep it sanitised with
	 * {@link org.skyve.util.OWASP#sanitiseMessage(String)}, and the clients show its formatting, lists and links.
	 * Escape any value a user typed or that comes from their data, with {@link org.skyve.util.OWASP#escapeHtml(String)}
	 * or a {@code {binding|EscapedHTML}} expression, so that it shows as text.
	 *
	 * @param severity	The message's severity.
	 * @param message	The message's text or i18n key.
	 */
	public void message(@Nonnull MessageSeverity severity, @Nonnull String message);
	
	/**
	 * Add a growl (toast) to the current view to be popped.
	 *
	 * <p>The growl is markup, as for {@link #message(MessageSeverity, String)}: escape any value a user typed or that
	 * comes from their data.
	 *
	 * @param severity	The growl's severity.
	 * @param message	The growl's text or i18n key.
	 */
	public void growl(@Nonnull MessageSeverity severity, @Nonnull String message);
	
	/**
	 * Commit any active persistence transaction, cache this conversation
	 * and begin a new transaction.
	 *
	 * <p>The implementation begins a replacement transaction before returning so
	 * action code can continue using persistence. Work performed after this method
	 * is therefore in a new transaction and cannot roll back the cached checkpoint.
	 */
	public void cacheConversationAndCycleTransaction();
	
	/**
	 * Kick off a new background task backed by this conversation.
	 * This calls {{@link #cacheConversationAndCycleTransaction()} first.
	 * @param taskClass	The class of the task to execute.
	 */
	public <T extends Bean> void background(@Nonnull Class<? extends BackgroundTask<T>> taskClass);
	
	/**
	 * Kick off a new background task backed by this conversation without caching the conversation first.
	 * @param taskClass	The class of the task to execute.
	 * @throws Exception
	 */
	public <T extends Bean> void backgroundWithoutCachingConversation(@Nonnull Class<? extends BackgroundTask<T>> taskClass);
}
