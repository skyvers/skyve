package org.skyve.metadata.user;

import java.util.Locale;
import java.util.Map;
import java.util.Set;

import org.skyve.metadata.NamedMetaData;
import org.skyve.metadata.controller.Observer;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.ModuleDocument;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Represents an authenticated Skyve user within a customer (tenant) context.
 *
 * <p>A {@code User} is the central security principal in Skyve. It carries identity
 * information (id, name, contact), tenancy context (customer, data group), locale
 * preferences, and role membership. The security layer consults the user to determine
 * what documents, beans, actions, and resources the current principal may access.
 *
 * <p>Permission tests are split into two categories:
 * <ul>
 *   <li><strong>Document-level:</strong> {@link #canAccessDocument}, {@link #canCreateDocument},
 *       {@link #canReadDocument}, {@link #canUpdateDocument}, {@link #canDeleteDocument},
 *       {@link #canExecuteAction} — determined by the role-based
 *       {@link DocumentPermission}s assigned to the user.</li>
 *   <li><strong>Bean-level:</strong> {@link #canReadBean} — additionally considers the
 *       data-group and user-ownership scope when the permission scope is narrower than
 *       {@link DocumentPermissionScope#customer}.</li>
 * </ul>
 *
 * <p>Thread-confined: a {@code User} instance is bound to the web session and must
 * not be shared across threads without external synchronisation.
 *
 * @see DocumentPermission
 * @see DocumentPermissionScope
 * @see Role
 * @see UserAccess
 */
public interface User extends NamedMetaData {
	/**
	 * Returns the unique identifier for this user, typically the database primary key.
	 *
	 * @return the user id; never {@code null}
	 */
	@Nonnull String getId();
	void setId(@Nonnull String id);
	
	/**
	 * Get the session ID of the session this user is in.
	 * This can be used for customising per user session in tandem with an {#{@link Observer}.
	 * It is used by the session scoped meta-data implementation as a key.
	 * @return	The session ID.
	 */
	@Nullable String getSessionId();
	
	/**
	 * Returns the language tag (BCP 47) configured for this user, or {@code null} if
	 * no explicit per-user language is set.
	 *
	 * <p>Used by {@link #getLocale()} as the first preference in locale resolution.
	 *
	 * @return the user's language tag, or {@code null}
	 */
	@Nullable String getLanguageTag();
	
	/**
	 * Determine the user's locale in the following way.
	 * If user's language tag is set, use this.
	 * If the customer's language tag is set, use this.
	 * Otherwise, use the locale of the browser.
	 * 
	 * @return	The appropriate locale.
	 */
	@Nullable Locale getLocale();
	
	/**
	 * @return	The hashed password value as stored in the data store.
	 */
	@Nullable String getPasswordHash();

	/**
	 * Does the password need to be changed before accessing the system.
	 * 
	 * @return <code>true</code> if a change of password is required, 
	 * 			otherwise <code>false</code>.
	 */
	boolean isPasswordChangeRequired();
	
	/**
	 * Returns the unique identifier of the contact record associated with this user,
	 * or {@code null} if no contact is linked.
	 *
	 * @return the contact bean id, or {@code null}
	 */
	@Nullable String getContactId();
	
	/**
	 * Returns the display name of the contact linked to this user.
	 *
	 * @return the contact name, or {@code null} if no contact is linked
	 */
	@Nullable String getContactName();
	
	/**
	 * Returns the content repository ID of the user's contact avatar image,
	 * or {@code null} if no image has been uploaded.
	 *
	 * @return the content id of the avatar image, or {@code null}
	 */
	@Nullable String getContactImageId();
	
	/**
	 * Returns the URL for a thumbnail of the user's contact image at the given dimensions.
	 *
	 * <p>The URL targets the Skyve resource servlet and includes the width and height
	 * as parameters. Returns {@code null} if no contact image is set.
	 *
	 * @param width   the desired thumbnail width in pixels
	 * @param height  the desired thumbnail height in pixels
	 * @return the thumbnail URL, or {@code null}
	 */
	@Nullable String getContactImageUrl(int width, int height);
	
	/**
	 * Returns a 2 Upper Case initials for the contact name if possible.
	 * @return	Avatar Initials
	 */
	@Nonnull String getContactAvatarInitials();

	/**
	 * Returns the resolved {@link Customer} for this user.
	 *
	 * <p>The customer provides access to modules, document metadata overrides, and
	 * tenant-specific configuration.
	 *
	 * @return the user's customer; never {@code null}
	 */
	@Nonnull Customer getCustomer();
	
	@Nullable String getCustomerName();
	void setCustomerName(@Nullable String customerName);
	
	/**
	 * Returns the data group identifier scoping this user's data access, or {@code null}
	 * for users not assigned to a data group.
	 *
	 * <p>When a data group is set, document permissions with
	 * {@link DocumentPermissionScope#dataGroup} scope restrict the user to instances
	 * owned by the same group.
	 *
	 * @return the data group id, or {@code null} if not applicable
	 */
	@Nullable String getDataGroupId();
	void setDataGroupId(@Nullable String dataGroupId);
	
	/**
	 * Returns the name of the module that is the default landing page for this user.
	 *
	 * @return the home module name; may be {@code null}
	 */
	@Nullable String getHomeModuleName();

	/**
	 * Returns the admin user's legacy ID, the identifier this user had in the system
	 * their record was imported from.
	 *
	 * <p>The value is loaded with the user at login, as the roles are, and held for the
	 * life of the session. A change to the admin user's legacy ID applies from the
	 * user's next login.
	 *
	 * @return the legacy ID, or {@code null} if the user has none
	 * @since 10.0
	 */
	@Nullable String getLegacyId();

	/**
	 * Returns the names of all modules accessible to this user based on their role
	 * assignments.
	 *
	 * @return a non-{@code null} set of accessible module names
	 */
	@Nonnull Set<String> getAccessibleModuleNames();

	/**
	 * Returns {@code true} if this user has been assigned the specified role.
	 * <p/>
	 * This is the primitive form that the typed overloads delegate to. Use it for dynamic domains,
	 * roles added by customer overrides and role names held as data. For a role known when the
	 * application is built, {@link #isInRole(ModuleRole)} with a generated per-module role enum
	 * (e.g. {@code user.isInRole(AdminRole.AUDIT_MANAGER)}) checks the reference at compile time.
	 *
	 * @param moduleName  the module that declares the role; must not be {@code null}
	 * @param roleName    the role name within the module; must not be {@code null}
	 * @return {@code true} if the user holds the role
	 */
	boolean isInRole(@Nonnull String moduleName, @Nonnull String roleName);

	/**
	 * Returns {@code true} if this user has been assigned the specified role.
	 * Convenience overload for a role resolved from module metadata -
	 * e.g. {@code user.isInRole(module.getRole("AuditManager"))}.
	 *
	 * @param role  the role, resolved from its owning module's metadata; must not be {@code null}
	 * @return {@code true} if the user holds the role
	 */
	default boolean isInRole(@Nonnull Role role) {
		return isInRole(role.getOwningModule().getName(), role.getName());
	}

	/**
	 * Returns {@code true} if this user has been assigned the specified role.
	 * Convenience overload for the generated per-module role enums -
	 * e.g. {@code user.isInRole(AdminRole.AUDIT_MANAGER)}.
	 *
	 * @param role  the compile-time role reference; must not be {@code null}
	 * @return {@code true} if the user holds the role
	 */
	default boolean isInRole(@Nonnull ModuleRole role) {
		return isInRole(role.moduleName(), role.roleName());
	}

	/**
	 * Returns the effective {@link DocumentPermissionScope} for the user on the given
	 * document, computed as the union of all assigned role permissions.
	 *
	 * @param moduleName    the module that owns the document; must not be {@code null}
	 * @param documentName  the document name; must not be {@code null}
	 * @return the effective scope; {@link DocumentPermissionScope#none} if no roles grant access
	 */
	@Nonnull DocumentPermissionScope getScope(@Nonnull String moduleName, @Nonnull String documentName);

	/**
	 * Returns the effective {@link DocumentPermissionScope} for the user on the given
	 * document; a typed shortcut for {@link #getScope(String, String)}.
	 *
	 * @param document  the compile-time document reference; must not be {@code null}
	 * @return the effective scope; {@link DocumentPermissionScope#none} if no roles grant access
	 */
	default @Nonnull DocumentPermissionScope getScope(@Nonnull ModuleDocument document) {
		return getScope(document.moduleName(), document.documentName());
	}
	
	/**
	 * Returns {@code true} if this user can read the given bean, considering both the
	 * document-level permission scope and the bean's ownership attributes.
	 *
	 * <p>This check is performed on in-memory beans before any data-store operation.
	 * The ownership attributes ({@code bizCustomer}, {@code bizDataGroupId},
	 * {@code bizUserId}) are used to enforce {@link DocumentPermissionScope#dataGroup}
	 * and {@link DocumentPermissionScope#user} restrictions without reloading the bean.
	 *
	 * @param beanBizId           the bean's primary key
	 * @param beanBizModule       the module that owns the bean's document
	 * @param beanBizDocument     the document name
	 * @param beanBizCustomer     the customer that owns the bean
	 * @param beanBizDataGroupId  the data group that owns the bean, or {@code null}
	 * @param beanBizUserId       the user id that owns the bean, or {@code null}
	 * @return {@code true} if the user may read this bean
	 */
	boolean canReadBean(@Nonnull String beanBizId,
							@Nonnull String beanBizModule,
							@Nonnull String beanBizDocument,
							@Nullable String beanBizCustomer,
							@Nullable String beanBizDataGroupId,
							@Nullable String beanBizUserId);

	/**
	 * Returns {@code true} if this user can read the given bean, considering both the
	 * document-level permission scope and the bean's ownership attributes; a typed shortcut for
	 * {@link #canReadBean(String, String, String, String, String, String)}.
	 *
	 * @param beanBizId           the bean's primary key
	 * @param document            the compile-time document reference
	 * @param beanBizCustomer     the customer that owns the bean
	 * @param beanBizDataGroupId  the data group that owns the bean, or {@code null}
	 * @param beanBizUserId       the user id that owns the bean, or {@code null}
	 * @return {@code true} if the user may read this bean
	 */
	default boolean canReadBean(@Nonnull String beanBizId,
									@Nonnull ModuleDocument document,
									@Nullable String beanBizCustomer,
									@Nullable String beanBizDataGroupId,
									@Nullable String beanBizUserId) {
		return canReadBean(beanBizId, document.moduleName(), document.documentName(), beanBizCustomer, beanBizDataGroupId, beanBizUserId);
	}
	
	/**
	 * Returns {@code true} if this user can search or view the given content attachment.
	 *
	 * <p>The check considers the document-level permission scope and the ownership
	 * attributes of the bean that holds the content.
	 *
	 * @param bizId           the bean's primary key
	 * @param bizModule       the module that owns the bean's document
	 * @param bizDocument     the document name
	 * @param bizCustomer     the customer that owns the bean
	 * @param bizDataGroupId  the data group that owns the bean, or {@code null}
	 * @param bizUserId       the user id that owns the bean, or {@code null}
	 * @param attributeName   the content attribute binding name
	 * @return {@code true} if access to the content is allowed
	 */
	boolean canAccessContent(@Nonnull String bizId,
								@Nonnull String bizModule,
								@Nonnull String bizDocument,
								@Nullable String bizCustomer,
								@Nullable String bizDataGroupId,
								@Nullable String bizUserId,
								@Nonnull String attributeName);

	/**
	 * Returns {@code true} if this user can search or view the given content attachment;
	 * a typed shortcut for
	 * {@link #canAccessContent(String, String, String, String, String, String, String)}.
	 *
	 * <p>The check considers the document-level permission scope and the ownership
	 * attributes of the bean that holds the content.
	 *
	 * @param bizId           the bean's primary key
	 * @param document        the compile-time document reference
	 * @param bizCustomer     the customer that owns the bean
	 * @param bizDataGroupId  the data group that owns the bean, or {@code null}
	 * @param bizUserId       the user id that owns the bean, or {@code null}
	 * @param attributeName   the content attribute binding name
	 * @return {@code true} if access to the content is allowed
	 */
	default boolean canAccessContent(@Nonnull String bizId,
										@Nonnull ModuleDocument document,
										@Nullable String bizCustomer,
										@Nullable String bizDataGroupId,
										@Nullable String bizUserId,
										@Nonnull String attributeName) {
		return canAccessContent(bizId, document.moduleName(), document.documentName(), bizCustomer, bizDataGroupId, bizUserId, attributeName);
	}
	
	/**
	 * Returns {@code true} if this user has any form of access to the given document
	 * (at minimum, read permission at any scope).
	 *
	 * @param document  the document to test; must not be {@code null}
	 * @return {@code true} if the user can access the document
	 */
	boolean canAccessDocument(@Nonnull Document document);
	
	/**
	 * Returns {@code true} if this user may create new instances of the given document.
	 *
	 * @param document  the document to test; must not be {@code null}
	 * @return {@code true} if create permission is granted
	 */
	boolean canCreateDocument(@Nonnull Document document);
	
	/**
	 * Returns {@code true} if this user has permission to use the flag/notes feature.
	 *
	 * @return {@code true} if flagging is permitted
	 */
	boolean canFlag();
	
	/**
	 * Returns {@code true} if this user may read instances of the given document.
	 *
	 * @param document  the document to test; must not be {@code null}
	 * @return {@code true} if read permission is granted
	 */
	boolean canReadDocument(@Nonnull Document document);
	
	/**
	 * Returns {@code true} if this user has access to the full-text search feature.
	 *
	 * @return {@code true} if text search is permitted
	 */
	boolean canTextSearch();
	
	/**
	 * Returns {@code true} if this user may switch between power user and simple modes
	 * in the UI.
	 *
	 * @return {@code true} if mode switching is permitted
	 */
	boolean canSwitchMode();
	
	/**
	 * Returns {@code true} if this user may use the cockpit (the panel of notifications,
	 * reminders, messages and inbox items). The cockpit is off unless the user's customer
	 * lists one of the user's roles in its {@code <cockpitRoles>}.
	 *
	 * <p>The default is {@code false}, so that an implementation written before the cockpit
	 * keeps compiling and its users get no cockpit; Skyve's own users answer from their roles.
	 *
	 * @return {@code true} if the cockpit is permitted
	 */
	default boolean canUseCockpit() {
		return false;
	}

	/**
	 * Returns {@code true} if agents may act for this user, through tokens the user issues.
	 * Agents are off unless the user's customer lists one of the user's roles in its
	 * {@code <agentRoles>}. To issue a token a user needs a listed role and also create and {@code Issue} on
	 * {@code admin.AgentToken}; in Skyve's own metadata that is the {@code admin.AgentUser} role.
	 *
	 * <p>The default is {@code false}, so that an implementation written before agents
	 * keeps compiling and its users get no agents; Skyve's own users answer from their roles.
	 *
	 * @return {@code true} if agents may act for this user
	 */
	default boolean canUseAgents() {
		return false;
	}

	/**
	 * Returns the agent acting for this user in this request, as the audit records it
	 * (for a token, {@code agent token <name> (<first 8 characters of its bizId>)}),
	 * or {@code null} when the user acts for themselves.
	 *
	 * <p>The default is {@code null}: only an agent request sets it, on a user built for that request.
	 *
	 * @return who is acting for this user, or {@code null}
	 */
	default @Nullable String getActedBy() {
		return null;
	}

	/**
	 * Returns {@code true} if this user may update existing instances of the given document.
	 *
	 * @param document  the document to test; must not be {@code null}
	 * @return {@code true} if update permission is granted
	 */
	boolean canUpdateDocument(@Nonnull Document document);
	
	/**
	 * Returns {@code true} if this user may delete instances of the given document.
	 *
	 * @param document  the document to test; must not be {@code null}
	 * @return {@code true} if delete permission is granted
	 */
	boolean canDeleteDocument(@Nonnull Document document);
	
	/**
	 * Returns {@code true} if this user may execute the named action on the given document.
	 *
	 * @param document    the document that declares the action; must not be {@code null}
	 * @param actionName  the name of the action to test; must not be {@code null}
	 * @return {@code true} if the action is permitted
	 */
	boolean canExecuteAction(@Nonnull Document document, @Nonnull String actionName);
	
	/**
	 * Does the given router UX/UI have access to the given UserAccess.
	 * @param access The user access to test.
	 * @param uxui	The UX/UI name to test for.
	 * 
	 * @return	true if the user is able to access the application in this way.
	 */
	boolean canAccess(@Nonnull UserAccess access, @Nonnull String uxui);

	/**
	 * Does any router UX/UI have access to the given UserAccess.
	 * A user with access in some UX/UI other than the one in use is in the wrong place, rather than without the privilege.
	 * @param access The user access to test.
	 * 
	 * @return	true if the user is able to access the application in this way in at least one UX/UI.
	 * @since 12.0
	 */
	boolean canAccess(@Nonnull UserAccess access);
	
	/**
	 * User (session) attributes. Keep this small since the user is in the web session.
	 */
	public @Nonnull Map<String, Object> getAttributes();
}
