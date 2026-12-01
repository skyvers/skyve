package org.skyve.impl.cockpit;

import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.Map;
import java.util.Optional;
import java.util.regex.Pattern;

import org.skyve.cockpit.InboxLink;
import org.skyve.domain.messages.DomainException;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Checks the links of one request, or of one {@link org.skyve.cockpit.Cockpit#canOpen(User, InboxLink)}, for a user:
 * whether each is to a record or a list of the user's customer, where it opens, and in which UX/UIs the user can open
 * it. This is the one place that says so, for the servlet's answers and for {@code canOpen} alike.
 *
 * <p>What is checked is what the target's page checks: the user's accesses, and the permission on the target's
 * document (access to a record's, read of a list's driving document). Never the record itself: a link to a record that
 * is gone, or that the user's scope leaves out, is answered as the document's. Nothing is read from the database.
 *
 * <p>A record opens by the module that owns its document, unless the user can open it in a better place by the module
 * the link names. A list opens by the module the link names.
 *
 * <p>Each distinct target (a document, or a list) is checked once by an instance, so that a page of links to one
 * document costs one check; in dev mode a refusal determines the user's accesses again.
 *
 * <p>Not thread-safe: make one for each request. The calling thread's persistence must have the user, or another user
 * of the same customer, as the check of a document that extends another uses its customer. No HTTP request is needed.
 */
public final class CockpitLinks {
	/** What an id in a link may be: what a bizId, a UUID, can be. */
	public static final Pattern ID = Pattern.compile("[0-9A-Za-z_-]{1,36}");

	/** Stands for any record's bizId in the link that a document's records are checked as. */
	private static final String ANY_RECORD = "";

	/**
	 * Says where a user can open a link's target, best first.
	 */
	public enum Access {
		/** In the UX/UI in use (or, when no UX/UI is given, in any). */
		HERE("here"),
		/** Not in the UX/UI in use, but in some other. */
		ELSEWHERE("elsewhere"),
		/** In no UX/UI. */
		NOWHERE("nowhere");

		private final String code;

		/**
		 * Creates a value.
		 *
		 * @param code	What the panel is sent.
		 */
		private Access(@Nonnull String code) {
			this.code = code;
		}

		/**
		 * Returns what the panel is sent for this.
		 *
		 * @return	The code.
		 */
		public @Nonnull String toCode() {
			return code;
		}
	}

	/**
	 * Holds what a valid link comes to.
	 *
	 * @param access	Where the user can open it.
	 * @param module	The module it opens by.
	 * @param defaultQuery	For a document's list, the name of the document's default query as the link's module
	 * 						resolves it; {@code null} for any other link.
	 * @param href	The router's URL, relative to the context root, with each name URL-encoded.
	 */
	public record Checked(@Nonnull Access access, @Nonnull String module, @Nullable String defaultQuery, @Nonnull String href) {
		// the values only
	}

	private final User user;
	private final String uxui;
	/** What each target checked so far came to (a record's target has no bizId), empty for one that is not valid. */
	private final Map<InboxLink, Optional<Checked>> targets = new HashMap<>();
	/** Where the user has each access asked for so far, as links that name different modules can come to one access. */
	private final Map<UserAccess, Access> accesses = new HashMap<>();

	/**
	 * Creates a checker that has checked nothing.
	 *
	 * @param user	The user who would open the links.
	 * @param uxui	The name of the UX/UI in use, or {@code null} to ask only whether any UX/UI opens them.
	 */
	public CockpitLinks(@Nonnull User user, @Nullable String uxui) {
		this.user = user;
		this.uxui = uxui;
	}

	/**
	 * Checks a link. It is valid when it is exactly one of the shapes that {@link InboxLink} makes, the customer has
	 * what it names, a record's bizId is like {@link #ID}, and a listed document has a list (a transient one has not).
	 *
	 * @param link	The link, which may be {@code null}, or have no module, whatever its contract says, as a provider is
	 * 				application code.
	 * @return	What the link comes to, or {@code null} when it is not valid.
	 */
	public @Nullable Checked check(@Nullable InboxLink link) {
		if (link == null) {
			return null;
		}
		String bizId = link.bizId();
		if (bizId == null) {
			return target(link);
		}
		if (! ID.matcher(bizId).matches()) {
			return null;
		}
		Checked checked = target(new InboxLink(link.module(), link.document(), link.query(), ANY_RECORD));
		// the id needs no encoding
		return (checked == null) ? null : new Checked(checked.access(), checked.module(), null, checked.href() + bizId);
	}

	/**
	 * Checks where, and by which module, the user can open the records of a document.
	 *
	 * @param moduleName	The module's name, or {@code null}.
	 * @param documentName	The document's name, or {@code null}.
	 * @return	What a link to one comes to, its {@code href} ending where the bizId goes; {@code null} when the customer
	 * 			has no such document.
	 */
	public @Nullable Checked records(@Nullable String moduleName, @Nullable String documentName) {
		return ((moduleName == null) || (documentName == null)) ? null : target(InboxLink.edit(moduleName, documentName, ANY_RECORD));
	}

	/**
	 * Returns what a target comes to, checking it the first time it is asked for.
	 *
	 * @param link	The target: a list's link, or a record's with {@link #ANY_RECORD} for its bizId.
	 * @return	What it comes to, or {@code null} when it is not valid.
	 */
	private @Nullable Checked target(@Nonnull InboxLink link) {
		return targets.computeIfAbsent(link, l -> Optional.ofNullable(resolve(l.module(), l.document(), l.query(), l.bizId() != null))).orElse(null);
	}

	/**
	 * Checks a target against the customer's metadata, as the router checks a URL's, and then the user's access.
	 *
	 * @param moduleName	The link's module, which a provider can leave {@code null}.
	 * @param documentName	The link's document, or {@code null}.
	 * @param queryName	The link's query, or {@code null}.
	 * @param records	Whether the link is to a record, rather than a list.
	 * @return	What it comes to, its {@code href} ending where a record's bizId goes; or {@code null} when it is not
	 * 			valid.
	 */
	private @Nullable Checked resolve(@Nullable String moduleName, @Nullable String documentName, @Nullable String queryName, boolean records) {
		if (moduleName == null) {
			return null;
		}
		try {
			// each lookup throws for a name the customer does not have
			Customer customer = user.getCustomer();
			Module module = customer.getModule(moduleName);
			if ((documentName != null) && (queryName == null)) {
				Document document = module.getDocument(customer, documentName);
				if (! records) {
					return documentList(customer, module, documentName);
				}
				return documentRecords(moduleName, document);
			}
			if ((queryName != null) && (documentName == null) && (! records)) {
				MetaDataQueryDefinition query = module.getMetaDataQuery(queryName);
				return (query == null) ?
						null :
						new Checked(list(customer, moduleName, queryName, query, true), moduleName, null, listHref(moduleName, queryName));
			}
			return null;
		}
		catch (@SuppressWarnings("unused") MetaDataException | DomainException e) {
			return null;
		}
	}

	/**
	 * Checks a document's records. The access that menus and views work out is of the module that owns the document, and a
	 * role or a view can declare one of a module that only references it. So a record opens by the owning module, unless
	 * the user can open it by the link's module in a better place.
	 *
	 * @param moduleName	The link's module, which has the document.
	 * @param document	The document.
	 * @return	What the link comes to.
	 */
	private @Nonnull Checked documentRecords(@Nonnull String moduleName, @Nonnull Document document) {
		String documentName = document.getName();
		boolean permitted = user.canAccessDocument(document);
		String opened = document.getOwningModuleName();
		Access result = access(UserAccess.singular(opened, documentName), permitted);
		if ((result != Access.HERE) && (! opened.equals(moduleName))) {
			Access byLink = access(UserAccess.singular(moduleName, documentName), permitted);
			if (byLink.compareTo(result) < 0) {
				opened = moduleName;
				result = byLink;
			}
		}
		return new Checked(result, opened, null, "?a=e&m=" + encode(opened) + "&d=" + encode(documentName) + "&i=");
	}

	/**
	 * Checks a document's list. The router opens {@code q=<document>} as the module's query of that name or else as the
	 * document's default query, and {@code q=<query>} as that query; and access to a menu item of a document that
	 * declares a default query is access to that query alone. So the list opens by the default query wherever the user
	 * can open that as well as the document.
	 *
	 * @param customer	The user's customer.
	 * @param module	The module.
	 * @param documentName	The document's name, which the module has.
	 * @return	What the link comes to.
	 * @throws MetaDataException	for a document that has no list, a transient one, as the router throws.
	 */
	private @Nonnull Checked documentList(@Nonnull Customer customer, @Nonnull Module module, @Nonnull String documentName) {
		String moduleName = module.getName();
		MetaDataQueryDefinition defaultQuery = module.getDocumentDefaultQuery(customer, documentName);
		// the query the document ref declares, or else the one the module makes, named for the document
		String defaultQueryName = defaultQuery.getName();
		String opened = defaultQueryName;
		// a made query is named for the document, and the router opens the module's own query of that name instead
		MetaDataQueryDefinition declared = module.getMetaDataQuery(defaultQueryName);
		Access result = list(customer, moduleName, defaultQueryName, (declared == null) ? defaultQuery : declared, declared != null);
		if ((result != Access.HERE) && (! defaultQueryName.equals(documentName))) {
			MetaDataQueryDefinition named = module.getMetaDataQuery(documentName);
			Access byDocument = list(customer, moduleName, documentName, (named == null) ? defaultQuery : named, named != null);
			if (byDocument.compareTo(result) < 0) {
				opened = documentName;
				result = byDocument;
			}
		}
		return new Checked(result, moduleName, defaultQueryName, listHref(moduleName, opened));
	}

	/**
	 * Says where the user can open a list, as the list's page checks it.
	 *
	 * @param customer	The user's customer.
	 * @param moduleName	The module's name.
	 * @param name	The name the list opens by.
	 * @param query	The query it lists.
	 * @param declared	Whether the module declares a query of that name, rather than its being a document's.
	 * @return	Where.
	 */
	private @Nonnull Access list(@Nonnull Customer customer,
									@Nonnull String moduleName,
									@Nonnull String name,
									@Nonnull MetaDataQueryDefinition query,
									boolean declared) {
		Document document = query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
		return access(declared ? UserAccess.queryAggregate(moduleName, name) : UserAccess.documentAggregate(moduleName, name),
						user.canReadDocument(document));
	}

	/**
	 * Says where the user has an access, asking once for each. Asked of any UX/UI first, so that a user with no access is
	 * asked for once: in
	 * dev mode each refusal determines the user's accesses again.
	 *
	 * @param access	The access that the target's page checks.
	 * @param permitted	Whether the user has the permission on the document that the target's page checks.
	 * @return	Where.
	 */
	private @Nonnull Access access(@Nonnull UserAccess access, boolean permitted) {
		return accesses.computeIfAbsent(access, a -> {
			if (! (permitted && user.canAccess(a))) {
				return Access.NOWHERE;
			}
			return ((uxui == null) || user.canAccess(a, uxui)) ? Access.HERE : Access.ELSEWHERE;
		});
	}

	/**
	 * Builds a list's router URL.
	 *
	 * @param moduleName	The module's name.
	 * @param name	The name the list opens by.
	 * @return	The URL, relative to the context root.
	 */
	private static @Nonnull String listHref(@Nonnull String moduleName, @Nonnull String name) {
		return "?a=l&m=" + encode(moduleName) + "&q=" + encode(name);
	}

	/**
	 * Encodes a name for a URL's query string.
	 *
	 * @param name	The name.
	 * @return	The name, URL-encoded in UTF-8.
	 */
	private static @Nonnull String encode(@Nonnull String name) {
		return URLEncoder.encode(name, StandardCharsets.UTF_8);
	}
}
