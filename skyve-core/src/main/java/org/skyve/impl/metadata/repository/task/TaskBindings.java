package org.skyve.impl.metadata.repository.task;

import java.util.Objects;
import java.util.StringTokenizer;

import org.skyve.domain.ChildBean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Resolves the bindings of tasks and behaviour action files from metadata alone, for the task validator.
 *
 * <p>{@code BindUtil.getMetaDataForBinding} answers a relation's type as the related document's generated class, which
 * does not exist yet when a task or an action file comes with a new document; so this resolver reads documents and
 * attributes only, and a task added with a new document validates on the first generate (R1.5's hazard). Inherited
 * attributes are found as {@link Document#getPolymorphicAttribute} finds them, and a relation's document is looked up
 * in the module of the document that declares it, as {@code BindUtil} does.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
final class TaskBindings {
	/**
	 * What a binding resolves to.
	 *
	 * @param document the document the last token is on; never {@code null}
	 * @param attribute the attribute the binding resolves to, or {@code null} for an implicit attribute such as
	 * 			{@code bizKey}
	 * @param name the last token: the attribute's name; never {@code null}
	 */
	record Target(@Nonnull Document document, @Nullable Attribute attribute, @Nonnull String name) {
		/**
		 * Returns the attribute's type.
		 *
		 * @return the type, or {@code null} for an implicit attribute
		 */
		@Nullable AttributeType type() {
			return (attribute == null) ? null : attribute.getAttributeType();
		}
	}

	/**
	 * Prevents construction: the resolver is static.
	 */
	private TaskBindings() {
		// static
	}

	/**
	 * Resolves a binding on a document: dotted through relations and {@code parent}, inherited attributes included.
	 *
	 * @param customer the customer whose metadata (with its overrides) resolves it; never {@code null}
	 * @param document the document the binding starts at; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param indexed {@code true} to accept the {@code [index]} and {@code (bizId)} forms of a token, as a behaviour action
	 * 			file may use them; {@code false} for a task, which names a row by its statement's {@code row}
	 * @return what the binding resolves to; never {@code null}
	 * @throws MetaDataException if a token is not an attribute of its document, a token before the last is not a
	 * 			relation, an index form is used where it is not accepted, or a part is empty; the message names the token
	 */
	static @Nonnull Target resolve(@Nonnull Customer customer,
									@Nonnull Document document,
									@Nonnull String binding,
									boolean indexed) {
		if ((! binding.replace(".", "").isEmpty()) && (binding.startsWith(".") || binding.endsWith(".") || binding.contains(".."))) {
			// the tokenizer would skip the empty part, where the binding fails at run time
			throw new MetaDataException(binding + " has an empty part: a binding is names joined by single dots");
		}
		Document navigating = document;
		StringTokenizer tokens = new StringTokenizer(binding, ".");
		while (tokens.hasMoreTokens()) {
			String token = token(tokens.nextToken(), binding, indexed);
			boolean last = (! tokens.hasMoreTokens());
			if (ChildBean.PARENT_NAME.equals(token)) {
				if (last) {
					throw new MetaDataException(binding + " ends at " + ChildBean.PARENT_NAME + ", which is not a field");
				}
				navigating = parent(customer, navigating, binding);
			}
			else {
				Attribute attribute = navigating.getPolymorphicAttribute(customer, token);
				if (last) {
					return last(navigating, attribute, token, binding);
				}
				navigating = through(customer, navigating, attribute, token, binding);
			}
		}
		throw new MetaDataException("The binding is empty");
	}

	/**
	 * Returns the parent document of a child document, for a binding's {@code parent} token.
	 *
	 * @param customer the customer whose metadata resolves it; never {@code null}
	 * @param document the document the token is of; never {@code null}
	 * @param binding the whole binding, for the message; never {@code null}
	 * @return the parent document; never {@code null}
	 * @throws MetaDataException if the document is not a child document
	 */
	private static @Nonnull Document parent(@Nonnull Customer customer, @Nonnull Document document, @Nonnull String binding) {
		String parentDocumentName = document.getParentDocumentName();
		if (parentDocumentName == null) {
			throw new MetaDataException(binding + ": " + qualifiedName(document) + " is not a child document, so it has no " + ChildBean.PARENT_NAME);
		}
		return moduleOf(customer, document).getDocument(customer, parentDocumentName);
	}

	/**
	 * Returns the target of a binding's last token: an attribute, or an implicit one such as {@code bizKey}.
	 *
	 * @param document the document the token is of; never {@code null}
	 * @param attribute the token's attribute, or {@code null} if the document has none of that name
	 * @param token the token; never {@code null}
	 * @param binding the whole binding, for the message; never {@code null}
	 * @return the target; never {@code null}
	 * @throws MetaDataException if the token is neither an attribute nor implicit
	 */
	private static @Nonnull Target last(@Nonnull Document document,
										@Nullable Attribute attribute,
										@Nonnull String token,
										@Nonnull String binding) {
		if ((attribute == null) && (! BindUtil.isImplicit(token))) {
			throw new MetaDataException(binding + ": " + qualifiedName(document) + " has no attribute " + token);
		}
		return new Target(document, attribute, token);
	}

	/**
	 * Returns the document a binding goes to through a token before its last, which must be a relation.
	 *
	 * @param customer the customer whose metadata resolves it; never {@code null}
	 * @param document the document the token is of; never {@code null}
	 * @param attribute the token's attribute, or {@code null} if the document has none of that name
	 * @param token the token; never {@code null}
	 * @param binding the whole binding, for the message; never {@code null}
	 * @return the related document; never {@code null}
	 * @throws MetaDataException if the token is not an attribute, or not a relation
	 */
	private static @Nonnull Document through(@Nonnull Customer customer,
												@Nonnull Document document,
												@Nullable Attribute attribute,
												@Nonnull String token,
												@Nonnull String binding) {
		if (attribute == null) {
			throw new MetaDataException(binding + ": " + qualifiedName(document) + " has no attribute " + token);
		}
		if (! (attribute instanceof Relation)) {
			throw new MetaDataException(binding + ": " + token + " of " + qualifiedName(document) + " is not a relation, so the binding cannot go through it");
		}
		return related(customer, new Target(document, attribute, token));
	}

	/**
	 * Returns the document a relation attribute is to, looked up in the module of the document that declares it.
	 *
	 * @param customer the customer whose metadata resolves it; never {@code null}
	 * @param target a binding's target whose attribute is a relation, as each caller checks first; never {@code null}
	 * @return the related document; never {@code null}
	 * @throws ClassCastException if the attribute is not a relation
	 */
	static @Nonnull Document related(@Nonnull Customer customer, @Nonnull Target target) {
		Relation relation = (Relation) target.attribute();
		Document declaring = declaring(customer, target.document(), target.name());
		return moduleOf(customer, declaring).getDocument(customer, relation.getDocumentName());
	}

	/**
	 * Returns the module that owns a document, as the customer has it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the document; never {@code null}
	 * @return the owning module; never {@code null}
	 */
	static @Nonnull Module moduleOf(@Nonnull Customer customer, @Nonnull Document document) {
		return customer.getModule(document.getOwningModuleName());
	}

	/**
	 * Returns a document's name with its module's, as messages name it.
	 *
	 * @param document the document; never {@code null}
	 * @return {@code <module>.<document>}; never {@code null}
	 */
	static @Nonnull String qualifiedName(@Nonnull Document document) {
		return document.getOwningModuleName() + '.' + document.getName();
	}

	/**
	 * Returns the document in a document's hierarchy that declares an attribute: the document itself, or the nearest
	 * document it extends that does.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the document the attribute was found on, itself or up its hierarchy (as
	 * 			{@link Document#getPolymorphicAttribute} finds it); never {@code null}
	 * @param attributeName the attribute's name; never {@code null}
	 * @return the declaring document; never {@code null}
	 */
	private static @Nonnull Document declaring(@Nonnull Customer customer, @Nonnull Document document, @Nonnull String attributeName) {
		Document result = document;
		while (result.getAttribute(attributeName) == null) {
			// the attribute was found up the hierarchy, so the hierarchy goes on until a document declares it
			Extends inherits = Objects.requireNonNull(result.getExtends());
			result = moduleOf(customer, result).getDocument(customer, inherits.getDocumentName());
		}
		return result;
	}

	/**
	 * Returns a binding's token without an index form, or refuses the form.
	 *
	 * @param token the token as written; never {@code null}
	 * @param binding the whole binding, for the message; never {@code null}
	 * @param indexed whether the index forms are accepted
	 * @return the attribute name the token names; never {@code null}
	 * @throws MetaDataException if the token has an index form and they are not accepted
	 */
	private static @Nonnull String token(@Nonnull String token, @Nonnull String binding, boolean indexed) {
		int index = indexOfIndex(token);
		if (index < 0) {
			return token;
		}
		if (! indexed) {
			throw new MetaDataException(binding + " names a row inside the binding: name the row by the statement's row instead");
		}
		return token.substring(0, index);
	}

	/**
	 * Returns where a token's index form starts.
	 *
	 * @param token the token; never {@code null}
	 * @return the index of its first {@code [} or {@code (}, or -1 when it has neither
	 */
	private static int indexOfIndex(@Nonnull String token) {
		int bracket = token.indexOf('[');
		int parenthesis = token.indexOf('(');
		if (bracket < 0) {
			return parenthesis;
		}
		return (parenthesis < 0) ? bracket : Math.min(bracket, parenthesis);
	}
}
