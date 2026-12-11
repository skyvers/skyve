package org.skyve.impl.web.service.agent;

import static org.skyve.impl.web.service.agent.JsonSchemas.DESCRIPTION;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_INTEGER;
import static org.skyve.impl.web.service.agent.JsonSchemas.TYPE_STRING;
import static org.skyve.impl.web.service.agent.JsonSchemas.object;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.domain.Bean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Content;
import org.skyve.impl.metadata.model.document.field.Date;
import org.skyve.impl.metadata.model.document.field.DateTime;
import org.skyve.impl.metadata.model.document.field.Decimal10;
import org.skyve.impl.metadata.model.document.field.Decimal2;
import org.skyve.impl.metadata.model.document.field.Decimal5;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.LengthField;
import org.skyve.impl.metadata.model.document.field.LongInteger;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.model.document.field.Time;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskInputType;
import org.skyve.impl.metadata.repository.task.TaskLiterals;
import org.skyve.impl.metadata.repository.task.TaskOutput;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.util.Binder;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The one mapper from a task's contract to JSON Schema: the schema of a task's inputs and of its outputs, as
 * {@value AgentToolNames#DESCRIBE_TASK} answers them, and the attribute behind each input or output, which the runner
 * decodes the caller's inputs by ({@link AgentValues#decode}), so that the schema and the runner cannot drift.
 *
 * <p>An input or output is bound (a document's attribute: its type, domain, label and help come from the attribute) or
 * typed (a wire type of {@link TaskInputType}). The schema of a task's inputs is an object whose properties are the
 * inputs in contract order, each with its {@code title} (the input's label, else the attribute's display name, else
 * its name), its {@code description} (the input's help, else the attribute's description, and what the type takes),
 * its {@code default}, and per wire type: a string with its {@code maxLength}; an integer with its range; a number for
 * a decimal (a plain decimal string is taken too, as the description says); a boolean; a date or time as a string in
 * its pattern, given in the description; an enumeration or a constant domain as an {@code enum} of codes; an
 * association as the related record's bizId; a content or image input as an object of {@code fileName},
 * {@code contentType} and {@code base64} (a content or image output as {@code fileName}, {@code contentType} and
 * {@code size}, as {@value AgentToolNames#GET} answers it); and a collection input as an array, of at most its {@code max} items (50 by
 * default), of objects of its nested inputs. Each property carries an {@value AgentToolNames#X_SKYVE_KEY} object with
 * the input's Skyve shape, for a form drawn from the contract (P21): its attribute type; its domain type, and the
 * values for an enumeration or a constant domain only (a variant or dynamic domain is checked when the step runs); for
 * an association or collection, its document; for an association, the binding that shows a record
 * ({@code bizKey}); its group; and, for a bound input, its attribute as {@code <module>.<document>.<attribute>}.
 *
 * <p>A required input is one the input says is required, else one bound to a required attribute; a typed input that
 * says nothing is not, and an input with a default is never required of the caller ({@link TaskValidator#isRequired},
 * the validator's rule). A bound input or output whose attribute may not be described to an agent
 * ({@link AgentDiscovery#isDescribed}: {@code secret}, or for views only) is drawn as an empty schema, with nothing of
 * the attribute; the validator refuses such a task. A related document the user cannot open
 * ({@link AgentDiscovery#canOpen}) is not named.
 *
 * <p>Threading: thread-safe; it keeps no state. Labels and descriptions are localised for the thread's user.
 */
final class AttributeSchemas {
	/** The {@value AgentToolNames#X_SKYVE_KEY} member {@value}: a bound input's attribute. */
	private static final String ATTRIBUTE = "attribute";
	/** The {@value AgentToolNames#X_SKYVE_KEY} member {@value}: an attribute's domain type. */
	private static final String DOMAIN = "domain";
	/** The {@value AgentToolNames#X_SKYVE_KEY} member {@value}: the binding that shows a related record. */
	private static final String DISPLAY_BINDING = "displayBinding";
	/** The most items of a collection input that says nothing, as one {@value AgentToolNames#SET} takes. */
	static final int DEFAULT_MAX_ITEMS = AgentToolNames.MAX_SET_VALUES;

	/**
	 * Prevents construction: the class is static.
	 */
	private AttributeSchemas() {
		// static
	}

	/**
	 * What an input or output is, resolved: its attribute (a bound one's own, or one made for a typed one's wire type)
	 * and, for a bound one, the document it is of.
	 *
	 * @param attribute the attribute; never {@code null}
	 * @param document the bound attribute's document, or {@code null} for a typed input or output
	 * @param moduleName the module of the document, or of the task for a typed input or output; never {@code null}
	 */
	record Shape(@Nonnull Attribute attribute, @Nullable Document document, @Nonnull String moduleName) {
		/**
		 * Returns the attribute's type.
		 *
		 * @return the type; never {@code null}
		 */
		@Nonnull AttributeType type() {
			return attribute.getAttributeType();
		}
	}

	/**
	 * What an input or output declares of its shape: its name, and the attribute it is bound to (with the module and
	 * document that name it) or the wire type it is typed as.
	 *
	 * @param name the input's or output's name; never {@code null}
	 * @param module the module it names, or {@code null} for the task's (or its collection's element document's)
	 * @param document the document it names, or {@code null}
	 * @param attribute the attribute it names, or {@code null} for a typed one
	 * @param type the wire type it names, or {@code null} for a bound one
	 */
	private record Declared(@Nonnull String name,
							@Nullable String module,
							@Nullable String document,
							@Nullable String attribute,
							@Nullable TaskInputType type) {}

	/**
	 * Resolves an input or output.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the module the input or output is in: the task's, or for a nested input its collection's
	 * 			element document's; never {@code null}
	 * @param defaultDocument the document an input that names none is of (a nested input's collection's element
	 * 			document), or {@code null} for none
	 * @param declared what it declares; never {@code null}
	 * @return the shape; never {@code null}
	 * @throws IllegalStateException if it names neither an attribute (with a document) nor a type, or a document or
	 * 			attribute that does not resolve; the validator refuses such a task
	 */
	private static @Nonnull Shape shape(@Nonnull Customer customer,
										@Nonnull String moduleName,
										@Nullable Document defaultDocument,
										@Nonnull Declared declared) {
		String name = declared.name();
		String attribute = declared.attribute();
		if (attribute == null) {
			TaskInputType type = declared.type();
			if (type == null) {
				throw new IllegalStateException("The task's " + name + " names neither an attribute nor a type");
			}
			return new Shape(field(name, type), null, moduleName);
		}
		String module = declared.module();
		String document = declared.document();
		String owningModuleName = (module == null) ? moduleName : module;
		Document bound = (document == null) ? defaultDocument : FileTaskCatalogue.document(customer, owningModuleName, document);
		if (bound == null) {
			throw new IllegalStateException("The task's " + name + " names no document of module " + owningModuleName + " that exists");
		}
		Module boundModule = customer.getModule(bound.getOwningModuleName());
		Attribute resolved = Binder.getMetaDataForBinding(customer, boundModule, bound, attribute).getAttribute();
		if (resolved == null) {
			throw new IllegalStateException("The task's " + name + " names " + attribute + ", which is not an attribute");
		}
		return new Shape(resolved, bound, boundModule.getName());
	}

	/**
	 * Resolves an input.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the task's module, or a nested input's collection's element document's; never {@code null}
	 * @param defaultDocument a nested input's collection's element document, or {@code null}
	 * @param input the input; never {@code null}
	 * @return the shape; never {@code null}
	 * @throws IllegalStateException if it names neither an attribute (with a document) nor a type, or a document or
	 * 			attribute that does not resolve; the validator refuses such a task
	 */
	static @Nonnull Shape shape(@Nonnull Customer customer, @Nonnull String moduleName, @Nullable Document defaultDocument, @Nonnull TaskInput input) {
		return shape(customer,
						moduleName,
						defaultDocument,
						new Declared(input.getName(), input.getModule(), input.getDocument(), input.getAttribute(), input.getType()));
	}

	/**
	 * Resolves an output.
	 *
	 * @param customer the customer; never {@code null}
	 * @param moduleName the task's module; never {@code null}
	 * @param output the output; never {@code null}
	 * @return the shape; never {@code null}
	 * @throws IllegalStateException as {@link #shape(Customer, String, Document, TaskInput)}
	 */
	static @Nonnull Shape shape(@Nonnull Customer customer, @Nonnull String moduleName, @Nonnull TaskOutput output) {
		return shape(customer,
						moduleName,
						null,
						new Declared(output.getName(), output.getModule(), output.getDocument(), output.getAttribute(), output.getType()));
	}

	/**
	 * Returns the element document of a collection input's attribute.
	 *
	 * @param customer the customer; never {@code null}
	 * @param shape the collection input's shape; never {@code null}
	 * @return the document its elements are; never {@code null}
	 * @throws IllegalStateException if the attribute is not a relation
	 */
	static @Nonnull Document elementDocument(@Nonnull Customer customer, @Nonnull Shape shape) {
		if (! (shape.attribute() instanceof Relation relation)) {
			throw new IllegalStateException(shape.attribute().getName() + " is not a relation");
		}
		return customer.getModule(shape.moduleName()).getDocument(customer, relation.getDocumentName());
	}

	/**
	 * Makes the attribute of a typed input's or output's wire type, as decoding and the schema read it.
	 *
	 * @param name the input's or output's name; never {@code null}
	 * @param type the wire type; never {@code null}
	 * @return the attribute; never {@code null}
	 */
	private static @Nonnull Attribute field(@Nonnull String name, @Nonnull TaskInputType type) {
		Field result = switch (type) {
			case text -> new Text();
			case integer -> new org.skyve.impl.metadata.model.document.field.Integer();
			case longInteger -> new LongInteger();
			case decimal2 -> new Decimal2();
			case decimal5 -> new Decimal5();
			case decimal10 -> new Decimal10();
			case bool -> new org.skyve.impl.metadata.model.document.field.Boolean();
			case date -> new Date();
			case time -> new Time();
			case dateTime -> new DateTime();
			case content -> new Content();
		};
		result.setName(name);
		result.setDisplayName(name);
		return result;
	}

	/**
	 * Indicates whether the caller must give an input, by the validator's rule ({@link TaskValidator#isRequired}): it
	 * has no default, and it says so, or says nothing and is bound to a required attribute.
	 *
	 * @param input the input; never {@code null}
	 * @param shape its shape; never {@code null}
	 * @return {@code true} if the caller must give it
	 */
	static boolean isRequired(@Nonnull TaskInput input, @Nonnull Shape shape) {
		return TaskValidator.isRequired(input, (shape.document() == null) ? null : shape.attribute());
	}

	/**
	 * Indicates whether an input or output may be described to an agent: a typed one, or one bound to an attribute
	 * that is {@linkplain AgentDiscovery#isDescribed described}.
	 *
	 * @param shape its shape; never {@code null}
	 * @return {@code true} if it may
	 */
	private static boolean isDescribed(@Nonnull Shape shape) {
		return (shape.document() == null) || AgentDiscovery.isDescribed(shape.attribute());
	}

	/**
	 * Returns an input's default, a literal, as a caller would send it: a whole number for an integer, a number for a
	 * decimal, a boolean for a boolean, else the text.
	 *
	 * @param literal the default as the task writes it; never {@code null}
	 * @param type the input's attribute type; never {@code null}
	 * @return the wire value; never {@code null}
	 * @throws IllegalStateException if the literal is not a value of the type
	 */
	static @Nonnull Object wireDefault(@Nonnull String literal, @Nonnull AttributeType type) {
		try {
			return switch (type) {
				case integer, longInteger -> Long.valueOf(literal);
				case decimal2, decimal5, decimal10 -> new BigDecimal(literal);
				case bool -> {
					if ("true".equals(literal) || "false".equals(literal)) {
						yield Boolean.valueOf(literal);
					}
					throw new IllegalStateException("The default " + literal + " is not true or false");
				}
				default -> literal;
			};
		}
		catch (NumberFormatException e) {
			throw new IllegalStateException("The default " + literal + " is not a " + type, e);
		}
	}

	/**
	 * Returns the JSON Schema of a task's inputs, as a user is told it.
	 *
	 * @param user the user; never {@code null}
	 * @param moduleName the task's module; never {@code null}
	 * @param inputs the inputs, in contract order; never {@code null}
	 * @param lenient {@code true} for a task that does not validate, whose input that cannot be drawn (it does not
	 * 			resolve, or is of a type no input takes) gets an empty schema (which allows anything), {@code false} to fail
	 * @return a new schema; never {@code null}
	 * @throws IllegalStateException if an input cannot be drawn and {@code lenient} is {@code false}
	 */
	static @Nonnull Map<String, Object> inputs(@Nonnull User user,
												@Nonnull String moduleName,
												@Nonnull List<TaskInput> inputs,
												boolean lenient) {
		return inputs(user, moduleName, null, inputs, lenient);
	}

	/**
	 * Returns the JSON Schema of inputs, or of a collection input's nested inputs.
	 *
	 * @param user the user; never {@code null}
	 * @param moduleName the task's module, or the element document's; never {@code null}
	 * @param defaultDocument the element document of the collection the inputs are nested in, or {@code null}
	 * @param inputs the inputs, in contract order; never {@code null}
	 * @param lenient as {@link #inputs(User, String, List, boolean)}
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> inputs(@Nonnull User user,
														@Nonnull String moduleName,
														@Nullable Document defaultDocument,
														@Nonnull List<TaskInput> inputs,
														boolean lenient) {
		Customer customer = user.getCustomer();
		Map<String, Object> properties = new LinkedHashMap<>();
		List<String> required = new ArrayList<>();
		for (TaskInput input : inputs) {
			String name = input.getName();
			try {
				Shape shape = shape(customer, moduleName, defaultDocument, input);
				if (! isDescribed(shape)) {
					properties.put(name, new LinkedHashMap<>());
				}
				else {
					properties.put(name, input(user, input, shape, lenient));
					if (isRequired(input, shape)) {
						required.add(name);
					}
				}
			}
			catch (RuntimeException e) {
				if (! lenient) {
					throw e;
				}
				properties.put(name, new LinkedHashMap<>());
			}
		}
		return object(properties, required);
	}

	/**
	 * Returns the JSON Schema of one input.
	 *
	 * @param user the user; never {@code null}
	 * @param input the input; never {@code null}
	 * @param shape its shape; never {@code null}
	 * @param lenient as {@link #inputs(User, String, List, boolean)}
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> input(@Nonnull User user,
														@Nonnull TaskInput input,
														@Nonnull Shape shape,
														boolean lenient) {
		Map<String, Object> skyve = skyve(user, shape);
		Map<String, Object> result;
		if (shape.type() == AttributeType.collection) {
			Document element = elementDocument(user.getCustomer(), shape);
			Map<String, Object> items = inputs(user, element.getOwningModuleName(), element, input.getInputs(), lenient);
			Integer max = input.getMax();
			result = JsonSchemas.array(items);
			result.put(JsonSchemas.MAX_ITEMS, Integer.valueOf((max == null) ? DEFAULT_MAX_ITEMS : max.intValue()));
		}
		else {
			result = value(user, shape, false);
		}
		result.put("title", title(input.getLabel(), shape, input.getName()));
		putDescription(result, helpOr(input.getHelp(), shape));
		String literal = input.getDefault();
		if (literal != null) {
			try {
				result.put("default", wireDefault(literal, shape.type()));
			}
			catch (IllegalStateException e) {
				if (! lenient) {
					throw e;
				}
			}
		}
		String group = input.getGroup();
		if (group != null) {
			skyve.put(AgentToolNames.GROUP_KEY, group);
		}
		result.put(AgentToolNames.X_SKYVE_KEY, skyve);
		return result;
	}

	/**
	 * Returns the JSON Schema of a task's outputs: an object whose properties are the outputs in contract order, each
	 * as an input of its type would be, with its title, description and {@value AgentToolNames#X_SKYVE_KEY}; none is
	 * required, as an output a run did not assign is left out.
	 *
	 * @param user the user; never {@code null}
	 * @param moduleName the task's module; never {@code null}
	 * @param outputs the outputs, in contract order; never {@code null}
	 * @param lenient as {@link #inputs(User, String, List, boolean)}
	 * @return a new schema; never {@code null}
	 * @throws IllegalStateException if an output cannot be drawn (it does not resolve, or is of a type no output takes)
	 * 			and {@code lenient} is {@code false}
	 */
	static @Nonnull Map<String, Object> outputs(@Nonnull User user,
												@Nonnull String moduleName,
												@Nonnull List<TaskOutput> outputs,
												boolean lenient) {
		Customer customer = user.getCustomer();
		Map<String, Object> properties = new LinkedHashMap<>();
		for (TaskOutput output : outputs) {
			String name = output.getName();
			try {
				Shape shape = shape(customer, moduleName, output);
				Map<String, Object> property = new LinkedHashMap<>();
				if (isDescribed(shape)) {
					property = value(user, shape, true);
					property.put("title", title(output.getLabel(), shape, name));
					putDescription(property, helpOr(output.getHelp(), shape));
					property.put(AgentToolNames.X_SKYVE_KEY, skyve(user, shape));
				}
				properties.put(name, property);
			}
			catch (RuntimeException e) {
				if (! lenient) {
					throw e;
				}
				properties.put(name, new LinkedHashMap<>());
			}
		}
		return object(properties, List.of());
	}

	/**
	 * Returns the JSON Schema of a value of an attribute, as {@link AgentValues} takes it on the wire, or for a content
	 * or image output, as {@value AgentToolNames#GET} answers it.
	 *
	 * @param user the user; never {@code null}
	 * @param shape the attribute's shape; never {@code null}
	 * @param output {@code true} for an output, {@code false} for an input
	 * @return a new schema; never {@code null}
	 * @throws IllegalStateException for a type no task input or output takes (an inverse)
	 */
	private static @Nonnull Map<String, Object> value(@Nonnull User user, @Nonnull Shape shape, boolean output) {
		Attribute attribute = shape.attribute();
		AttributeType type = attribute.getAttributeType();
		List<Map<String, Object>> values = values(user.getCustomer(), shape);
		if (values != null) {
			return enumerated(values);
		}
		Map<String, Object> result = new LinkedHashMap<>();
		switch (type) {
			case text, memo, markup, colour, id -> {
				result.put(TYPE, TYPE_STRING);
				// a typed text input has no length
				int maxLength = (attribute instanceof LengthField length) ? length.getLength() : 0;
				if (maxLength > 0) {
					result.put(JsonSchemas.MAX_LENGTH, Integer.valueOf(maxLength));
				}
			}
			case integer -> result.putAll(JsonSchemas.integer(Integer.MIN_VALUE, Integer.MAX_VALUE));
			case longInteger -> result.put(TYPE, TYPE_INTEGER);
			case decimal2, decimal5, decimal10 -> {
				result.put(TYPE, JsonSchemas.TYPE_NUMBER);
				result.put(DESCRIPTION, "A number with at most " + TaskLiterals.scale(type) +
										" decimal places; a plain decimal string, such as \"12.50\", is taken too.");
			}
			case bool -> result.put(TYPE, JsonSchemas.TYPE_BOOLEAN);
			case date -> result.putAll(JsonSchemas.string("A date, yyyy-MM-dd."));
			case time -> result.putAll(JsonSchemas.string("A time, HH:mm:ss."));
			case dateTime, timestamp -> result.putAll(JsonSchemas.string("A date and time, yyyy-MM-ddTHH:mm:ss."));
			case association -> {
				String related = related(user, shape);
				result.putAll(JsonSchemas.string((related == null) ? "The bizId of a record." : "The bizId of a record of " + related + '.'));
			}
			case geometry -> result.putAll(JsonSchemas.string("A geometry, as Well-Known Text."));
			case content, image -> {
				if (output) {
					file(result);
				}
				else {
					content(result);
				}
			}
			default -> throw new IllegalStateException(attribute.getName() + " is a " + type + ", which a task input cannot be");
		}
		return result;
	}

	/**
	 * Returns the JSON Schema of a value chosen from a list: a string that is one of the codes, described with each
	 * code's description.
	 *
	 * @param values the values, each with its {@value AgentToolNames#CODE_KEY} and
	 * 			{@value AgentToolNames#DESCRIPTION_KEY}; never {@code null}
	 * @return a new schema; never {@code null}
	 */
	private static @Nonnull Map<String, Object> enumerated(@Nonnull List<Map<String, Object>> values) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(TYPE, TYPE_STRING);
		List<String> codes = new ArrayList<>(values.size());
		StringBuilder described = new StringBuilder(64).append("One of: ");
		for (Map<String, Object> value : values) {
			String code = (String) value.get(AgentToolNames.CODE_KEY);
			codes.add(code);
			if (codes.size() > 1) {
				described.append(", ");
			}
			described.append(code).append(" (").append(value.get(AgentToolNames.DESCRIPTION_KEY)).append(')');
		}
		result.put("enum", codes);
		result.put(DESCRIPTION, described.append('.').toString());
		return result;
	}

	/**
	 * Makes a schema a file as {@value AgentToolNames#ATTACH} takes it: its name, its content type, and its bytes as
	 * base64, at most those of a file at the content upload limit.
	 *
	 * @param result the schema to fill; never {@code null}
	 */
	private static void content(@Nonnull Map<String, Object> result) {
		Map<String, Object> base64 = JsonSchemas.string();
		base64.put(JsonSchemas.MAX_LENGTH, Integer.valueOf((int) Math.min(AgentContent.maximumAttachBase64Length(), Integer.MAX_VALUE)));
		Map<String, Object> properties = new LinkedHashMap<>();
		properties.put(AgentContent.FILE_NAME_KEY, Map.of(TYPE, TYPE_STRING));
		properties.put(AgentContent.CONTENT_TYPE_KEY, Map.of(TYPE, TYPE_STRING));
		properties.put(AgentToolNames.BASE64_KEY, base64);
		result.putAll(object(properties, List.of(AgentContent.FILE_NAME_KEY, AgentContent.CONTENT_TYPE_KEY, AgentToolNames.BASE64_KEY)));
		result.put(DESCRIPTION, "A file: its name, its content type and its bytes as base64, within the upload limits.");
	}

	/**
	 * Makes a schema a file as {@value AgentToolNames#GET} answers it: its name, its content type and its size in
	 * bytes, never its bytes.
	 *
	 * @param result the schema to fill; never {@code null}
	 */
	private static void file(@Nonnull Map<String, Object> result) {
		Map<String, Object> properties = new LinkedHashMap<>();
		properties.put(AgentContent.FILE_NAME_KEY, Map.of(TYPE, TYPE_STRING));
		properties.put(AgentContent.CONTENT_TYPE_KEY, Map.of(TYPE, TYPE_STRING));
		properties.put(AgentContent.SIZE_KEY, Map.of(TYPE, TYPE_INTEGER, JsonSchemas.MINIMUM, Integer.valueOf(0)));
		result.putAll(object(properties, List.of(AgentContent.FILE_NAME_KEY, AgentContent.CONTENT_TYPE_KEY, AgentContent.SIZE_KEY)));
		result.put(DESCRIPTION, "A file: its name, its content type and its size in bytes.");
	}

	/**
	 * Returns the values of an enumeration or a constant domain, as codes with their descriptions.
	 *
	 * @param customer the customer; never {@code null}
	 * @param shape the attribute's shape; never {@code null}
	 * @return the values, or {@code null} for an attribute that is neither
	 */
	private static @Nullable List<Map<String, Object>> values(@Nonnull Customer customer, @Nonnull Shape shape) {
		Attribute attribute = shape.attribute();
		Document document = shape.document();
		if ((document == null) ||
				((attribute.getAttributeType() != AttributeType.enumeration) && (attribute.getDomainType() != DomainType.constant))) {
			return null;
		}
		List<DomainValue> domainValues = ((DocumentImpl) document).getDomainValues((CustomerImpl) customer,
																					DomainType.constant,
																					attribute,
																					null,
																					true);
		List<Map<String, Object>> result = new ArrayList<>(domainValues.size());
		for (DomainValue domainValue : domainValues) {
			Map<String, Object> value = new LinkedHashMap<>(4);
			value.put(AgentToolNames.CODE_KEY, domainValue.getCode());
			value.put(AgentToolNames.DESCRIPTION_KEY, domainValue.getLocalisedDescription());
			result.add(value);
		}
		return result;
	}

	/**
	 * Returns the {@value AgentToolNames#X_SKYVE_KEY} object of an input or output: its attribute type, its domain
	 * type with the values of an enumeration or constant domain, its related document and the binding that shows one,
	 * and a bound one's attribute.
	 *
	 * @param user the user; never {@code null}
	 * @param shape its shape; never {@code null}
	 * @return a new object; never {@code null}
	 */
	private static @Nonnull Map<String, Object> skyve(@Nonnull User user, @Nonnull Shape shape) {
		Attribute attribute = shape.attribute();
		AttributeType type = attribute.getAttributeType();
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(TYPE, type.name());
		DomainType domainType = attribute.getDomainType();
		if (domainType != null) {
			result.put(DOMAIN, domainType.name());
		}
		List<Map<String, Object>> values = values(user.getCustomer(), shape);
		if (values != null) {
			result.put(AgentToolNames.VALUES_KEY, values);
		}
		if ((type == AttributeType.association) || (type == AttributeType.collection)) {
			String related = related(user, shape);
			if (related != null) {
				result.put(AgentToolNames.DOCUMENT_KEY, related);
			}
		}
		if (type == AttributeType.association) {
			result.put(DISPLAY_BINDING, Bean.BIZ_KEY);
		}
		Document document = shape.document();
		if (document != null) {
			result.put(ATTRIBUTE, document.getOwningModuleName() + '.' + document.getName() + '.' + attribute.getName());
		}
		return result;
	}

	/**
	 * Returns the document a relation names, as {@code <module>.<document>}, when the user can open it.
	 *
	 * @param user the user; never {@code null}
	 * @param shape the relation's shape; never {@code null}
	 * @return the document's module and name, or {@code null} for a document the user cannot open
	 */
	private static @Nullable String related(@Nonnull User user, @Nonnull Shape shape) {
		Document related = elementDocument(user.getCustomer(), shape);
		return AgentDiscovery.canOpen(user, related) ? related.getOwningModuleName() + '.' + related.getName() : null;
	}

	/**
	 * Returns the title of an input or output: its label, else its attribute's display name, else its name.
	 *
	 * @param label its label, or {@code null}
	 * @param shape its shape; never {@code null}
	 * @param name its name; never {@code null}
	 * @return the title; never {@code null}
	 */
	private static @Nonnull String title(@Nullable String label, @Nonnull Shape shape, @Nonnull String name) {
		if (label != null) {
			return label;
		}
		return (shape.document() == null) ? name : shape.attribute().getLocalisedDisplayName();
	}

	/**
	 * Returns an input's or output's help, else what its attribute says it is.
	 *
	 * @param help the help it gives, or {@code null}
	 * @param shape its shape; never {@code null}
	 * @return the description, or {@code null} for none
	 */
	private static @Nullable String helpOr(@Nullable String help, @Nonnull Shape shape) {
		return (help == null) ? description(shape) : help;
	}

	/**
	 * Returns what a bound input's or output's attribute says it is.
	 *
	 * @param shape its shape; never {@code null}
	 * @return the attribute's description, or {@code null} for a typed one or an attribute with none
	 */
	private static @Nullable String description(@Nonnull Shape shape) {
		return (shape.document() == null) ? null : shape.attribute().getLocalisedDescription();
	}

	/**
	 * Puts a description before the one a schema has, if any.
	 *
	 * @param schema the schema; never {@code null}
	 * @param description the description, or {@code null} for none
	 */
	private static void putDescription(@Nonnull Map<String, Object> schema, @Nullable String description) {
		if (description != null) {
			Object typeNote = schema.get(DESCRIPTION);
			schema.put(DESCRIPTION, (typeNote == null) ? description : description + ' ' + typeNote);
		}
	}
}
