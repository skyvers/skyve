package org.skyve.impl.bind;

import java.beans.PropertyDescriptor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import org.apache.commons.beanutils.PropertyUtils;
import org.apache.commons.lang3.StringUtils;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.util.ExpressionEvaluator;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELClass;
import jakarta.el.ELContext;
import jakarta.el.ELException;
import jakarta.el.ELManager;
import jakarta.el.ELProcessor;
import jakarta.el.ELResolver;
import jakarta.el.FunctionMapper;
import jakarta.el.ImportHandler;
import jakarta.el.ValueExpression;
import jakarta.el.VariableMapper;

/**
 * Evaluates Skyve EL expressions against bean, user, and stash contexts.
 *
 * <p>The evaluator supports runtime evaluation, validation-time type checking,
 * and completion hints for expression authoring.
 *
 * <p>Complexity: completion is linear in the number of known expression prefixes
 * and candidate members on the resolved type.
 */
public class ELExpressionEvaluator extends ExpressionEvaluator {
	/**
	 * Expression prefix used for validation-time EL evaluation.
	 */
	public static final String EL_PREFIX = "el";

	/**
	 * Expression prefix used for runtime EL evaluation.
	 */
	public static final String RTEL_PREFIX = "rtel";

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(ELExpressionEvaluator.class);
	static final String BEAN_VARIABLE = "bean";
	static final String USER_VARIABLE = "user";
	static final String STASH_VARIABLE = "stash";

	private static final Map<String, Method> FIXED_FUNCTIONS = fixedFunctions();
	private static final BindingELResolver BINDING_RESOLVER = new BindingELResolver();

	/**
	 * The bean class's own enumerations, which an expression evaluated against it can name, keyed by
	 * simple name (see {@link #enumBeans(Class)}). ClassValue does not pin redeployed class loaders.
	 */
	static final ClassValue<Map<String, ELClass>> ENUM_BEANS = new ClassValue<>() {
		@Override
		protected @Nonnull Map<String, ELClass> computeValue(@SuppressWarnings("null") @Nonnull Class<?> type) {
			return enumBeans(type);
		}
	};

	/**
	 * The enumerations of related documents that an expression evaluated against a bean class has
	 * named, keyed by customer name and then simple name, as a customer's classes can declare an
	 * enum class of their own. They are added as expressions name them; only names that resolved are
	 * kept, so each map is bounded by the enumerations that can be reached. Nothing is kept in dev
	 * mode, or for a dynamic bean, whose class documents share.
	 * ClassValue does not pin redeployed class loaders.
	 */
	static final ClassValue<Map<String, Map<String, ELClass>>> RELATED_ENUM_BEANS = new ClassValue<>() {
		@Override
		protected @Nonnull Map<String, Map<String, ELClass>> computeValue(@SuppressWarnings("null") @Nonnull Class<?> type) {
			return new ConcurrentHashMap<>();
		}
	};

	/** Keeps evaluation state local while resolving fixed functions from the shared mapper. */
	private static final class FunctionContext extends ELContext {
		private final ELResolver resolver;
		private final VariableMapper variables;
		private Map<String, Method> localFunctions;
		private final FunctionMapper functions = new FunctionMapper() {
			@Override
			public @Nullable Method resolveFunction(@SuppressWarnings("null") @Nonnull String prefix,
													@SuppressWarnings("null") @Nonnull String localName) {
				String key = prefix + ':' + localName;
				Method result = (localFunctions == null) ? null : localFunctions.get(key);
				return (result == null) ? FIXED_FUNCTIONS.get(key) : result;
			}

			@Override
			public void mapFunction(@SuppressWarnings("null") @Nonnull String prefix,
									@SuppressWarnings("null") @Nonnull String localName,
									@Nullable Method method) {
				if (localFunctions == null) {
					localFunctions = new HashMap<>();
				}
				localFunctions.put(prefix + ':' + localName, method);
			}
		};

		private FunctionContext(@Nonnull ELContext original) {
			resolver = original.getELResolver();
			variables = original.getVariableMapper();
		}

		@Override
		public @Nonnull ELResolver getELResolver() {
			return resolver;
		}

		@Override
		public @Nonnull FunctionMapper getFunctionMapper() {
			return functions;
		}

		@Override
		public @Nonnull VariableMapper getVariableMapper() {
			return variables;
		}
	}

	/**
	 * Evaluates an expression whose text comes from data within a processor's context, with every resolution
	 * restricted by a {@link DataELResolver}. The functions, variables and imports are the processor's.
	 *
	 * <p>Threading: not thread-safe; one instance belongs to one evaluation of one expression.
	 */
	private static final class DataContext extends ELContext {
		private final ELContext context;
		private final ELResolver resolver;

		/**
		 * Creates the context.
		 *
		 * @param context	the processor's context
		 * @param expression	the expression to be evaluated, for refusal messages
		 * @param validation	{@code true} when the processor's beans are typed placeholders
		 */
		private DataContext(@Nonnull ELContext context, @Nonnull String expression, boolean validation) {
			this(context, new DataELResolver(context.getELResolver(), expression, validation));
		}

		/**
		 * Creates the context of the task mode, whose resolver resolves the names itself and adds the task rules.
		 *
		 * @param context	the task processor's context
		 * @param expression	the expression to be evaluated, for refusal messages
		 * @param names	{@code bean} and the task's inputs and variables, as values, or typed placeholders to validate
		 * @param customer	the customer whose metadata types {@code bean} when validating, or {@code null} at run time
		 */
		private DataContext(@Nonnull ELContext context,
							@Nonnull String expression,
							@Nonnull Map<String, Object> names,
							@Nullable Customer customer) {
			this(context, new DataELResolver(context.getELResolver(), expression, names, customer));
		}

		/**
		 * Creates the context with its resolver.
		 *
		 * @param context	the processor's context
		 * @param resolver	the resolver that restricts the processor's
		 */
		private DataContext(@Nonnull ELContext context, @Nonnull DataELResolver resolver) {
			this.context = context;
			this.resolver = resolver;
			setLocale(context.getLocale());
		}

		@Override
		public @Nonnull ELResolver getELResolver() {
			return resolver;
		}

		@Override
		public @Nonnull FunctionMapper getFunctionMapper() {
			return context.getFunctionMapper();
		}

		@Override
		public @Nonnull VariableMapper getVariableMapper() {
			return context.getVariableMapper();
		}

		@Override
		public @Nonnull ImportHandler getImportHandler() {
			return context.getImportHandler();
		}
	}

	/** The EL operator of a lambda expression. */
	private static final String LAMBDA_OPERATOR = "->";
	/** The EL operator that separates statements, refused in the task mode. */
	private static final String SEMICOLON = ";";
	/** The start of a nested deferred or immediate expression, and the brace that ends one. */
	private static final String DOLLAR_BRACE = "${";
	private static final String HASH_BRACE = "#{";
	private static final String CLOSING_BRACE = "}";

	// Regex expressions to find the start of an EL expression
	private static final String[] COMMENCING_REGEX_TOKENS = new String[] {BEAN_VARIABLE + "\\s*\\.",
																		"user\\s*\\.",
																		"stash\\s*\\[",
																		"stash\\s*\\.",
																		"newDateOnly\\s*\\(\\s*\\)",
																		"newDateOnlyFromMillis\\s*\\(",
																		"newDateOnlyFromDate\\s*\\(",
																		"newDateOnlyFromSerializedForm\\s*\\(",
																		"newDateOnlyFromLocalDate\\s*\\(",
																		"newDateOnlyFromLocalDateTime\\s*\\(",
																		"newDateTime\\s*\\(\\s*\\)",
																		"newDateTimeFromMillis\\s*\\(",
																		"newDateTimeFromDate\\s*\\(",
																		"newDateTimeFromSerializedForm\\s*\\(",
																		"newDateTimeFromLocalDate\\s*\\(",
																		"newDateTimeFromLocalDateTime\\s*\\(",
																		"newTimeOnly\\s*\\(\\s*\\)",
																		"newTimeOnlyFromMillis\\s*\\(",
																		"newTimeOnlyFromDate\\s*\\(",
																		"newTimeOnlyFromComponents\\s*\\(",
																		"newTimeOnlyFromSerializedForm\\s*\\(",
																		"newTimeOnlyFromLocalTime\\s*\\(",
																		"newTimeOnlyFromLocalDateTime\\s*\\(",
																		"newTimestamp\\s*\\(\\s*\\)",
																		"newTimestampFromMillis\\s*\\(",
																		"newTimestampFromDate\\s*\\(",
																		"newTimestampFromSerializedForm\\s*\\(",
																		"newTimestampFromLocalDate\\s*\\(",
																		"newTimestampFromLocalDateTime\\s*\\(",
																		"newDecimal2\\s*\\(",
																		"newDecimal2FromBigDecimal\\s*\\(",
																		"newDecimal2FromDecimal\\s*\\(",
																		"newDecimal2FromString\\s*\\(",
																		"newDecimal5\\s*\\(",
																		"newDecimal5FromBigDecimal\\s*\\(",
																		"newDecimal5FromDecimal\\s*\\(",
																		"newDecimal5FromString\\s*\\(",
																		"newDecimal10\\s*\\(",
																		"newDecimal10FromBigDecimal\\s*\\(",
																		"newDecimal10FromDecimal\\s*\\(",
																		"newDecimal10FromString\\s*\\(",
																		"newOptimisticLock\\s*\\(",
																		"newOptimisticLockFromString\\s*\\(",
																		"newGeometry\\s*\\("};

	// Completes used when we know we are not continuing an expression (with '.' or '[')
	private static final String[] COMMENCING_COMPLETES = new String[] {"empty",
																		"concat(",
																		BEAN_VARIABLE,
																		USER_VARIABLE,
																		STASH_VARIABLE,
																		"newDateOnly()",
																		"newDateOnlyFromMillis(",
																		"newDateOnlyFromDate(",
																		"newDateOnlyFromSerializedForm(",
																		"newDateOnlyFromLocalDate(",
																		"newDateOnlyFromLocalDateTime(",
																		"newDateTime()",
																		"newDateTimeFromMillis(",
																		"newDateTimeFromDate(",
																		"newDateTimeFromSerializedForm(",
																		"newDateTimeFromLocalDate(",
																		"newDateTimeFromLocalDateTime(",
																		"newTimeOnly()",
																		"newTimeOnlyFromMillis(",
																		"newTimeOnlyFromDate(",
																		"newTimeOnlyFromComponents(",
																		"newTimeOnlyFromSerializedForm(",
																		"newTimeOnlyFromLocalTime(",
																		"newTimeOnlyFromLocalDateTime(",
																		"newTimestamp()",
																		"newTimestampFromMillis(",
																		"newTimestampFromDate(",
																		"newTimestampFromSerializedForm(",
																		"newTimestampFromLocalDate(",
																		"newTimestampFromLocalDateTime(",
																		"newDecimal2(",
																		"newDecimal2FromBigDecimal(",
																		"newDecimal2FromDecimal(",
																		"newDecimal2FromString(",
																		"newDecimal5(",
																		"newDecimal5FromBigDecimal(",
																		"newDecimal5FromDecimal(",
																		"newDecimal5FromString(",
																		"newDecimal10(",
																		"newDecimal10FromBigDecimal(",
																		"newDecimal10FromDecimal(",
																		"newDecimal10FromString(",
																		"newOptimisticLock(",
																		"newOptimisticLockFromString(",
																		"newGeometry("};

	private boolean typesafe = false;
	
	/**
	 * Creates an EL evaluator.
	 *
	 * @param typesafe {@code true} to enable validation against the supplied metadata context
	 */
	public ELExpressionEvaluator(boolean typesafe) {
		this.typesafe = typesafe;
	}

	/**
	 * Evaluates the expression against the current EL context.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param bean the bean used as the EL {@code bean} variable; may be {@code null}
	 * @return the evaluated value, or {@code null} when the expression resolves to null
	 */
	@Override
	public @Nullable Object evaluateWithoutPrefixOrSuffix(@Nonnull String expression, @Nullable Bean bean) {
		return newSkyveEvaluationProcessor(bean).eval(expression);
	}

	/**
	 * Formats the evaluated expression for display.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param bean the bean used as the EL {@code bean} variable; may be {@code null}
	 * @return the display text derived from the evaluated value
	 */
	@Override
	public @Nonnull String formatWithoutPrefixOrSuffix(@Nonnull String expression, @Nullable Bean bean) {
		return BindUtil.toDisplay(CORE.getCustomer(), evaluateWithoutPrefixOrSuffix(expression, bean));
	}
	
	/**
	 * Validates a type-safe EL expression against the supplied metadata context.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param returnType the required result type, or {@code null} when unconstrained
	 * @param customer the customer metadata context
	 * @param module the module metadata context
	 * @param document the document metadata context
	 * @return a validation message when the expression is malformed or the result type is incompatible;
	 *         otherwise {@code null}
	 */
	@Override
	public @Nullable String validateWithoutPrefixOrSuffix(@Nonnull String expression,
																@Nullable Class<?> returnType,
																@Nullable Customer customer,
																@Nullable Module module,
																@Nullable Document document) {
		return validateTypesafe(expression, returnType, customer, document, false);
	}

	/**
	 * Evaluates an expression whose text comes from data, refusing the forms that {@link DataELResolver} refuses.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param bean the bean used as the EL {@code bean} variable; may be {@code null}
	 * @return the evaluated value, or {@code null} when the expression resolves to null
	 * @throws RefusedExpressionException when the expression uses a refused form
	 */
	@Override
	public @Nullable Object evaluateDataWithoutPrefixOrSuffix(@Nonnull String expression, @Nullable Bean bean) {
		return evaluateData(newSkyveEvaluationProcessor(bean), expression, false);
	}

	/**
	 * Formats an expression whose text comes from data for display, refusing the forms that {@link DataELResolver} refuses.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param bean the bean used as the EL {@code bean} variable; may be {@code null}
	 * @return the display text derived from the evaluated value
	 * @throws RefusedExpressionException when the expression uses a refused form
	 */
	@Override
	public @Nonnull String formatDataWithoutPrefixOrSuffix(@Nonnull String expression, @Nullable Bean bean) {
		return BindUtil.toDisplay(CORE.getCustomer(), evaluateDataWithoutPrefixOrSuffix(expression, bean));
	}

	/**
	 * Validates an expression whose text comes from data, a refused form being an error.
	 *
	 * <p>With a document, an {@code el} expression is validated against it as {@link #validateWithoutPrefixOrSuffix}
	 * does. Without one, and always for {@code rtel}, which is not typed, the expression is evaluated against
	 * placeholders of unknown type, so only a syntax error or a refused form is an error. A call on the bean itself is
	 * refused, but a call on one of its properties, of unknown type, or a name that only a document could resolve, is
	 * checked when the expression is evaluated.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param returnType the required result type, or {@code null} when unconstrained; used only with a document
	 * @param customer the customer metadata context
	 * @param module the module metadata context
	 * @param document the document metadata context, or {@code null} to check without types
	 * @return the error, or {@code null} when the expression is valid
	 */
	@Override
	public @Nullable String validateDataWithoutPrefixOrSuffix(@Nonnull String expression,
																@Nullable Class<?> returnType,
																@Nullable Customer customer,
																@Nullable Module module,
																@Nullable Document document) {
		if (typesafe && (document != null)) {
			return validateTypesafe(expression, returnType, customer, document, true);
		}

		ELProcessor processor = newSkyveValidationProcessor(customer, null);
		processor.defineBean(BEAN_VARIABLE, Bean.class); // a bean of unknown document
		ELContext context = new DataContext(processor.getELManager().getELContext(), expression, true);
		ValueExpression value;
		try {
			refuseUnboundedText(expression);
			value = ELManager.getExpressionFactory().createValueExpression(context, "${" + expression + '}', Object.class);
		}
		catch (RefusedExpressionException e) {
			return e.getReason();
		}
		catch (ELException e) {
			return expression + " is malformed: " + e.getMessage();
		}
		try {
			value.getValue(context);
		}
		catch (RefusedExpressionException e) {
			return e.getReason();
		}
		catch (@SuppressWarnings("unused") ELException e) {
			// Without types, a property or method not found is one that only evaluation against a real bean can decide
		}
		return null;
	}

	/**
	 * Validates a type-safe EL expression by evaluating it against typed placeholders; an {@code rtel} expression,
	 * which is not type-safe, is not validated.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param returnType the required result type, or {@code null} when unconstrained
	 * @param customer the customer metadata context
	 * @param document the document metadata context; without one, {@code bean} is not defined
	 * @param data {@code true} when the expression text comes from data, so that a refused form is an error
	 * @return a validation message when the expression is malformed, refused or of an incompatible type;
	 *         otherwise {@code null}
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private @Nullable String validateTypesafe(@Nonnull String expression,
												@Nullable Class<?> returnType,
												@Nullable Customer customer,
												@Nullable Document document,
												boolean data) {
		String result = null;

		if (typesafe) {
			try {
				// type-safe (el) starts with the document, if no document, no bean defined in the context
				ELProcessor elp = newSkyveValidationProcessor(customer, document);
				Object evaluation = data ? evaluateData(elp, expression, true) : elp.eval(expression);
				if (returnType != null) {
					Class<?> type = null;
					if (evaluation instanceof DocumentImpl evaluationDocument) {
						// Only reachable with a document, which newSkyveValidationProcessor() requires a customer for
						if (customer == null) {
							throw new IllegalStateException("Cannot resolve a document bean class without a customer");
						}
						type = evaluationDocument.getBeanClass(customer);
					}
					else if (evaluation instanceof Class<?> evaluationClass) {
						type = evaluationClass;
					}
					else if (evaluation != null) {
						type = evaluation.getClass();
					}
					if ((type != null) && (! returnType.isAssignableFrom(type))) {
						result = expression + " returns an instance of type " + type +
								" that is incompatible with required return type of " + returnType;
					}
				}
			}
			catch (RefusedExpressionException e) {
				// expected for refused text from data, so not logged
				result = e.getReason();
			}
			catch (Exception e) {
				LOGGER.error(e.getMessage(), e);
				result = e.getMessage();
				if (result == null) {
					result = expression + " is malformed and caused an exception " + e.getClass();
				}
			}
		}
		
		return result;
	}
	
	/**
	 * Completes the expression fragment using the current EL context.
	 *
	 * @param fragment the partial expression being authored
	 * @param customer the customer metadata context; may be {@code null} when no document is resolved
	 * @param module the module metadata context
	 * @param document the document metadata context
	 * @return matching completion candidates in the order they were discovered
	 */
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public @Nonnull List<String> completeWithoutPrefixOrSuffix(@Nullable String fragment,
																@Nonnull Customer customer,
																@Nonnull Module module,
																@Nonnull Document document) {
		List<String> result = new ArrayList<>();
		
		String input = (fragment == null) ? "" : fragment;

		// Used to determine if we are continuing an expression or commencing one
		int lastDotIndex = input.lastIndexOf('.');
		int lastOpeningSquareBraceIndex = input.lastIndexOf('[');
		int lastClosingSquareBraceIndex = input.lastIndexOf(']');
		int lastDelimiterIndex = Math.max(lastDotIndex, Math.max(lastOpeningSquareBraceIndex, lastClosingSquareBraceIndex));
		
		if (lastDelimiterIndex > 0) { // potentially continuing an expression
			// Determine the closest commencing token to the last delimiter
			int lastCommencingTokenIndex = -1;
			for (String commencingToken : COMMENCING_REGEX_TOKENS) {
				int index = Util.lastIndexOfRegEx(input, commencingToken);
				if (index > lastCommencingTokenIndex) {
					lastCommencingTokenIndex = index;
				}
			}

			// If we have an expression currently being authored
			if ((lastCommencingTokenIndex >= 0) && (lastCommencingTokenIndex < lastDelimiterIndex)) {
				String lastExpression = input.substring(lastCommencingTokenIndex,
															(lastDelimiterIndex == lastClosingSquareBraceIndex) ?
																lastDelimiterIndex + 1 :
																lastDelimiterIndex);
				try {
					// Evaluate the penultimate expression, as data: the fragment is typed by a user
					ELProcessor elp = newSkyveValidationProcessor(customer, document);
					Object lastEvaluation = evaluateData(elp, lastExpression, true);
					if (lastEvaluation != null) { // valid penultimate expression
						String baseExpression = null;
						// We are continuing the expression with a dot operator
						if (lastDelimiterIndex == lastDotIndex) {
							baseExpression = input.substring(0, lastDotIndex) + '.';
							// The bit after the dot - there may be nothing
							String simpleBindingFragment = (lastDelimiterIndex == (input.length() - 1)) ? 
																null : 
																input.substring(lastDelimiterIndex + 1);
							// There is either nothing after the last dot or alphanumeric (a property name)
							if ((simpleBindingFragment == null) || StringUtils.isAlphanumeric(simpleBindingFragment)) {
								// Set below to determine methods and bean properties
								Class<?> lastEvaluationClass = null;
								// Add document attributes and conditions if applicable
								if (lastEvaluation instanceof DocumentImpl lastEvaluationDocument) {
									MetaDataExpressionEvaluator.addAttributesAndConditions(baseExpression,
																							simpleBindingFragment,
																							customer,
																							document,
																							result);
									lastEvaluationClass = lastEvaluationDocument.getBeanClass(customer);
								}
								else if (lastEvaluation instanceof Class<?> lastEvaluationType) {
									lastEvaluationClass = lastEvaluationType;
								}
								else {
									lastEvaluationClass = lastEvaluation.getClass();
								}
								
								// If we have a class from the penultimate expression evaluation
								// Add any missing bean properties not covered by document attributes and conditions 
								for (PropertyDescriptor d : PropertyUtils.getPropertyDescriptors(lastEvaluationClass)) {
									String e = baseExpression + d.getName();
									if (e.startsWith(input) && (! result.contains(e))) {
										result.add(e);
									}
								}

								// Add any methods found - close the round function braces if no arguments are required
								for (Method m : lastEvaluationClass.getMethods()) {
									String e = baseExpression + m.getName() + '(';
									if (m.getParameterTypes().length == 0) {
										e += ')';
										if (e.startsWith(input)) {
											result.add(e);
										}
									}
									else {
										// If we have a completed function with opening brace, complete with commencing EL,
										if (e.equals(input)) {
											for (String commencingComplete : COMMENCING_COMPLETES) {
												result.add(e + commencingComplete);
											}
										}
										// otherwise complete the function expression
										else if (e.startsWith(input)) {
											result.add(e);
										}
									}
								}
							}
							else { // not an alphanumeric property name after the dot - commence a new expression
								newExpression(input, result);
							}
						}
						// If we have open square brace (array or map notation)
						else if (lastDelimiterIndex == lastOpeningSquareBraceIndex) {
							baseExpression = input.substring(0, lastOpeningSquareBraceIndex);
							// if a list, complete with generic array notation
							if (lastEvaluation instanceof List<?>) {
								result.add(baseExpression + "[0]");
								result.add(baseExpression + "[1]");
								result.add(baseExpression + "[2]");
								result.add(baseExpression + "[3]");
								result.add(baseExpression + "[4]");
								result.add(baseExpression + "[5]");
								result.add(baseExpression + "[6]");
								result.add(baseExpression + "[7]");
								result.add(baseExpression + "[8]");
								result.add(baseExpression + "[9]");
							}
							// if a map, start EL map key notation
							else if ((lastEvaluation instanceof Class<?> lastEvaluationType) &&
										Map.class.isAssignableFrom(lastEvaluationType)) {
								result.add(baseExpression + "['");
							}
						}
						// not continuing an expression - commence a new expression
						else {
							newExpression(input, result);
						}
					}
				}
				catch (@SuppressWarnings("unused") RefusedExpressionException e) {
					// a refused penultimate expression has no completions
				}
				catch (Exception e) {
				    LOGGER.warn("{} is malformed and caused exception {} :- {}", input, e.getClass(), e.getMessage());
				}
			}
			else { // ending an expression chain
				newExpression(input, result);
			}
		}
		else { // no last delimiter
			newExpression(input, result);
		}

		return result;
	}
	
	/**
	 * Commence a new expression, if the expression has not just been closed ']' or ')'.
	 * Count backwards along the input chars for alphanumeric commencing expression to search on.
	 * @param input
	 * @param completions
	 */
	private static void newExpression(@Nonnull String input, @Nonnull List<String> completions) {
		int i = input.length();
		char lastChar = input.isEmpty() ? '\0' : input.charAt(i - 1);
		if (lastChar != ']' && lastChar != ')') {
			while ((i > 0) && Character.isLetterOrDigit(input.charAt(i - 1))) {
				i--;
			}
			String match = input.substring(i);
			boolean matchEmpty = match.isEmpty();
			String prefix = input.substring(0, i);
			for (String commencingComplete : COMMENCING_COMPLETES) {
				if (matchEmpty || commencingComplete.startsWith(match)) {
					completions.add(prefix + commencingComplete);
				}
			}
		}
	}
	
	/**
	 * Prefixes every reference to the {@code bean} variable in the expression with the supplied binding path.
	 *
	 * <p>The expression is scanned, so only the {@code bean} identifier itself is
	 * rewritten, whatever follows it: {@code bean.x} becomes {@code bean.binding.x}, {@code bean['x']}
	 * becomes {@code bean.binding['x']} and a bare {@code bean} becomes {@code bean.binding}.
	 * String literals are left alone, as are identifiers that merely contain {@code bean},
	 * a property called {@code bean} ({@code stash.bean}) and a function called {@code bean}.
	 *
	 * <p>A lambda parameter called {@code bean} is not recognised and is rewritten like the variable.
	 *
	 * @param expression the expression buffer to mutate
	 * @param binding the binding path to insert after each {@code bean} reference
	 */
	@Override
	public void prefixBindingWithoutPrefixOrSuffix(@Nonnull StringBuilder expression, @Nonnull String binding) {
		int i = 0;
		while (i < expression.length()) {
			char c = expression.charAt(i);
			if ((c == '\'') || (c == '"')) {
				i = endOfStringLiteral(expression, i);
			}
			else if (Character.isJavaIdentifierPart(c)) {
				int start = i;
				do {
					i++;
				}
				while ((i < expression.length()) && Character.isJavaIdentifierPart(expression.charAt(i)));
				if (isBeanReference(expression, start, i)) {
					expression.insert(i, binding).insert(i, '.');
					i += binding.length() + 1;
				}
			}
			else {
				i++;
			}
		}
	}

	/**
	 * Finds the end of the string literal that opens at the given index.
	 *
	 * @param expression the expression being scanned
	 * @param start the index of the opening quote
	 * @return the index after the closing quote, or the expression length when the literal is not closed
	 */
	static int endOfStringLiteral(@Nonnull CharSequence expression, int start) {
		char quote = expression.charAt(start);
		int length = expression.length();
		int i = start + 1;
		while (i < length) {
			char c = expression.charAt(i);
			if (c == '\\') { // skip the escaped character
				i += 2;
			}
			else if (c == quote) {
				return i + 1;
			}
			else {
				i++;
			}
		}
		return length;
	}

	/**
	 * Determines whether the word between the given indices is a reference to the {@code bean} variable.
	 *
	 * @param expression the expression being scanned
	 * @param start the index of the first character of the word
	 * @param end the index after the last character of the word
	 * @return {@code true} if the word is {@code bean}, is not a property of something else and is not a function name
	 */
	private static boolean isBeanReference(@Nonnull CharSequence expression, int start, int end) {
		if (((end - start) != BEAN_VARIABLE.length()) || (! BEAN_VARIABLE.contentEquals(expression.subSequence(start, end)))) {
			return false;
		}
		// a property of something else - x.bean
		int i = start - 1;
		while ((i >= 0) && Character.isWhitespace(expression.charAt(i))) {
			i--;
		}
		if ((i >= 0) && (expression.charAt(i) == '.')) {
			return false;
		}
		// a function - bean(...)
		i = end;
		int length = expression.length();
		while ((i < length) && Character.isWhitespace(expression.charAt(i))) {
			i++;
		}
		return (i >= length) || (expression.charAt(i) != '(');
	}
	
	/**
	 * Creates an EL processor configured for validation against metadata.
	 *
	 * @param customer the customer metadata context; may be {@code null} only when {@code document} is {@code null}
	 * @param document the document metadata context; may be {@code null}
	 * @return a configured processor with Skyve EL functions and validation resolvers
	 * @throws IllegalArgumentException if {@code document} is given without a {@code customer}
	 */
	public static @Nonnull ELProcessor newSkyveValidationProcessor(@Nullable Customer customer, @Nullable Document document) {
		ELProcessor result = new ELProcessor();
		ELManager manager = result.getELManager();
		manager.setELContext(new FunctionContext(manager.getELContext()));
		result.defineBean(USER_VARIABLE, UserImpl.class);
		result.defineBean(STASH_VARIABLE, Map.class);
		manager.importClass(Decimal2.class.getCanonicalName());
		manager.importClass(Decimal5.class.getCanonicalName());
		manager.importClass(Decimal10.class.getCanonicalName());
		if (document != null) {
			if (customer == null) {
				throw new IllegalArgumentException("A customer is required to validate against a document");
			}
			result.defineBean(BEAN_VARIABLE, document);
			Set<String> localEnumNames = defineEnumBeans(result, customer, document);
			manager.addELResolver(new ValidationEnumELResolver(localEnumNames, customer, document));
		}
		manager.addELResolver(new ValidationELResolver(customer));
		return result;
	}
	
	/**
	 * Binds the document's static enumerations by simple name, using the generated enum class when it can be
	 * loaded and the enumeration metadata otherwise (during domain generation, before the class exists).
	 * Locally declared enums take precedence over imported enums with the same simple name.
	 *
	 * @param processor the validation processor to define the enum beans on
	 * @param customer the customer metadata context
	 * @param document the document whose attributes declare the enumerations
	 * @return the simple names that were bound
	 */
	private static @Nonnull Set<String> defineEnumBeans(@Nonnull ELProcessor processor, @Nonnull Customer customer, @Nonnull Document document) {
		Set<String> boundNames = new HashSet<>();
		for (Enumeration enumeration : staticEnumerations(customer, document)) {
			String name = enumeration.toJavaIdentifier();
			if (boundNames.add(name)) {
				processor.defineBean(name, enumBean(customer, enumeration));
			}
		}
		return boundNames;
	}

	/**
	 * Determines what an enumeration name evaluates to during validation.
	 *
	 * @param customer the customer metadata context
	 * @param enumeration the enumeration metadata
	 * @return the generated enum class when it can be loaded, and the enumeration metadata otherwise
	 * 			(during domain generation, before the class exists)
	 */
	private static @Nonnull Object enumBean(@Nonnull Customer customer, @Nonnull Enumeration enumeration) {
		Class<?> enumClass = loadEnumClass(customer, enumeration);
		return (enumClass == null) ? enumeration : new ELClass(enumClass);
	}

	/**
	 * Finds the static enumeration with the given simple name that is declared closest to a document,
	 * amongst the documents it is related to.
	 *
	 * <p>The documents are searched breadth first along associations, collections and inverses,
	 * including inherited ones, so an enumeration one relation away is found before one two relations away.
	 * The document's own enumerations are not considered; they are bound by name already.
	 *
	 * <p>Complexity: visits each reachable document at most once, and stops at the first distance with a match.
	 *
	 * @param customer the customer metadata context
	 * @param document the document to search from
	 * @param name the simple name of the enumeration
	 * @return the enumeration, or {@code null} if no related document declares one of that name
	 * @throws MetaDataException if different enumerations of that name are declared at the closest distance
	 */
	static @Nullable Enumeration relatedEnumeration(@Nonnull Customer customer, @Nonnull Document document, @Nonnull String name) {
		Set<String> visited = new HashSet<>();
		visited.add(qualifiedName(document));
		List<Document> level = relatedDocuments(customer, List.of(document), visited);
		while (! level.isEmpty()) {
			Enumeration result = null;
			String resultDocumentName = null;
			for (Document related : level) {
				Enumeration candidate = staticEnumeration(customer, related, name);
				if (candidate != null) {
					if (result == null) {
						result = candidate;
						resultDocumentName = qualifiedName(related);
					}
					else if (! sameEnumClass(customer, result, candidate)) {
						throw new MetaDataException("Enumeration " + name + " is ambiguous for document " + qualifiedName(document) +
														" as it is declared by both " + resultDocumentName + " and " + qualifiedName(related) +
														", which are equally closely related to it");
					}
				}
			}
			if (result != null) {
				return result;
			}
			level = relatedDocuments(customer, level, visited);
		}
		return null;
	}

	/**
	 * Lists the documents that the given documents are related to and that have not been visited yet.
	 *
	 * @param customer the customer metadata context
	 * @param documents the documents whose relations, including inherited ones, are to be followed
	 * @param visited the qualified names of the documents already visited, which is added to
	 * @return the related documents, in the order their relations are declared
	 */
	private static @Nonnull List<Document> relatedDocuments(@Nonnull Customer customer, @Nonnull List<Document> documents, @Nonnull Set<String> visited) {
		List<Document> result = new ArrayList<>();
		for (Document document : documents) {
			for (Document current = document; current != null; current = baseDocument(customer, current)) {
				addRelatedDocuments(customer, current, visited, result);
			}
		}
		return result;
	}

	/**
	 * Adds the documents that a document's own relations target and that have not been visited yet.
	 * A relation names its document within the module of the document that declares it.
	 */
	private static void addRelatedDocuments(@Nonnull Customer customer, @Nonnull Document document, @Nonnull Set<String> visited, @Nonnull List<Document> related) {
		Module module = customer.getModule(document.getOwningModuleName());
		for (Attribute attribute : document.getAttributes()) {
			if (attribute instanceof Relation relation) {
				Document target = module.getDocument(customer, relation.getDocumentName());
				if (visited.add(qualifiedName(target))) {
					related.add(target);
				}
			}
		}
	}

	/**
	 * Returns the document that a document extends, or {@code null} when it extends none.
	 */
	private static @Nullable Document baseDocument(@Nonnull Customer customer, @Nonnull Document document) {
		Extends inherits = document.getExtends();
		return (inherits == null) ? null : customer.getModule(document.getOwningModuleName()).getDocument(customer, inherits.getDocumentName());
	}

	/**
	 * Finds the document's static enumeration with the given simple name, preferring a local declaration.
	 *
	 * @param customer the customer metadata context
	 * @param document the document whose attributes declare the enumerations
	 * @param name the simple name of the enumeration
	 * @return the enumeration, or {@code null} if the document has none of that name
	 */
	private static @Nullable Enumeration staticEnumeration(@Nonnull Customer customer, @Nonnull Document document, @Nonnull String name) {
		for (Enumeration enumeration : staticEnumerations(customer, document)) {
			if (name.equals(enumeration.toJavaIdentifier())) {
				return enumeration;
			}
		}
		return null;
	}

	/**
	 * Determines whether two enumerations are implemented by the same enum class for a customer. The
	 * classes they load are compared when both can be loaded. Otherwise, as before the domain is
	 * compiled, the names of the hand-coded or vanilla domain classes' enums are compared for both, as a
	 * loaded class can be one a customer's or narrowed document's generated class declares, whose name
	 * differs from the name of the vanilla domain class's enum for the same enumeration.
	 *
	 * <p>While the domain is partly compiled, so that one enumeration's class loads and the other's is
	 * not compiled yet, the names compared can be the same for classes that differ once both are
	 * compiled, such as a customer's own enum and the vanilla one. A real ambiguity can then go
	 * unreported when an expression is validated at generation, and surface at run time.
	 *
	 * @param customer the customer metadata context
	 * @param enumeration the enumeration metadata
	 * @param other the other enumeration metadata
	 * @return true if they are implemented by the same enum class
	 */
	private static boolean sameEnumClass(@Nonnull Customer customer, @Nonnull Enumeration enumeration, @Nonnull Enumeration other) {
		Class<?> enumClass = loadEnumClass(customer, enumeration);
		Class<?> otherEnumClass = loadEnumClass(customer, other);
		if ((enumClass != null) && (otherEnumClass != null)) {
			return enumClass.equals(otherEnumClass);
		}
		return unloadedEnumClassName(enumeration).equals(unloadedEnumClassName(other));
	}

	/**
	 * Names the enum class that implements an enumeration before the domain is compiled: the
	 * hand-coded class, or the vanilla domain class's enum.
	 *
	 * @param enumeration the enumeration metadata
	 * @return the fully qualified name of the hand-coded or generated enum class
	 */
	private static @Nonnull String unloadedEnumClassName(@Nonnull Enumeration enumeration) {
		String result = enumeration.getImplementingEnumClassName();
		if (result == null) {
			result = enumeration.getEncapsulatingClassName() + '$' + enumeration.toJavaIdentifier();
		}
		return result;
	}

	private static @Nonnull String qualifiedName(@Nonnull Document document) {
		return document.getOwningModuleName() + '.' + document.getName();
	}

	/**
	 * Resolves the enumerations of related documents while an expression is validated.
	 */
	private static final class ValidationEnumELResolver extends EnumELResolver {
		private final Customer customer;
		private final Document document;

		private ValidationEnumELResolver(@Nonnull Set<String> localEnumNames, @Nonnull Customer customer, @Nonnull Document document) {
			super(localEnumNames);
			this.customer = customer;
			this.document = document;
		}

		@Override
		@Nullable Object find(@Nonnull String name) {
			Enumeration enumeration = relatedEnumeration(customer, document, name);
			return (enumeration == null) ? null : enumBean(customer, enumeration);
		}
	}

	/**
	 * Resolves enumerations while an expression is evaluated against a bean: the bean class's own,
	 * and those of related documents. A related enumeration that is found is remembered for the
	 * bean's class and the current user's customer, unless that class is one of the framework's
	 * dynamic bean classes, which are shared by every dynamic document.
	 */
	private static final class EvaluationEnumELResolver extends EnumELResolver {
		private final Bean bean;
		private final Map<String, ELClass> ownEnumBeans;
		// the related enumerations remembered for the current user's customer, looked up when first needed
		private Map<String, ELClass> relatedEnumBeans;

		private EvaluationEnumELResolver(@Nonnull Bean bean) {
			super(Set.of());
			this.bean = bean;
			ownEnumBeans = ENUM_BEANS.get(bean.getClass());
		}

		@Override
		@Nullable Object remembered(@Nonnull String name) {
			ELClass result = ownEnumBeans.get(name);
			if (result == null) {
				Map<String, ELClass> related = relatedEnumBeans();
				if (related != null) {
					result = related.get(name);
				}
			}
			return result;
		}

		@Override
		@Nullable Object find(@Nonnull String name) {
			String moduleName = bean.getBizModule();
			String documentName = bean.getBizDocument();
			@SuppressWarnings("null") // EL can evaluate any bean, including ones that name no module or document
			boolean documentUnnamed = (moduleName == null) || (documentName == null);
			if (documentUnnamed) {
				return null;
			}
			Customer customer = CORE.getCustomer();
			Document document = customer.getModule(moduleName).getDocument(customer, documentName);
			Enumeration enumeration = relatedEnumeration(customer, document, name);
			Class<?> enumClass = (enumeration == null) ? null : loadEnumClass(customer, enumeration);
			if (enumClass == null) {
				return null;
			}
			ELClass result = new ELClass(enumClass);
			Map<String, ELClass> related = relatedEnumBeans();
			if (related != null) {
				related.putIfAbsent(name, result);
			}
			return result;
		}

		/**
		 * Returns the related enumerations remembered for the bean's class and the current user's customer.
		 *
		 * @return the map to remember them in, or {@code null} if they are not remembered: in dev mode,
		 * 			where classes can be regenerated and reloaded; for a dynamic bean, including a
		 * 			subclass such as a list model's row, whose class every document of its kind shares;
		 * 			or without a user's customer name
		 */
		private @Nullable Map<String, ELClass> relatedEnumBeans() {
			if (relatedEnumBeans == null) {
				if (UtilImpl.DEV_MODE || (bean instanceof DynamicBean)) {
					return null;
				}
				User user = AbstractPersistence.get().getUser();
				@SuppressWarnings({"null", "java:S2583"}) // a persistence has no user until one is set, whatever getUser() declares
				String customerName = (user == null) ? null : user.getCustomerName();
				if (customerName == null) {
					return null;
				}
				relatedEnumBeans = RELATED_ENUM_BEANS.get(bean.getClass()).computeIfAbsent(customerName, k -> new ConcurrentHashMap<>());
			}
			return relatedEnumBeans;
		}
	}

	/**
	 * Lists the document's static enumerations with locally declared enums ahead of imported ones.
	 *
	 * @param customer the customer metadata context
	 * @param document the document whose attributes declare the enumerations
	 * @return the static enumerations, local declarations first
	 */
	private static @Nonnull List<Enumeration> staticEnumerations(@Nonnull Customer customer, @Nonnull Document document) {
		List<Enumeration> result = new ArrayList<>();
		List<Enumeration> importedEnums = new ArrayList<>();
		for (Attribute attribute : document.getAllAttributes(customer)) {
			if ((attribute instanceof Enumeration enumeration) && (! enumeration.isDynamic())) {
				if ((enumeration.getAttributeRef() == null) && (enumeration.getImplementingEnumClassName() == null)) {
					result.add(enumeration);
				}
				else {
					importedEnums.add(enumeration);
				}
			}
		}
		// Locally declared enums retain their simple names when imported types collide.
		result.addAll(importedEnums);
		return result;
	}

	/**
	 * Loads the generated enum class for the enumeration and customer.
	 *
	 * @param customer the customer metadata context
	 * @param enumeration the enumeration metadata
	 * @return the enum class, or {@code null} if it has not been generated yet
	 */
	private static @Nullable Class<?> loadEnumClass(@Nonnull Customer customer, @Nonnull Enumeration enumeration) {
		try {
			return enumeration.getImplementingType(customer);
		}
		catch (MetaDataException e) {
			if (! Enumeration.isEnumClassLoadingFailure(e)) {
				throw e;
			}
			return null;
		}
	}
	
	/**
	 * Creates an EL processor configured for runtime evaluation.
	 *
	 * @param bean the bean to expose as {@code bean}; may be {@code null}
	 * @return a configured processor with Skyve EL functions and runtime binding resolvers
	 */
	public static @Nonnull ELProcessor newSkyveEvaluationProcessor(@Nullable Bean bean) {
		ELProcessor result = new ELProcessor();
		ELManager manager = result.getELManager();
		manager.setELContext(new FunctionContext(manager.getELContext()));
		manager.addELResolver(BINDING_RESOLVER);
		if (bean != null) {
			manager.defineBean(BEAN_VARIABLE, bean);
			manager.addELResolver(new EvaluationEnumELResolver(bean));
		}
		manager.defineBean(USER_VARIABLE, CORE.getUser());
		manager.defineBean(STASH_VARIABLE, CORE.getStash());
		manager.importClass(Decimal2.class.getCanonicalName());
		manager.importClass(Decimal5.class.getCanonicalName());
		manager.importClass(Decimal10.class.getCanonicalName());
		return result;
	}

	/**
	 * Evaluates an expression whose text comes from data with a processor's beans, functions and imports,
	 * through a {@link DataContext}, so that the forms {@link DataELResolver} refuses throw.
	 *
	 * @param processor the evaluation or validation processor
	 * @param expression the EL expression without prefix or suffix
	 * @param validation {@code true} when the processor is a validation processor, whose beans are typed placeholders
	 * @return the evaluated value, or {@code null} when the expression resolves to null
	 * @throws RefusedExpressionException when the expression uses a refused form
	 */
	private static @Nullable Object evaluateData(@Nonnull ELProcessor processor, @Nonnull String expression, boolean validation) {
		refuseUnboundedText(expression);
		ELContext context = new DataContext(processor.getELManager().getELContext(), expression, validation);
		return ELManager.getExpressionFactory().createValueExpression(context, "${" + expression + '}', Object.class).getValue(context);
	}

	/**
	 * Evaluates an expression of an agent's task in the task mode: the data mode with the task rules of
	 * {@link DataELResolver}, and {@code ;} refused before parsing as {@code ->} is. A dotted binding after {@code bean}
	 * reads the longest binding the view shows ({@link #bracketBeanBindings(String, Set)}).
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param names {@code bean}, the current view's visible fields as a map by binding, and the task's inputs and
	 * 			variables by name
	 * @return the value, a Skyve decimal as a {@link BigDecimal}, or {@code null}
	 * @throws RefusedExpressionException when the expression uses a form the task mode refuses
	 */
	static @Nullable Object evaluateTask(@Nonnull String expression, @Nonnull Map<String, Object> names) {
		refuseTaskText(expression);
		Object bean = names.get(BEAN_VARIABLE);
		String text = (bean instanceof Map<?, ?> fields) ? bracketBeanBindings(expression, fields.keySet()) : expression;
		ELContext context = new DataContext(newSkyveTaskProcessor(null).getELManager().getELContext(), expression, names, null);
		Object result = ELManager.getExpressionFactory().createValueExpression(context, "${" + text + '}', Object.class).getValue(context);
		return DataELResolver.bigDecimal(result);
	}

	/**
	 * Evaluates an expression of an agent's task against typed placeholders, in the task mode, to type it.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param names {@code bean}, the current document if a record is open, and the task's inputs and variables as
	 * 			typed placeholders by name
	 * @param customer the customer whose metadata types {@code bean}
	 * @return the placeholder the expression evaluates to: a value of its type, a {@code Class}, a document for an
	 * 			association, a list for a collection, or {@code null}
	 * @throws RefusedExpressionException when the expression uses a form the task mode refuses
	 */
	static @Nullable Object validateTask(@Nonnull String expression, @Nonnull Map<String, Object> names, @Nonnull Customer customer) {
		refuseTaskText(expression);
		ELContext context = new DataContext(newSkyveTaskProcessor(customer).getELManager().getELContext(), expression, names, customer);
		Object result = ELManager.getExpressionFactory().createValueExpression(context, "${" + expression + '}', Object.class).getValue(context);
		return DataELResolver.bigDecimal(result);
	}

	/**
	 * Creates the processor of the task mode: the fixed functions and the {@code Decimal} imports, and no beans and no
	 * binding resolver, as the task mode's resolver resolves the names; to validate, the validation resolver.
	 *
	 * @param customer the customer to validate for, or {@code null} to evaluate
	 * @return a new processor, to be used only through the task mode's {@link DataContext}
	 */
	private static @Nonnull ELProcessor newSkyveTaskProcessor(@Nullable Customer customer) {
		ELProcessor result = new ELProcessor();
		ELManager manager = result.getELManager();
		manager.setELContext(new FunctionContext(manager.getELContext()));
		manager.importClass(Decimal2.class.getCanonicalName());
		manager.importClass(Decimal5.class.getCanonicalName());
		manager.importClass(Decimal10.class.getCanonicalName());
		if (customer != null) {
			manager.addELResolver(new ValidationELResolver(customer));
		}
		return result;
	}

	/**
	 * Refuses, before parsing, the text that the task mode cannot bound: what the data mode refuses
	 * ({@link #refuseUnboundedText(String)}), and a {@code ;} outside a string literal, as EL evaluates statements in
	 * the syntax tree, where no resolver sees them.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @throws RefusedExpressionException when the text is refused
	 */
	private static void refuseTaskText(@Nonnull String expression) {
		refuseUnboundedText(expression);
		if (findOutsideStringLiterals(expression, SEMICOLON) != null) {
			throw new RefusedExpressionException(expression, "a ;");
		}
	}

	/**
	 * Rewrites each chain of dotted names after the {@code bean} variable as the bracketed binding the view shows, so
	 * that a map keyed by binding gives {@code bean.contact.name} the key {@code "contact.name"}: the longest leading
	 * part of the chain that is a binding of the map is bracketed, and what follows it reads that value; with none, the
	 * whole chain is bracketed, so that reading it fails as a field the view does not show. A name followed by
	 * {@code (} is a method, which ends the chain. String literals are left alone.
	 *
	 * <p>Complexity: O(n * d) time, where n is the length of the expression and d the number of dots in a chain.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param bindings the bindings of the map that {@code bean} is
	 * @return the rewritten expression
	 */
	static @Nonnull String bracketBeanBindings(@Nonnull String expression, @Nonnull Set<?> bindings) {
		StringBuilder result = new StringBuilder(expression);
		int i = 0;
		while (i < result.length()) {
			char c = result.charAt(i);
			if ((c == '\'') || (c == '"')) {
				i = endOfStringLiteral(result, i);
			}
			else if (Character.isJavaIdentifierPart(c)) {
				int start = i;
				do {
					i++;
				}
				while ((i < result.length()) && Character.isJavaIdentifierPart(result.charAt(i)));
				if (isBeanReference(result, start, i)) {
					i = bracketBeanBinding(result, i, bindings);
				}
			}
			else {
				i++;
			}
		}
		return result.toString();
	}

	/**
	 * Brackets the chain of dotted names that follows a reference to {@code bean} (see
	 * {@link #bracketBeanBindings(String, Set)}).
	 *
	 * @param expression the expression being rewritten
	 * @param end the index after the {@code bean} reference
	 * @param bindings the bindings of the map that {@code bean} is
	 * @return the index after the bracketed binding, or {@code end} when no dotted name follows
	 */
	private static int bracketBeanBinding(@Nonnull StringBuilder expression, int end, @Nonnull Set<?> bindings) {
		StringBuilder chain = new StringBuilder();
		String binding = null;
		int bindingEnd = end;
		int i = end;
		int start = segmentStart(expression, i);
		while (start >= 0) {
			int stop = identifierEnd(expression, start);
			if (! chain.isEmpty()) {
				chain.append('.');
			}
			chain.append(expression, start, stop);
			i = stop;
			String candidate = chain.toString();
			if (bindings.contains(candidate)) {
				binding = candidate;
				bindingEnd = stop;
			}
			start = segmentStart(expression, i);
		}
		if (chain.isEmpty()) {
			return end;
		}
		if (binding == null) {
			binding = chain.toString();
			bindingEnd = i;
		}
		String bracketed = "['" + binding + "']";
		expression.replace(end, bindingEnd, bracketed);
		return end + bracketed.length();
	}

	/**
	 * Finds the next name of a dotted chain: a <code>.</code> and a name, with any whitespace around the dot, where
	 * the name is not a method (followed by <code>(</code>, which is refused as a call).
	 *
	 * @param expression the expression being scanned
	 * @param from the index after the chain so far
	 * @return the index of the name's first character, or -1 when no such name follows
	 */
	private static int segmentStart(@Nonnull CharSequence expression, int from) {
		int length = expression.length();
		int dot = skipWhitespace(expression, from);
		if ((dot >= length) || (expression.charAt(dot) != '.')) {
			return -1;
		}
		int start = skipWhitespace(expression, dot + 1);
		if ((start >= length) || (! Character.isJavaIdentifierStart(expression.charAt(start)))) {
			return -1;
		}
		int next = skipWhitespace(expression, identifierEnd(expression, start));
		return ((next < length) && (expression.charAt(next) == '(')) ? -1 : start;
	}

	/**
	 * Finds the end of a name.
	 *
	 * @param expression the expression being scanned
	 * @param start the index of the name's first character
	 * @return the index after the name's last character
	 */
	private static int identifierEnd(@Nonnull CharSequence expression, int start) {
		int length = expression.length();
		int result = start + 1;
		while ((result < length) && Character.isJavaIdentifierPart(expression.charAt(result))) {
			result++;
		}
		return result;
	}

	/**
	 * Skips whitespace.
	 *
	 * @param expression the expression being scanned
	 * @param start the index to start at
	 * @return the index of the first character at or after {@code start} that is not whitespace, or the length
	 */
	private static int skipWhitespace(@Nonnull CharSequence expression, int start) {
		int i = start;
		int length = expression.length();
		while ((i < length) && Character.isWhitespace(expression.charAt(i))) {
			i++;
		}
		return i;
	}

	/**
	 * Refuses text from data that the data mode cannot bound: a lambda expression, which is invoked without a
	 * resolver ({@code (f -> f(f))(f -> f(f))} never ends), and text that would leave the <code>${...}</code> that wraps
	 * the expression, after which composite literal text would hide a lambda from the scan.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @throws RefusedExpressionException when {@link #findOutsideStringLiterals(String, String)} finds {@code ->} or
	 * 			such text
	 */
	private static void refuseUnboundedText(@Nonnull String expression) {
		String found = findOutsideStringLiterals(expression, LAMBDA_OPERATOR);
		if (found != null) {
			String refused = switch (found) {
				case LAMBDA_OPERATOR -> "a lambda expression";
				case CLOSING_BRACE -> "a } that ends the expression";
				default -> "a nested " + found;
			};
			throw new RefusedExpressionException(expression, refused);
		}
	}

	/**
	 * Finds, with one lexical scan of an EL expression outside its string literals, the first of: the token; a nested
	 * <code>${</code> or <code>#{</code>; or a <code>}</code> that closes more braces than were opened, which would end
	 * the <code>${...}</code> that wraps the expression. A literal is quoted with {@code '} or {@code "}, and a
	 * backslash escapes the next character in it. Text from data is refused when anything is found, such as
	 * {@code ->} for a lambda.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param token the token to find, such as {@code "->"} or {@code ";"}
	 * @return the token, <code>"${"</code>, <code>"#{"</code> or <code>"}"</code>, whichever comes first, or
	 * 			{@code null} when there is none
	 */
	public static @Nullable String findOutsideStringLiterals(@Nonnull String expression, @Nonnull String token) {
		int depth = 0; // the braces opened outside literals and not yet closed
		int i = 0;
		int length = expression.length();
		while (i < length) {
			char c = expression.charAt(i);
			if ((c == '\'') || (c == '"')) {
				i = endOfStringLiteral(expression, i); // just after the literal
				continue;
			}
			if (expression.startsWith(token, i)) {
				return token;
			}
			else if (expression.startsWith(DOLLAR_BRACE, i) || expression.startsWith(HASH_BRACE, i)) {
				return expression.substring(i, i + 2);
			}
			else if (c == '{') {
				depth++;
			}
			else if (c == '}') {
				if (depth == 0) {
					return CLOSING_BRACE;
				}
				depth--;
			}
			i++;
		}
		return null;
	}

	/**
	 * Collects the declared and imported enum types from a bean class hierarchy, keyed by simple name.
	 * Declared enum types take precedence over imported instance field types, and subclass declarations
	 * take precedence over superclass declarations when simple names match.
	 *
	 * @param beanClass the bean class whose hierarchy declares enums or has enum-typed instance fields
	 * @return an immutable map of simple enum names to their EL classes
	 */
	static @Nonnull Map<String, ELClass> enumBeans(@Nonnull Class<?> beanClass) {
		Map<String, ELClass> result = new HashMap<>();
		for (Class<?> type = beanClass; type != null; type = type.getSuperclass()) {
			for (Class<?> nested : type.getDeclaredClasses()) {
				if (nested.isEnum() && Modifier.isPublic(nested.getModifiers())) {
					result.putIfAbsent(nested.getSimpleName(), new ELClass(nested));
				}
			}
		}
		for (Class<?> type = beanClass; type != null; type = type.getSuperclass()) {
			for (Field field : type.getDeclaredFields()) {
				Class<?> fieldType = field.getType();
				if ((! Modifier.isStatic(field.getModifiers())) && fieldType.isEnum() && Modifier.isPublic(fieldType.getModifiers())) {
					result.putIfAbsent(fieldType.getSimpleName(), new ELClass(fieldType));
				}
			}
		}
		return Map.copyOf(result);
	}
	
	/**
	 * Builds the fixed Skyve functions, keyed as {@code prefix:localName} with an empty prefix.
	 * The map is immutable so it can be shared safely by concurrent EL contexts.
	 */
	private static @Nonnull Map<String, Method> fixedFunctions() {
		Map<String, Method> result = new HashMap<>();
		
		try {
			Class<?> functions = ELFunctions.class;
			defineFunction(result, functions.getMethod("newDateOnly"));
			defineFunction(result, functions.getMethod("newDateOnlyFromMillis", Long.TYPE));
			defineFunction(result, functions.getMethod("newDateOnlyFromDate", Date.class));
			defineFunction(result, functions.getMethod("newDateOnlyFromSerializedForm", String.class));
			defineFunction(result, functions.getMethod("newDateOnlyFromLocalDate", LocalDate.class));
			defineFunction(result, functions.getMethod("newDateOnlyFromLocalDateTime", LocalDateTime.class));

			defineFunction(result, functions.getMethod("newDateTime"));
			defineFunction(result, functions.getMethod("newDateTimeFromMillis", Long.TYPE));
			defineFunction(result, functions.getMethod("newDateTimeFromDate", Date.class));
			defineFunction(result, functions.getMethod("newDateTimeFromSerializedForm", String.class));
			defineFunction(result, functions.getMethod("newDateTimeFromLocalDate", LocalDate.class));
			defineFunction(result, functions.getMethod("newDateTimeFromLocalDateTime", LocalDateTime.class));

			defineFunction(result, functions.getMethod("newTimeOnly"));
			defineFunction(result, functions.getMethod("newTimeOnlyFromMillis", Long.TYPE));
			defineFunction(result, functions.getMethod("newTimeOnlyFromDate", Date.class));
			defineFunction(result, functions.getMethod("newTimeOnlyFromComponents", Integer.TYPE, Integer.TYPE, Integer.TYPE));
			defineFunction(result, functions.getMethod("newTimeOnlyFromSerializedForm", String.class));
			defineFunction(result, functions.getMethod("newTimeOnlyFromLocalTime", LocalTime.class));
			defineFunction(result, functions.getMethod("newTimeOnlyFromLocalDateTime", LocalDateTime.class));
			
			defineFunction(result, functions.getMethod("newTimestamp"));
			defineFunction(result, functions.getMethod("newTimestampFromMillis", Long.TYPE));
			defineFunction(result, functions.getMethod("newTimestampFromDate", Date.class));
			defineFunction(result, functions.getMethod("newTimestampFromSerializedForm", String.class));
			defineFunction(result, functions.getMethod("newTimestampFromLocalDate", LocalDate.class));
			defineFunction(result, functions.getMethod("newTimestampFromLocalDateTime", LocalDateTime.class));

			defineFunction(result, functions.getMethod("newDecimal2", Double.TYPE));
			defineFunction(result, functions.getMethod("newDecimal2FromBigDecimal", BigDecimal.class));
			defineFunction(result, functions.getMethod("newDecimal2FromDecimal", Decimal.class));
			defineFunction(result, functions.getMethod("newDecimal2FromString", String.class));
			
			defineFunction(result, functions.getMethod("newDecimal5", Double.TYPE));
			defineFunction(result, functions.getMethod("newDecimal5FromBigDecimal", BigDecimal.class));
			defineFunction(result, functions.getMethod("newDecimal5FromDecimal", Decimal.class));
			defineFunction(result, functions.getMethod("newDecimal5FromString", String.class));

			defineFunction(result, functions.getMethod("newDecimal10", Double.TYPE));
			defineFunction(result, functions.getMethod("newDecimal10FromBigDecimal", BigDecimal.class));
			defineFunction(result, functions.getMethod("newDecimal10FromDecimal", Decimal.class));
			defineFunction(result, functions.getMethod("newDecimal10FromString", String.class));

			defineFunction(result, functions.getMethod("newOptimisticLock", String.class, Date.class));
			defineFunction(result, functions.getMethod("newOptimisticLockFromString", String.class));
			defineFunction(result, functions.getMethod("newGeometry", String.class));
		}
		catch (NoSuchMethodException | SecurityException e) {
			throw new DomainException("Cannot define EL functions", e);
		}
		
		return Map.copyOf(result);
	}

	private static void defineFunction(@Nonnull Map<String, Method> functions, @Nonnull Method method) {
		functions.put(':' + method.getName(), method);
	}
}
