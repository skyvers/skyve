package org.skyve.impl.bind;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Date;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;

import org.apache.commons.lang3.StringUtils;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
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
	/** The EL gate in front of the data and task modes, through its cache. */
	static final ExpressionGate GATE = new CachedExpressionGate(ExpressionGate.get());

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
	 * restricted by a {@link DataELResolver}. The variables and imports are the processor's, and so are the functions,
	 * but for the decimal functions from text or a big decimal, which are bounded ({@link DataDecimalFunctions}).
	 *
	 * <p>Threading: not thread-safe; one instance belongs to one evaluation of one expression.
	 */
	private static final class DataContext extends ELContext {
		private final ELContext context;
		private final ELResolver resolver;
		/** The processor's functions, with the decimal functions from text or a big decimal bounded. */
		private final FunctionMapper functions = new FunctionMapper() {
			@Override
			public @Nullable Method resolveFunction(@SuppressWarnings("null") @Nonnull String prefix,
													@SuppressWarnings("null") @Nonnull String localName) {
				Method result = DataDecimalFunctions.resolve(prefix, localName);
				return (result == null) ? context.getFunctionMapper().resolveFunction(prefix, localName) : result;
			}
			// no mapFunction: nothing defines a function on a context of one evaluation, so FunctionMapper's no-op stands
		};

		/**
		 * Creates the context.
		 *
		 * @param context	the processor's context
		 * @param expression	the expression to be evaluated, for refusal messages
		 * @param validation	{@code true} when the processor's beans are typed placeholders
		 * @param customer	the customer whose bean classes the validation processor's documents stand for, or {@code null}
		 */
		private DataContext(@Nonnull ELContext context, @Nonnull String expression, boolean validation, @Nullable Customer customer) {
			this(context, new DataELResolver(context.getELResolver(), expression, validation, customer));
		}

		/**
		 * Creates the context of the task mode, whose resolver resolves the names itself and adds the task rules.
		 *
		 * @param context	the task processor's context
		 * @param expression	the expression to be evaluated, for refusal messages
		 * @param names	{@code bean} and the task's inputs and variables, as values
		 */
		private DataContext(@Nonnull ELContext context, @Nonnull String expression, @Nonnull Map<String, Object> names) {
			this(context, new DataELResolver(context.getELResolver(), expression, names));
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
			return functions;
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
	/** The start of a nested deferred or immediate expression, and the brace that ends one. */
	private static final String DOLLAR_BRACE = "${";
	private static final String HASH_BRACE = "#{";
	private static final String CLOSING_BRACE = "}";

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
	 * Evaluates an expression whose text comes from data, refusing what the EL gate refuses, against the bean's document
	 * for the current user's customer, and then the forms that {@link DataELResolver} refuses.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param bean the bean used as the EL {@code bean} variable; may be {@code null}
	 * @return the evaluated value, or {@code null} when the expression resolves to null
	 * @throws RefusedExpressionException when the gate refuses the expression, or it uses a refused form
	 */
	@Override
	public @Nullable Object evaluateDataWithoutPrefixOrSuffix(@Nonnull String expression, @Nullable Bean bean) {
		return evaluateData(GATE, expression, bean);
	}

	/**
	 * Evaluates an expression whose text comes from data through a gate (see
	 * {@link #evaluateDataWithoutPrefixOrSuffix(String, Bean)}).
	 *
	 * @param gate the gate to check the expression with first
	 * @param expression the EL expression without prefix or suffix
	 * @param bean the bean used as the EL {@code bean} variable; may be {@code null}
	 * @return the evaluated value, or {@code null} when the expression resolves to null
	 * @throws RefusedExpressionException when the gate refuses the expression, or it uses a refused form
	 */
	static @Nullable Object evaluateData(@Nonnull ExpressionGate gate, @Nonnull String expression, @Nullable Bean bean) {
		Customer customer = currentCustomer();
		check(gate, expression, GateContext.data(customer, documentOf(customer, bean), null), false);
		return evaluateData(newSkyveEvaluationProcessor(bean), expression, false, null);
	}

	/**
	 * Returns the current user's customer, without failing when there is no user.
	 *
	 * @return the customer, or {@code null} when the persistence has no user
	 */
	private static @Nullable Customer currentCustomer() {
		User user = AbstractPersistence.get().getUser();
		@SuppressWarnings({"null", "java:S2583"}) // a persistence has no user until one is set, whatever getUser() declares
		Customer result = (user == null) ? null : user.getCustomer();
		return result;
	}

	/**
	 * Returns the document of a bean, which types an expression evaluated against it.
	 *
	 * @param customer the customer whose metadata has the document, or {@code null}
	 * @param bean the bean, or {@code null}
	 * @return the document, or {@code null} without a customer or a bean, or when the bean names no module or document
	 */
	private static @Nullable Document documentOf(@Nullable Customer customer, @Nullable Bean bean) {
		if ((customer == null) || (bean == null)) {
			return null;
		}
		String moduleName = bean.getBizModule();
		String documentName = bean.getBizDocument();
		// EL can evaluate any bean, including ones that name no module or document, whatever their getters declare
		return (StringUtils.isEmpty(moduleName) || StringUtils.isEmpty(documentName)) ?
					null :
					customer.getModule(moduleName).getDocument(customer, documentName);
	}

	/**
	 * Checks an expression from data or a task with the gate, and refuses it when the gate does. When the EL
	 * implementation failed its self-test at startup ({@link ExpressionSelfTest}), every such expression is refused
	 * before the gate reads it, as the gate's reading of the text cannot be trusted; metadata EL does not come here.
	 *
	 * @param gate the gate
	 * @param expression the EL expression without prefix or suffix
	 * @param context what to check it against
	 * @param task {@code true} for an expression of an agent's task, worded so in the refusal
	 * @return the gate's result, accepted
	 * @throws RefusedExpressionException with every problem's message when the gate refuses the expression, or when the
	 * 			EL implementation failed its self-test and the expression is from data or a task
	 */
	static @Nonnull GateResult check(@Nonnull ExpressionGate gate, @Nonnull String expression, @Nonnull GateContext context, boolean task) {
		if (ExpressionSelfTest.failure() != null) {
			throw RefusedExpressionException.because(expression,
															"the server's EL implementation failed Skyve's expression self-test at startup (see the server log)",
															task);
		}
		GateResult result = gate.check(expression, context);
		if (! result.accepted()) {
			throw RefusedExpressionException.byGate(expression, result.problems(), task);
		}
		return result;
	}

	/**
	 * Returns the gate's target for a required result type.
	 *
	 * @param returnType the type, or {@code null} for any
	 * @return {@code null} for any type ({@code null} or {@code Object}), otherwise the type's {@link GateType#of(Class)}
	 */
	private static @Nullable GateType target(@Nullable Class<?> returnType) {
		return ((returnType == null) || Object.class.equals(returnType)) ? null : GateType.of(returnType);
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
	 * <p>The EL gate checks it first, against the document when there is one and a customer (an {@code rtel} expression
	 * is typed as an {@code el} one), and otherwise its syntax and allowed forms only; the gate's refusal is the error.
	 * With a document, an {@code el} expression is validated against it as {@link #validateWithoutPrefixOrSuffix}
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
		return validateData(GATE, expression, returnType, customer, document);
	}

	/**
	 * Validates an expression whose text comes from data through a gate (see
	 * {@link #validateDataWithoutPrefixOrSuffix(String, Class, Customer, Module, Document)}).
	 *
	 * @param gate the gate to check the expression with first
	 * @param expression the EL expression without prefix or suffix
	 * @param returnType the required result type, or {@code null} when unconstrained
	 * @param customer the customer metadata context
	 * @param document the document metadata context, or {@code null} to check without types
	 * @return the error, or {@code null} when the expression is valid
	 */
	@Nullable String validateData(@Nonnull ExpressionGate gate,
									@Nonnull String expression,
									@Nullable Class<?> returnType,
									@Nullable Customer customer,
									@Nullable Document document) {
		try {
			check(gate, expression, GateContext.data(customer, (customer == null) ? null : document, target(returnType)), false);
		}
		catch (RefusedExpressionException e) {
			return e.getReason();
		}
		if (typesafe && (document != null)) {
			return validateTypesafe(expression, returnType, customer, document, true);
		}

		ELProcessor processor = newSkyveValidationProcessor(customer, null);
		processor.defineBean(BEAN_VARIABLE, Bean.class); // a bean of unknown document
		ELContext context = new DataContext(processor.getELManager().getELContext(), expression, true, customer);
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
				Object evaluation = data ? evaluateData(elp, expression, true, customer) : elp.eval(expression);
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
	 * Completes an expression fragment typed by a user, from the EL gate's types: nothing is evaluated.
	 *
	 * <p>After a dot, the text before it back to the start of its chain (names, dots, and calls and indexes with their
	 * brackets) is typed by the gate in the data mode against the document, and the members the gate allows on that
	 * type ({@link ExpressionGate#members}: attributes, conditions, enumeration constants, and methods as
	 * <code>name(</code> or <code>name()</code>) that start with the text after the dot complete it. After an opening
	 * square bracket, a list (a collection's beans) completes with the indexes 0 to 9, and a map or an untyped value with
	 * <code>['</code>. Otherwise, or when the text before the dot cannot be typed, a new expression is commenced: the
	 * variables, the fixed functions and the gate's functions.
	 *
	 * <p>Complexity: linear in the fragment's length and the number of candidates.
	 *
	 * @param fragment the partial expression being authored
	 * @param customer the customer metadata context, or {@code null} to complete without types
	 * @param module the module metadata context
	 * @param document the document metadata context, or {@code null} to complete without types
	 * @return matching completion candidates, each the whole fragment completed
	 */
	@Override
	public @Nonnull List<String> completeWithoutPrefixOrSuffix(@Nullable String fragment,
																@Nonnull Customer customer,
																@Nonnull Module module,
																@Nonnull Document document) {
		return complete(GATE, fragment, customer, document);
	}

	/**
	 * Completes an expression fragment through a gate (see
	 * {@link #completeWithoutPrefixOrSuffix(String, Customer, Module, Document)}).
	 *
	 * @param gate the gate that types the text before the last delimiter and lists its members
	 * @param fragment the partial expression being authored, or {@code null}
	 * @param customer the customer metadata context, or {@code null} to complete without types
	 * @param document the document metadata context, or {@code null} to complete without types
	 * @return matching completion candidates
	 */
	static @Nonnull List<String> complete(@Nonnull ExpressionGate gate,
											@Nullable String fragment,
											@Nullable Customer customer,
											@Nullable Document document) {
		List<String> result = new ArrayList<>();
		String input = (fragment == null) ? "" : fragment;
		int lastDotIndex = input.lastIndexOf('.');
		int lastOpeningSquareBraceIndex = input.lastIndexOf('[');
		int lastDelimiterIndex = Math.max(lastDotIndex, Math.max(lastOpeningSquareBraceIndex, input.lastIndexOf(']')));
		GateContext context = GateContext.data(customer, (customer == null) ? null : document, null);
		GateType receiver = (lastDelimiterIndex > 0) ? receiverType(gate, input, lastDelimiterIndex, context) : null;
		if (receiver == null) {
			newExpression(gate, input, result);
		}
		else if (lastDelimiterIndex == lastDotIndex) {
			completeMember(gate, input, lastDotIndex, receiver, context, result);
		}
		else if (lastDelimiterIndex == lastOpeningSquareBraceIndex) {
			completeIndex(input.substring(0, lastOpeningSquareBraceIndex), receiver, result);
		}
		return result;
	}

	/**
	 * Completes the name after a dot with the receiver's members that start with it; text that is not a name, such as
	 * the argument of a method, commences a new expression.
	 *
	 * @param gate the gate that lists the members
	 * @param input the fragment
	 * @param lastDotIndex the index of the last dot
	 * @param receiver the type of the chain before the dot
	 * @param context the data mode's context
	 * @param result the completions, to add to
	 */
	private static void completeMember(@Nonnull ExpressionGate gate,
										@Nonnull String input,
										int lastDotIndex,
										@Nonnull GateType receiver,
										@Nonnull GateContext context,
										@Nonnull List<String> result) {
		String member = input.substring(lastDotIndex + 1);
		if (member.isEmpty() || StringUtils.isAlphanumeric(member)) {
			String base = input.substring(0, lastDotIndex + 1);
			for (String candidate : gate.members(receiver, context)) {
				if (candidate.startsWith(member)) {
					result.add(base + candidate);
				}
			}
		}
		else {
			newExpression(gate, input, result);
		}
	}

	/**
	 * Completes an opening square bracket: the first ten indexes of a list of beans or rows, or the start of a key of a
	 * map or an untyped value.
	 *
	 * @param base the fragment before the bracket
	 * @param receiver the type of the chain before the bracket
	 * @param result the completions, to add to
	 */
	private static void completeIndex(@Nonnull String base, @Nonnull GateType receiver, @Nonnull List<String> result) {
		if (((receiver instanceof GateType.Beans beans) && beans.many()) || ((receiver instanceof GateType.Fields fields) && fields.many())) {
			for (int i = 0; i < 10; i++) {
				result.add(base + '[' + i + ']');
			}
		}
		else if ((receiver instanceof GateType.Untyped) || ((receiver instanceof GateType.Java java) && Map.class.isAssignableFrom(java.type()))) {
			result.add(base + "['");
		}
	}

	/**
	 * Types the chain of names, dots, calls and indexes that ends before a delimiter, with the gate. Nothing is
	 * evaluated.
	 *
	 * @param gate the gate
	 * @param input the fragment
	 * @param delimiterIndex the index of the delimiter: a dot, or an opening or closing square bracket
	 * @param context the data mode's context
	 * @return the type the gate gives the chain, or {@code null} when there is no chain or the gate cannot type it
	 */
	private static @Nullable GateType receiverType(@Nonnull ExpressionGate gate,
													@Nonnull String input,
													int delimiterIndex,
													@Nonnull GateContext context) {
		int end = (input.charAt(delimiterIndex) == ']') ? delimiterIndex + 1 : delimiterIndex;
		int start = chainStart(input, end);
		if (start >= end) {
			return null;
		}
		return gate.check(input.substring(start, end), context).type();
	}

	/**
	 * Finds where the chain that ends at an index starts: back over names and dots, and over each closing bracket to the
	 * one that opens it.
	 *
	 * @param input the fragment
	 * @param end the index just after the chain
	 * @return the index of the chain's first character; {@code end} when there is no chain
	 */
	private static int chainStart(@Nonnull String input, int end) {
		int i = end;
		while (i > 0) {
			char c = input.charAt(i - 1);
			if (Character.isJavaIdentifierPart(c) || (c == '.')) {
				i--;
			}
			else if ((c == ')') || (c == ']')) {
				i = openingBracket(input, i);
				if (i < 0) {
					return end; // brackets that do not balance: no chain
				}
			}
			else {
				break;
			}
		}
		return i;
	}

	/**
	 * Finds the bracket that opens the closing bracket just before an index.
	 *
	 * @param input the fragment
	 * @param after the index just after the closing bracket
	 * @return the index of the opening bracket, or -1 when the brackets do not balance
	 */
	private static int openingBracket(@Nonnull String input, int after) {
		int i = after;
		int depth = 0;
		do {
			char d = input.charAt(--i);
			if ((d == ')') || (d == ']')) {
				depth++;
			}
			else if ((d == '(') || (d == '[')) {
				depth--;
			}
		}
		while ((depth > 0) && (i > 0));
		return (depth > 0) ? -1 : i;
	}

	/**
	 * Commences a new expression, if the expression has not just been closed with <code>]</code> or <code>)</code>:
	 * the word being typed at the end of the input is completed with the variables, the fixed functions and the gate's
	 * functions it starts. A word after a dot is a member of what is before the dot, which could not be typed, so
	 * nothing can follow it and nothing is offered.
	 *
	 * @param gate the gate whose functions are offered
	 * @param input the fragment
	 * @param completions the completions, to add to
	 */
	private static void newExpression(@Nonnull ExpressionGate gate, @Nonnull String input, @Nonnull List<String> completions) {
		int i = input.length();
		char lastChar = input.isEmpty() ? '\0' : input.charAt(i - 1);
		if ((lastChar == ']') || (lastChar == ')')) {
			return;
		}
		while ((i > 0) && Character.isLetterOrDigit(input.charAt(i - 1))) {
			i--;
		}
		if ((i > 0) && (input.charAt(i - 1) == '.')) {
			return;
		}
		String match = input.substring(i);
		String prefix = input.substring(0, i);
		for (String commencingComplete : commencingCompletes(gate)) {
			if (commencingComplete.startsWith(match)) {
				completions.add(prefix + commencingComplete);
			}
		}
	}

	/**
	 * Lists what can start an expression: the fixed completions, then each of the gate's functions not already among
	 * them, by name.
	 *
	 * @param gate the gate whose functions are offered
	 * @return the completions
	 */
	private static @Nonnull List<String> commencingCompletes(@Nonnull ExpressionGate gate) {
		List<String> result = new ArrayList<>(List.of(COMMENCING_COMPLETES));
		for (String function : new TreeSet<>(gate.functions())) {
			addFunction(result, function + '(');
		}
		return result;
	}

	/**
	 * Adds a function's call to the commencing completions, unless one of them already starts with it, as
	 * <code>newDateOnly()</code> does <code>newDateOnly(</code>.
	 *
	 * @param commencing the commencing completions, to add to
	 * @param call the function's name and opening parenthesis
	 */
	private static void addFunction(@Nonnull List<String> commencing, @Nonnull String call) {
		for (String complete : commencing) {
			if (complete.startsWith(call)) {
				return;
			}
		}
		commencing.add(call);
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
	static boolean isBeanReference(@Nonnull CharSequence expression, int start, int end) {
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
	public static @Nullable Enumeration relatedEnumeration(@Nonnull Customer customer, @Nonnull Document document, @Nonnull String name) {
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
	public static @Nonnull List<Enumeration> staticEnumerations(@Nonnull Customer customer, @Nonnull Document document) {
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
	 * through a {@link DataContext}, so that the forms {@link DataELResolver} refuses throw, and a decimal function
	 * given a number beyond the bound ({@link DataDecimalFunctions}) is refused.
	 *
	 * @param processor the evaluation or validation processor
	 * @param expression the EL expression without prefix or suffix
	 * @param validation {@code true} when the processor is a validation processor, whose beans are typed placeholders
	 * @param customer the customer whose bean classes the validation processor's documents stand for, or {@code null}
	 * @return the evaluated value, or {@code null} when the expression resolves to null
	 * @throws RefusedExpressionException when the expression uses a refused form, or makes a decimal beyond the bound
	 */
	private static @Nullable Object evaluateData(@Nonnull ELProcessor processor,
													@Nonnull String expression,
													boolean validation,
													@Nullable Customer customer) {
		refuseUnboundedText(expression);
		ELContext context = new DataContext(processor.getELManager().getELContext(), expression, validation, customer);
		return evaluate(context, expression, expression, false);
	}

	/**
	 * Evaluates text in a data or task mode context. A bounded decimal function's refusal is turned into a refusal
	 * naming the expression ({@link DataDecimalFunctions}); a refusal and any other {@link DomainException} pass as they
	 * are; and any other failure at run time, such as joining a {@code null} with {@code +=}, which EL leaves as a
	 * {@link NullPointerException}, is a {@link DomainException} naming the expression and what went wrong, never a raw
	 * exception.
	 *
	 * @param context the data or task mode context
	 * @param text the text to evaluate
	 * @param expression the expression as written, for messages
	 * @param task {@code true} in the task mode, whose refusals say so
	 * @return the value, or {@code null}
	 * @throws RefusedExpressionException when the expression uses a refused form, or makes a decimal beyond the bound
	 * @throws DomainException when the expression fails for any other reason
	 */
	private static @Nullable Object evaluate(@Nonnull ELContext context, @Nonnull String text, @Nonnull String expression, boolean task) {
		try {
			return ELManager.getExpressionFactory().createValueExpression(context, "${" + text + '}', Object.class).getValue(context);
		}
		catch (DomainException e) {
			throw e;
		}
		catch (RuntimeException e) {
			for (Throwable cause = e.getCause(); cause != null; cause = cause.getCause()) {
				if (cause instanceof DataDecimalFunctions.BeyondDecimalDigitsException beyond) {
					String what = String.valueOf(beyond.getMessage());
					throw task ? RefusedExpressionException.inTask(expression, what) : new RefusedExpressionException(expression, what);
				}
				if (cause instanceof DomainException domain) {
					throw domain;
				}
			}
			throw new DomainException("Expression " + expression + " cannot be evaluated: " + describe(e), e, false);
		}
	}

	/**
	 * Describes a failure for a message: a {@link NullPointerException} met by EL or by a value's own method (such as a
	 * decimal's {@code add}, a date's {@code isAfter} or text's {@code contains} given a {@code null}) as a value that is
	 * {@code null}, whatever Java's own message names inside them ({@link #isNullValue(Throwable)}); otherwise the first
	 * message in its causes, or the kind of the last, so that a {@code NullPointerException} from a project's method is
	 * described as itself.
	 *
	 * @param e the failure
	 * @return the description
	 */
	static @Nonnull String describe(@Nonnull Throwable e) {
		String message = null;
		Throwable last = e;
		for (Throwable cause = e; cause != null; cause = cause.getCause()) {
			if ((cause instanceof NullPointerException) && isNullValue(cause)) {
				return "a value it uses is null";
			}
			if (message == null) {
				message = cause.getMessage();
			}
			last = cause;
		}
		if (message != null) {
			return message;
		}
		String kind = last.getClass().getSimpleName();
		return ("AEIOU".indexOf(kind.charAt(0)) >= 0) ? "an " + kind : "a " + kind;
	}

	/**
	 * Determines whether a {@link NullPointerException} is a {@code null} value that an expression used: the first frame
	 * of its stack outside the JDK ({@code java.}, {@code javax.}, {@code jdk.}, {@code sun.}) is in EL
	 * ({@code jakarta.el.}, {@code org.glassfish.expressly.}), in Skyve's value types ({@code org.skyve.domain.types.})
	 * or in JTS ({@code org.locationtech.jts.}), whose methods an expression calls on its values. A first frame in any
	 * other class, such as a project's method, or none, is not.
	 *
	 * @param failure the failure
	 * @return {@code true} if it is
	 */
	private static boolean isNullValue(@Nonnull Throwable failure) {
		for (StackTraceElement frame : failure.getStackTrace()) {
			String type = frame.getClassName();
			if (! (type.startsWith("java.") || type.startsWith("javax.") || type.startsWith("jdk.") || type.startsWith("sun."))) {
				return type.startsWith("jakarta.el.") ||
						type.startsWith("org.glassfish.expressly.") ||
						type.startsWith("org.skyve.domain.types.") ||
						type.startsWith("org.locationtech.jts.");
			}
		}
		return false;
	}

	/**
	 * Evaluates a condition of {@code count} over a task's rows in the task mode, with {@code bean} as the row: the gate
	 * checks it with the row's fields typed by their values, then it is evaluated as
	 * {@link #evaluateTask(String, String, Map)} evaluates.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param names {@code bean} (the row, a map by binding) and any other names, by name
	 * @return the value, or {@code null}
	 * @throws RefusedExpressionException when the gate refuses the expression, or it uses a form the task mode refuses
	 */
	static @Nullable Object evaluateTask(@Nonnull String expression, @Nonnull Map<String, Object> names) {
		return TaskExpressionEvaluator.evaluateEL(GATE, expression, names);
	}

	/**
	 * Evaluates an expression of an agent's task that the gate accepted, in the task mode: the data mode with the task
	 * rules of {@link DataELResolver}.
	 *
	 * @param text the EL expression to evaluate: the expression with each dotted binding after {@code bean} written as
	 * 			one key (<code>bean['contact.name']</code>)
	 * @param expression the EL expression as written, for messages
	 * @param names {@code bean}, the current view's visible fields as a map by binding, and the task's inputs and
	 * 			variables by name
	 * @return the value, or {@code null}
	 * @throws RefusedExpressionException when the expression uses a form the task mode refuses
	 */
	static @Nullable Object evaluateTask(@Nonnull String text, @Nonnull String expression, @Nonnull Map<String, Object> names) {
		ELContext context = new DataContext(newSkyveTaskProcessor().getELManager().getELContext(), expression, names);
		return evaluate(context, text, expression, true);
	}

	/**
	 * Returns the names of the fixed functions, without their empty prefix.
	 *
	 * @return a new set of the names, such as {@code newDateOnly}; never {@code null}
	 */
	static @Nonnull Set<String> fixedFunctionNames() {
		Set<String> result = new HashSet<>();
		for (String key : FIXED_FUNCTIONS.keySet()) {
			result.add(key.substring(key.indexOf(':') + 1));
		}
		return result;
	}

	/**
	 * Creates the processor of the task mode: the fixed functions and the {@code Decimal} imports, and no beans and no
	 * binding resolver, as the task mode's resolver resolves the names.
	 *
	 * @return a new processor, to be used only through the task mode's {@link DataContext}
	 */
	private static @Nonnull ELProcessor newSkyveTaskProcessor() {
		ELProcessor result = new ELProcessor();
		ELManager manager = result.getELManager();
		manager.setELContext(new FunctionContext(manager.getELContext()));
		manager.importClass(Decimal2.class.getCanonicalName());
		manager.importClass(Decimal5.class.getCanonicalName());
		manager.importClass(Decimal10.class.getCanonicalName());
		return result;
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

			defineFunction(result, functions.getMethod("today"));
			defineFunction(result, functions.getMethod("now"));
			defineFunction(result, functions.getMethod("format", Object.class, String.class));
			defineFunction(result, functions.getMethod("daysBetween", Object.class, Object.class));
			defineFunction(result, functions.getMethod("weeksBetween", Object.class, Object.class));
			defineFunction(result, functions.getMethod("monthsBetween", Object.class, Object.class));
			defineFunction(result, functions.getMethod("yearsBetween", Object.class, Object.class));
			defineFunction(result, functions.getMethod("hoursBetween", Object.class, Object.class));
			defineFunction(result, functions.getMethod("minutesBetween", Object.class, Object.class));
			defineFunction(result, functions.getMethod("size", Collection.class));
			defineFunction(result, functions.getMethod("sum", Collection.class, String.class));
			defineFunction(result, functions.getMethod("min", Collection.class, String.class));
			defineFunction(result, functions.getMethod("max", Collection.class, String.class));
			defineFunction(result, functions.getMethod("count", Collection.class, String.class));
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
