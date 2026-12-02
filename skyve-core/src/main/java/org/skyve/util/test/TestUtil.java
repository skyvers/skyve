package org.skyve.util.test;

import java.io.BufferedReader;
import java.io.File;
import java.io.FileInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.stream.Collectors;

import org.apache.commons.lang3.StringUtils;
import org.locationtech.jts.geom.Coordinate;
import org.locationtech.jts.geom.GeometryFactory;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.converters.Format.TextCase;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.model.document.AssociationImpl;
import org.skyve.impl.metadata.model.document.field.Decimal10;
import org.skyve.impl.metadata.model.document.field.Decimal5;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.model.document.field.TextFormat;
import org.skyve.impl.metadata.model.document.field.validator.DecimalValidator;
import org.skyve.impl.metadata.model.document.field.validator.IntegerValidator;
import org.skyve.impl.metadata.model.document.field.validator.LongValidator;
import org.skyve.impl.metadata.model.document.field.validator.TextValidator;
import org.skyve.impl.metadata.model.document.field.validator.TextValidator.ValidatorType;
import org.skyve.impl.persistence.AbstractDocumentQuery;
import org.skyve.impl.util.TimeUtil;
import org.skyve.impl.util.UUIDv7;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.DocumentQuery.AggregateFunction;
import org.skyve.util.Binder;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import com.mifmif.common.regex.Generex;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Generates and mutates deterministic/random test data for Skyve domain documents.
 *
 * <p>This utility supports fixture-driven value sourcing, metadata-aware attribute
 * updates, and random document instance construction for generated tests.
 */
public class TestUtil {

    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(TestUtil.class);

	@SuppressWarnings("java:S2245") // It's ok that this is not cryptographically strong as it's only used for generating test data
    private static final Random RANDOM = new Random();
	private static final String NUMBERS = "0123456789";
	private static final String LETTERS = "abcdefghijklmnopqrstuvwxyz";
	private static final String ALPHA_NUMERIC = LETTERS + NUMBERS;

	/**
	 * Name of generic text file to fill long text fields and memos.
	 */
	private static final String LOREM = "lorem.txt";

	/**
	 * Cache of module.document.attributeName to loaded file random values.
	 */
	private static final Map<String, List<String>> DATA_CACHE = new HashMap<>();

	/**
	 * Cache of module.document.attributeName to @DataMap fileNames.
	 */
	private static final Map<String, String> DATA_MAP_CACHE = new HashMap<>();

	private TestUtil() {
		// no implementation
	}

	/**
	 * Make an instance of a document bean with random values for its properties.
	 * 
	 * @param <T> The type of Document bean to produce.
	 * @param user
	 * @param module
	 * @param document The document (corresponds to type T)
	 * @param depth How far to traverse the object graph - through associations and collections.
	 *        There are relationships that are never ending - ie Contact has Interactions which has User which has COntact
	 * @return The randomly constructed bean.
	 * @throws Exception
	 */
	public static @Nonnull <T extends Bean> T constructRandomInstance(@Nonnull User user,
																		@Nonnull Module module,
																		@Nonnull Document document,
																		int depth)
	throws Exception {
		return TestUtil.constructRandomInstance(user, module, document, 1, depth);
	}

	/**
	 * Update an attribute on the given bean with a random value. Note: this method will
	 * not make use of any {@link DataMap} annotations present on the bean Factory. Please use
	 * {@link #updateAttribute(Module, Document, PersistentBean, Attribute)} instead.
	 * 
	 * @param bean The bean containing the to update
	 * @param attribute The current value of the attribute of the bean to modify
	 * @return The bean with a modified attribute with a different random value if possible
	 * @throws IOException
	 */
	public static @Nonnull <T extends PersistentBean> T updateAttribute(final @Nonnull T bean, final @Nullable Attribute attribute) throws IOException {
		return updateAttribute(null, null, bean, attribute);
	}

	/**
	 * Update an attribute on the given bean with a random value
	 * 
	 * @param module The module (corresponds to type T)
	 * @param document The document (corresponds to type T)
	 * @param bean The bean containing the to update
	 * @param attribute The current value of the attribute of the bean to modify
	 * @return The bean with a modified attribute with a different random value if possible
	 * @throws IOException
	 */
	@SuppressWarnings({ "unchecked", "boxing" })
	public static @Nonnull <T extends PersistentBean> T updateAttribute(final @Nullable Module module, final @Nullable Document document, final @Nonnull T bean,
			final @Nullable Attribute attribute) throws IOException {
		if (attribute == null) {
			return bean;
		}

		final String name = attribute.getName();
		final AttributeType type = attribute.getAttributeType();

		switch (type) {
			case bool:
				// get the current value of the boolean
				Boolean currentBool = (Boolean) Binder.get(bean, name);

				BindUtil.set(bean, name, currentBool != null ? !currentBool : false);
				break;
			case colour:
				BindUtil.set(bean, name, "#FFFFFF");
				break;
			case date:
				Date futureDate = new Date();
				TimeUtil.addDays(futureDate, RANDOM.nextInt(10) + 1);
				BindUtil.convertAndSet(bean, name, futureDate);
				break;
			case dateTime:
			case time:
			case timestamp:
				Date futureTime = new Date();
				TimeUtil.addHours(futureTime, RANDOM.nextInt(10) + 1);
				BindUtil.convertAndSet(bean, name, futureTime);
				break;
			case decimal10:
			case decimal2:
			case decimal5:
				BindUtil.convertAndSet(bean, name, randomDecimal(attribute));
				break;
			case integer:
			case longInteger:
				BindUtil.convertAndSet(bean, name, randomInteger(attribute));
				break;
			case enumeration:
				// get the current int value of the enum
				Class<Enum<?>> clazz = (Class<Enum<?>>) Binder.getPropertyType(bean, name);
				Object o = Binder.get(bean, name);
				Integer currentEnum = null;
				for (int i = 0; i < clazz.getEnumConstants().length; i++) {
					if (clazz.getEnumConstants()[i].equals(o)) {
						currentEnum = Integer.valueOf(i);
						break;
					}
				}
				// pick a new random enum
				BindUtil.set(bean, name, randomEnum(clazz, currentEnum));
				break;
			case geometry:
				BindUtil.set(bean, name, new GeometryFactory().createPoint(
						new Coordinate(RANDOM.nextInt(10), RANDOM.nextInt(10))));
				break;
			case id:
				BindUtil.set(bean, name, UUIDv7.create().toString());
				break;
			case markup:
			case memo:
			case text:
				BindUtil.set(bean, name, randomText(module, document, attribute));
				break;
			case association:
			case collection:
			case content:
			case inverseMany:
			case inverseOne:
				break;
			default:
				break;
		}

		return bean;
	}

	/**
	 * Retrieves the list of attribute names that are marked for generated update
	 * test exclusion in the documents factory
	 * 
	 * @param module   The module of the document
	 * @param document The document to retrieve the excluded attributes for
	 * @return The list of excluded attribute names
	 */
	public static @Nonnull List<String> retrieveExcludedUpdateAttributes(@Nonnull Module module, @Nonnull Document document) {
		String className = String.format("modules.%1$s.%2$s.%2$sFactory", module.getName(), document.getName());
		LOGGER.debug("Looking for factory class {}", className);
		try {
			Class<?> c = Thread.currentThread().getContextClassLoader().loadClass(className);
			if (c.isAnnotationPresent(SkyveFactory.class)) {
				LOGGER.debug("Found class {}", c.getName());
				SkyveFactory annotation = c.getAnnotation(SkyveFactory.class);
				return Arrays.asList(annotation.excludedUpdateAttributes());
			}
		}
		catch (Exception e) {
			LOGGER.debug("Could not find factory class for: {}", e.getMessage());
		}
		return Collections.emptyList();
	}

	/**
	 * Creates a cache key for an attribute so it is unique per document.
	 */
	private static @Nullable String attributeKey(final @Nullable Module module, final @Nullable Document document, final @Nullable String attributeName) {
		if (attributeName != null) {
			if (module != null && document != null) {
				return String.format("%s.%s.%s", module.getName(), document.getName(), attributeName);
			}
			return attributeName;
		}
		return null;
	}

	/**
	 * Makes an instance of a document bean with random values, and with instances of the documents that its associations and
	 * collections name, each in the module of the document that declares it, to a depth.
	 *
	 * @param <T> The type of Document bean to produce.
	 * @param user	The user to make them for.
	 * @param module	The module that the document was found in.
	 * @param document	The document (corresponds to type T).
	 * @param currentDepth	The depth of this instance, from 1.
	 * @param maxDepth	The depth that associations and collections are not followed at.
	 * @return	The randomly constructed bean.
	 * @throws Exception	if an instance cannot be made.
	 */
	@SuppressWarnings({"incomplete-switch", "java:S3776"}) // content type missing from switch statement; Complexity OK
	private static @Nonnull <T extends Bean> T constructRandomInstance(@Nonnull User user,
																		@Nonnull Module module,
																		@Nonnull Document document,
																		int currentDepth,
																		int maxDepth)
	throws Exception {
		T result = document.newInstance(user);
		Customer customer = user.getCustomer();
		for (Attribute attribute : document.getAllAttributes(customer)) {
			String name = attribute.getName();
			AttributeType type = attribute.getAttributeType();

			switch (type) {
				case association:
					if (currentDepth < maxDepth) {
						AssociationImpl association = (AssociationImpl) attribute;
						Document associationDocument = BindUtil.getRelatedDocument(customer, module, document, association);
						Module associationModule = customer.getModule(associationDocument.getOwningModuleName());
						Bean value = TestUtil.constructRandomInstance(user,
																		associationModule,
																		associationDocument,
																		currentDepth + 1,
																		maxDepth);
						BindUtil.setAssociation(result, name, value);
					}
					break;
				case bool:
					// Random bools always are set to false as most processing changes around the true value.
					// This is considered the standard case, and can be set true after the random instance is constructed if needed.
					BindUtil.set(result, name, Boolean.FALSE);
					break;
				case collection:
					if (currentDepth < maxDepth) {
						Collection collection = (Collection) attribute;
						Document collectionDocument = BindUtil.getRelatedDocument(customer, module, document, collection);
						Module collectionModule = customer.getModule(collectionDocument.getOwningModuleName());
						Bean element = TestUtil.constructRandomInstance(user, collectionModule, collectionDocument,
								currentDepth + 1, maxDepth);
						BindUtil.addElementToCollection(result, name, element);
						element = TestUtil.constructRandomInstance(user, collectionModule, collectionDocument, currentDepth + 1,
								maxDepth);
						BindUtil.addElementToCollection(result, name, element);
					}
					break;
				case colour:
					BindUtil.set(result, name, "#FFFFFF");
					break;
				case date:
				case dateTime:
				case time:
				case timestamp:
					BindUtil.convertAndSet(result, name, new Date());
					break;
				case decimal10:
				case decimal2:
				case decimal5:
					BindUtil.convertAndSet(result, name, randomDecimal(attribute));
					break;
				case integer:
				case longInteger:
					BindUtil.convertAndSet(result, name, randomInteger(attribute));
					break;
				case enumeration:
					// pick a random value from the enum
					@SuppressWarnings("unchecked")
					Class<Enum<?>> clazz = (Class<Enum<?>>) Binder.getPropertyType(result, name);
					BindUtil.set(result, name, randomEnum(clazz, null));
					break;
				case geometry:
					BindUtil.set(result, name, new GeometryFactory().createPoint(new Coordinate(0, 0)));
					break;
				case id:
					BindUtil.set(result, name, UUIDv7.create().toString());
					break;
				case markup:
				case memo:
				case text:
					BindUtil.set(result, name, randomText(user.getCustomerName(), module, document, attribute));
					break;
			}
		}
		return result;
	}

	/**
	 * Checks if the requested filename has a file extension.
	 * 
	 * @param filename The name of the file to check
	 * @return True if the string contains a period followed by at least one character, false otherwise
	 */
	private static boolean hasExtension(final @Nullable String filename) {
		if (filename != null && ! filename.isEmpty() && filename.indexOf(".") > 0) {
			if (! (filename.substring(filename.indexOf(".") + 1)).isEmpty()) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns a random decimal which conforms to any min and max validators set,
	 * otherwise between 0 and 10,000.
	 * 
	 * @param attribute The attribute to generate the random decimal for
	 * @return A random decimal
	 */
	public static @Nonnull Decimal randomDecimal(@Nonnull Attribute attribute) {
		Decimal min = new Decimal2(0), max = new Decimal2(10000);

		DecimalValidator validator = null;
		if (attribute instanceof org.skyve.impl.metadata.model.document.field.Decimal2 field) {
			validator = field.getValidator();
		}
		else if (attribute instanceof Decimal5 field) {
			validator = field.getValidator();
		}
		else if (attribute instanceof Decimal10 field) {
			validator = field.getValidator();
		}

		if (validator != null) {
			Decimal validatorMin = validator.getMin();
			if (validatorMin != null) {
				min = validatorMin;
			}
			Decimal validatorMax = validator.getMax();
			if (validatorMax != null) {
				max = validatorMax;
			}
		}

		return new Decimal2(RANDOM.nextInt(
				(max.subtract(min))
						.add(new Decimal2(1)).intValue())).add(min);
	}

	/**
	 * Returns a pseudo-random email string constrained to the requested total length.
	 *
	 * <p>The result is generated as {@code local@domain.cc}, where local and domain
	 * parts are uppercase alphabetic characters and {@code cc} is a two-character
	 * alphabetic suffix.
	 *
	 * @param length The requested total email length
	 * @return A pseudo-random email string
	 */
	public static @Nonnull String randomEmail(int length) {
		int addressLength = (int) Math.floor((length - 2) / 2.0);
		int domainLength = (int) Math.floor((length - 2) / 2.0) - 2;

		char[] address = new char[addressLength];
		for (int i = 0; i < addressLength; i++) {
			address[i] = Character.toChars(65 + (int) (RANDOM.nextDouble() * 26))[0];
		}

		char[] domain = new char[domainLength];
		for (int i = 0; i < domainLength; i++) {
			domain[i] = Character.toChars(65 + (int) (RANDOM.nextDouble() * 26))[0];
		}

		char[] code = new char[2];
		for (int i = 0; i < 2; i++) {
			code[i] = Character.toChars(65 + (int) (RANDOM.nextDouble() * 26))[0];
		}

		return String.valueOf(address) + "@" + String.valueOf(domain) + "." + String.valueOf(code);
	}

	/**
	 * Returns a random value from the enum class
	 * 
	 * @param type The enum class
	 * @param currentValue The current int value of the enum so that it is not chosen again
	 * @return A random enum constant or null if this is a dynamic enum (with no class)
	 */
	public static @Nullable <T extends Enum<?>> T randomEnum(@Nonnull Class<T> type, @Nullable Integer currentValue) {
		int x;
		T[] constants = type.getEnumConstants();
		if (constants == null) { // no enum values - maybe this is a dynamic enum
			return null;
		}

		if (currentValue != null) {
			int currentValueInt = currentValue.intValue();
			do {
				x = RANDOM.nextInt(constants.length);
			} while (x == currentValueInt);
		} else {
			x = RANDOM.nextInt(constants.length);
		}

		return constants[x];
	}

	/**
	 * Returns a random string which complies to the format mask
	 * of the text attribute
	 * 
	 * @param textFormat The format to comply to
	 * @param length The maximum length of the random string
	 * @return A format compliant random string
	 */
	private static @Nonnull String randomFormat(@Nonnull TextFormat textFormat, int length) {

		String mask = textFormat.getMask();
		TextCase textCase = textFormat.getCase();
		String out = new String();

		if (mask != null) {
			for (int i = 0; i < mask.length(); i++) {
				char c = mask.charAt(i);
				switch (c) {
					case '#':
						out += NUMBERS.charAt(RANDOM.nextInt(NUMBERS.length()));
						break;
					case 'A':
						out += ALPHA_NUMERIC.charAt(RANDOM.nextInt(ALPHA_NUMERIC.length()));
						break;
					case 'L':
						out += LETTERS.charAt(RANDOM.nextInt(LETTERS.length()));
						break;
					default:
						out += c;
						break;
				}
			}
		} else if (textCase != null) {
			out = randomString(RANDOM.nextInt(length) + 1);
			switch (textCase) {
				case capital:
					out = StringUtils.capitalize(out);
					break;
				case lower:
					out = out.toLowerCase();
					break;
				case upper:
					out = out.toUpperCase();
					break;
				default:
					break;
			}
		}

		if (out.length() > length) {
			out = StringUtils.left(out, length);
		}

		return out;
	}

	/**
	 * Returns a random number which conforms to any min and max validators set,
	 * otherwise between 0 and 10,000.
	 * 
	 * @param attribute The attribute to generate the random integer for
	 * @return A random integer
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public static @Nonnull Integer randomInteger(@Nonnull Attribute attribute) {
		int min = 0, max = 10000;

		// if there is a min and max make sure it is within the range
		if (attribute instanceof org.skyve.impl.metadata.model.document.field.Integer field) {
			IntegerValidator validator = field.getValidator();
			if (validator != null) {
				Integer validatorMin = validator.getMin();
				if (validatorMin != null) {
					min = validatorMin.intValue();
				}
				Integer validatorMax = validator.getMax();
				if (validatorMax != null) {
					max = validatorMax.intValue();
				}
			}
		}
		else if (attribute instanceof org.skyve.impl.metadata.model.document.field.LongInteger field) {
			LongValidator validator = field.getValidator();
			if (validator != null) {
				Long validatorMin = validator.getMin();
				if (validatorMin != null) {
					min = validatorMin.intValue();
				}
				Long validatorMax = validator.getMax();
				if (validatorMax != null) {
					max = validatorMax.intValue();
				}
			}
		}

		return Integer.valueOf(RANDOM.nextInt((max - min) + 1) + min);
	}

	/**
	 * Returns a random string which complies to the regular
	 * expression of the text attribute. Returns null if this
	 * cannot be achieved.
	 * 
	 * @param regularExpression The regular expression to comply to
	 * @return A regex compliant random string, or null
	 */
	public static @Nullable String randomRegex(@Nonnull String regularExpression, @Nullable Integer length) {
		// strip anchors as they are not supported
		String expression = regularExpression;
		if (regularExpression.startsWith("^") && regularExpression.endsWith("$")) {
			expression = expression.substring(1);
			expression = expression.substring(0, expression.length() - 1);
		}

		Generex generex = new Generex(expression);
		
		// Generate random String matching the regex
		try {
			String result = generex.random();

			// make sure the generated regex does not exceed the attribute's maximum length
			if (length != null) {
				result = StringUtils.truncate(result, length.intValue());
			}

			return result;
		} catch (@SuppressWarnings("unused") Exception e) {
			LOGGER.warn("Couldnt generate compliant string for expression {}", regularExpression);
		}
		return null;
	}

	private static @Nonnull String randomString(int length) {
		char[] guts = new char[length];
		for (int i = 0; i < length; i++) {
			guts[i] = Character.toChars(65 + (int) (RANDOM.nextDouble() * 26))[0];
		}

		return String.valueOf(guts);
	}

	/**
	 * Constructs a random string for the specified {@link Text} attribute. It will attempt
	 * to fill the text based on:
	 * <ul>
	 * <li>the presence of a file with the attribute name, e.g. firstName.txt
	 * <li>the presence of a format mask
	 * <li>a regular expression or other validator
	 * <li>random text
	 * 
	 * @param customerName The name of the current logged in user's customer to locate any test data files
	 * @param module The module this attribute belongs to
	 * @param document The document this attribute belongs to
	 * @param text The attribute to create the random data for
	 * @return A string containing random data for the text attribute
	 * @throws IOException
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public static @Nullable String randomText(@Nullable String customerName, @Nullable Module module, @Nullable Document document, @Nullable Attribute attribute)
			throws IOException {
		if (attribute != null) {
			String fileName = null;
			Integer length = null;

			// check if there is a data map for this field
			if (module != null && document != null) {
				final String key = attributeKey(module, document, attribute.getName());
				if (DATA_MAP_CACHE.containsKey(key)) {
					fileName = DATA_MAP_CACHE.get(key);
					LOGGER.debug("Loaded {} filename from cache", key);
				} else {
					String className = String.format("modules.%1$s.%2$s.%2$sFactory", module.getName(), document.getName());
					LOGGER.debug("Looking for factory class {}", className);
					try {
						Class<?> c = Thread.currentThread().getContextClassLoader().loadClass(className);
						if (c != null) {
							LOGGER.debug("Found class {}", c.getName());
							if (c.isAnnotationPresent(DataMap.class)) {
								DataMap annotation = c.getAnnotation(DataMap.class);
								LOGGER.debug(
										String.format("attributeName: %s fileName: %s", annotation.attributeName(),
												annotation.fileName()));
								if (attribute.getName().equals(annotation.attributeName())) {
									fileName = annotation.fileName();
									DATA_MAP_CACHE.put(key, fileName);
								}
							} else if (c.isAnnotationPresent(SkyveFactory.class)) {
								SkyveFactory annotation = c.getAnnotation(SkyveFactory.class);
								DataMap[] values = annotation.value();
								for (DataMap map : values) {
									LOGGER.debug("attributeName: {} fileName: {}", map.attributeName(), map.fileName());
									if (attribute.getName().equals(map.attributeName())) {
										fileName = map.fileName();
										DATA_MAP_CACHE.put(key, fileName);
										break;
									}
								}
							}
						}
					} catch (@SuppressWarnings("unused") Exception e) {
						// couldn't find the extension file on the classpath
					}
				}

				// check if there is a data file for this field
				LOGGER.debug("Looking for test data file in data/{}.txt", fileName != null ? fileName : attribute.getName());
				String value = randomValueFromFile(customerName, module, document, attribute.getName(), fileName);
				if (value != null) {
					LOGGER.debug("Random {}: {}", attribute.getName(), value);
					return value;
				}
			}

			// check if this string has a format mask
			if (attribute instanceof Text text) {
				length = Integer.valueOf(text.getLength());
				TextFormat format = text.getFormat();
				TextValidator validator = text.getValidator();
				String regularExpression = (validator == null) ? null : validator.getRegularExpression();
				ValidatorType validatorType = (validator == null) ? null : validator.getType();

				if (format != null) {
					// check if it has a format mask and a regex, if so, prefer the regex
					if (regularExpression != null && validatorType == null) {
						// return text matching the regex
						String xeger = randomRegex(regularExpression, length);
						if (xeger != null) {
							return xeger;
						}
					}

					// return text matching the format mask
					return randomFormat(format, length.intValue());
				} else if (regularExpression != null && validatorType == null) {
					// check if this string has a regex and no validator type
					String xeger = randomRegex(regularExpression, length);
					if (xeger != null) {
						return xeger;
					}
				} else {
					// check if this is an email address
					if (ValidatorType.email.equals(validatorType)) {
						return randomEmail(text.getLength());
					} else if (regularExpression != null) {
						// check if this string has a regex via a validator type
						String xeger = randomRegex(regularExpression, length);
						if (xeger != null) {
							return xeger;
						}
					}
				}
			}

			// return random lorem ipsum text
			if (length == null) {
				// set an arbitrary max length for memo fields
				length = Integer.valueOf(2048);
			}
			String value = randomValueFromFile(null, null, null, LOREM);
			if (value != null) {
				String[] sentences = value.split("\\.");
				shuffleArray(sentences);
				int i = 0,
						min = length.intValue() / 3,
						r = RANDOM.nextInt(length.intValue() + 1 - min) + min;

				// keep adding sentences until we hit the length
				StringBuilder b = new StringBuilder();
				while ((b.length() < r) && (i < sentences.length)) {
					b.append(sentences[i]).append(".");
					i++;
					if (b.length() > r || i == sentences.length) {
						String out = b.toString();
						out = out.substring(0, out.length() < r ? out.length() : r).trim();
						if (out.indexOf(".") > 0) {
							// trim to last sentence boundary
							out = out.substring(0, out.lastIndexOf(".") + 1).trim();
						}
						if (! out.isEmpty()) {
							LOGGER.debug("Random {} for {} with length {}({}): {}",
									attribute.getAttributeType(),
									attribute.getName(),
									Integer.valueOf(r),
									length,
									out);
							return out;
						}
					}
				}
			}

			// return random text
			return randomString(length.intValue());
		}

		return null;
	}

	private static @Nullable String randomText(@Nullable Module module, @Nullable Document document, @Nullable Attribute attribute) throws IOException {
		String customerName = null;
		User user = CORE.getUser();
		Customer customer = user.getCustomer();
		customerName = customer.getName();
		return randomText(customerName, module, document, attribute);
	}

	/**
	 * <p>
	 * Returns a random value from the test data file for the specified attribute if
	 * a data file exists, null otherwise. The file name is expected to be within a
	 * <code>data</code> directory on the classpath with the same name (case sensitive)
	 * as the attribute name.
	 * </p>
	 * 
	 * <p>
	 * E.g. <code>src/test/resources/data/postCode.txt</code>
	 * </p>
	 * 
	 * <p>
	 * The file will be cached the first time it is requested, and loaded from memory
	 * for subsequent random value requests.
	 * </p>
	 * 
	 * @param module The module this attribute belongs to
	 * @param document The document this attribute belongs to
	 * @param attributeName The attribute name to return the random value for
	 * @param fileName <em>Optional</em> The filename to load random values for, if it doesn't match the attribute name
	 * @return A random value from the data file if it exists, null otherwise
	 * @throws IOException
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static @Nullable String randomValueFromFile(@Nullable String customerName, final @Nullable Module module, final @Nullable Document document,
			final @Nullable String attributeName,
			final @Nullable String... fileName) throws IOException {
		if (attributeName != null) {
			final String key = attributeKey(module, document, attributeName);

			List<String> values = null;
			if (DATA_CACHE.containsKey(key)) {
				values = DATA_CACHE.get(key);
				LOGGER.debug("Loaded {} list from cache", key);
			} else {
				String fileToLoad = attributeName;
				if (fileName != null && fileName.length == 1 && fileName[0] != null) {
					fileToLoad = fileName[0];
				}

				// default the extension if none specified
				if (fileToLoad != null && !hasExtension(fileToLoad)) {
					fileToLoad = fileToLoad + ".txt";
				}

				LOGGER.debug("Attempting to find on the classpath: data/{}", fileToLoad);
				File file = CORE.getRepository().findResourceFile(String.format("data/%s",
						fileToLoad),
						customerName,
						(module == null) ? null : module.getName());
				// No file means no test data
				if ((file != null) && file.exists()) {
					try (InputStream inputStream = new FileInputStream(file)) {
						values = readFromInputStream(inputStream);
						DATA_CACHE.put(key, values);
						LOGGER.debug("Caching attribute {} with filename {}", key, fileToLoad);
						if (values != null && values.size() > 0) {
							LOGGER.debug("Loaded {} list from {}. Found {} values.",
											attributeName,
											fileToLoad,
											Integer.valueOf(values.size()));
						}
					}
				}
			}

			if (values != null) {
				// return random value or all of lorem
				if (attributeName.equals(LOREM)) {
					return values.stream().collect(Collectors.joining("\n"));
				}
				return values.get(RANDOM.nextInt(values.size()));
			}
		}

		return null;
	}

	/**
	 * Attempts to read a test data file from an input stream and stores each line
	 * as a string in a list.
	 * 
	 * @param inputStream The input stream to read from
	 * @return A list of strings for each line in the file, null if the input stream cannot be read
	 * @throws IOException
	 */
	private static @Nullable List<String> readFromInputStream(@Nullable InputStream inputStream) throws IOException {
		if (inputStream == null) {
			return null;
		}
		List<String> list = new ArrayList<>();
		try (BufferedReader br = new BufferedReader(new InputStreamReader(inputStream))) {
			String line;
			while ((line = br.readLine()) != null) {
				list.add(line);
			}
		}
		return list;
	}

	/**
	 * Shuffles an array using the <a href="http://en.wikipedia.org/wiki/Fisher-Yates_shuffle">Fisher–Yates shuffle</a>.
	 * 
	 * @param arr The array to shuffle
	 */
	private static void shuffleArray(@Nonnull String[] arr) {
		for (int i = arr.length - 1; i > 0; i--) {
			int index = RANDOM.nextInt(i + 1);
			// Simple swap
			String a = arr[index];
			arr[index] = arr[i];
			arr[i] = a;
		}
	}

	// Used by findRandomDocumentQueryResult().
	@SuppressWarnings("java:S2245") // It's ok that this is not cryptographically strong as it's only used for generating test data
	private static Random documentQueryRandom = new Random();
	
	/**
	 * <p>
	 * Returns a random bean tuple from the specified document query
	 * </p>
	 * 
	 * <p>
	 * E.g. <code>src/test/resources/data/postCode.txt</code>
	 * </p>
	 * 
	 * @param q - the query to find a random value from
	 * @return - the random bean from the query result
	 */
	public static @Nullable <T extends Bean> T findRandomDocumentQueryResult(@Nonnull DocumentQuery q) {
		AbstractDocumentQuery aq = ((AbstractDocumentQuery) q);

		aq.clearProjections();
		q.addAggregateProjection(AggregateFunction.Count, Bean.DOCUMENT_ID, "CountOfId");
		Number n = q.scalarResult(Number.class);
		long count = (n == null) ? 0 : n.longValue();

		// we just need a random number
		if (count > Integer.MAX_VALUE) {
			count = Integer.MAX_VALUE;
		} else if (count == 0) {
			return null;
		}

		int randomIndex = (count == 1) ? 0 : documentQueryRandom.nextInt((int) count - 1);

		// get the random record
		aq.clearProjections();
		q.setFirstResult(randomIndex);
		q.setMaxResults(1);

		return q.beanResult();
	}
}
