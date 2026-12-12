package org.skyve.impl.bind.gate;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.Map;

import org.skyve.domain.Bean;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.domain.AbstractTransientBean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.AssociationImpl;
import org.skyve.impl.metadata.model.document.CollectionImpl;
import org.skyve.impl.metadata.model.document.ConditionImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Boolean;
import org.skyve.impl.metadata.model.document.field.Colour;
import org.skyve.impl.metadata.model.document.field.Content;
import org.skyve.impl.metadata.model.document.field.Date;
import org.skyve.impl.metadata.model.document.field.DateTime;
import org.skyve.impl.metadata.model.document.field.Decimal10;
import org.skyve.impl.metadata.model.document.field.Decimal5;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Enumeration.EnumeratedValue;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Geometry;
import org.skyve.impl.metadata.model.document.field.Image;
import org.skyve.impl.metadata.model.document.field.Integer;
import org.skyve.impl.metadata.model.document.field.LongInteger;
import org.skyve.impl.metadata.model.document.field.Memo;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.model.document.field.Time;
import org.skyve.impl.metadata.model.document.field.Timestamp;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.module.Module;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The metadata the typer's tests check expressions against: real documents of module {@code test} on a mocked customer
 * and module.
 *
 * <ul>
 * <li>{@code Order}: {@code name} (text), {@code notes} (memo), {@code colour}, {@code amount} (decimal2), {@code rate}
 * (decimal5), {@code factor} (decimal10), {@code quantity} (integer), {@code total} (longInteger), {@code paid} (bool),
 * {@code status} (enumeration {@code Status}: {@code open} "O"/"Open", {@code closed} "C"/"Closed"), {@code due} (date),
 * {@code at} (dateTime), {@code startTime} (time), {@code stamp} (timestamp), {@code photo} (image), {@code file}
 * (content), {@code shape} (geometry), {@code contact} (association to {@code Contact}), {@code lines} (collection of
 * {@code Line}); the condition {@code overdue}; the subtype {@code SpecialOrder}, which adds {@code extra}.</li>
 * <li>{@code Contact}: {@code name} (text), {@code balance} (decimal2), {@code since} (date).</li>
 * <li>{@code Line}, a child of {@code Order}: {@code amount} (decimal2), {@code price} (decimal5), {@code quantity}
 * (integer), {@code description} (text), {@code shipped} (date).</li>
 * </ul>
 *
 * <p>Each document's domain class ({@code DocumentImpl.getBeanClass}) is one of the stand-in classes below, so that
 * registered methods can be typed with no repository.
 */
public final class GateFixture {
	/** A stand-in for a generated domain class: its module and document constants, as generated classes have. */
	public abstract static class FixtureBean extends AbstractTransientBean {
		private static final long serialVersionUID = 1L;

		@Override
		public String getBizModule() {
			return MODULE;
		}

		@Override
		public String getBizKey() {
			return getBizDocument();
		}
	}

	/** A method with a general return type. */
	public interface Named {
		/**
		 * The label.
		 *
		 * @return the label
		 */
		Object label();
	}

	/** The same method with a specific return type. */
	public interface Titled {
		/**
		 * The label.
		 *
		 * @return the label
		 */
		String label();
	}

	/** Inherits both {@code label()} methods, the general one first. */
	public interface Labelled extends Named, Titled {
		// both methods
	}

	/** Inherits both {@code label()} methods, the specific one first. */
	public interface Captioned extends Titled, Named {
		// both methods
	}

	/** The domain class of {@code test.Order}. */
	@SuppressWarnings("static-method") // stand-ins for a domain class's instance methods, which EL calls on the bean
	public static class OrderBean extends FixtureBean {
		private static final long serialVersionUID = 1L;
		/** The module's name, as a generated class declares it. */
		public static final String MODULE_NAME = MODULE;
		/** The document's name, as a generated class declares it. */
		public static final String DOCUMENT_NAME = "Order";

		/** A level, for an enum parameter. */
		@SuppressWarnings("java:S115") // the shape of a generated enumeration's constants
		public enum Level { low, high }

		@Override
		public String getBizDocument() {
			return DOCUMENT_NAME;
		}

		/**
		 * A registered method with no arguments and a decimal result.
		 *
		 * @return zero
		 */
		public Decimal2 grandTotal() {
			return Decimal2.ZERO;
		}

		/**
		 * An overload of {@link #grandTotal()} with a decimal argument.
		 *
		 * @param extra an amount
		 * @return the amount
		 */
		public Decimal2 grandTotal(Decimal2 extra) {
			return extra;
		}

		/**
		 * A registered method with a bean result.
		 *
		 * @return nothing
		 */
		public ContactBean mainContact() {
			return null;
		}

		/**
		 * A registered method with a list of beans as its result.
		 *
		 * @return an empty list
		 */
		public List<LineBean> openLines() {
			return List.of();
		}

		/**
		 * A registered method with a wildcard list of beans as its result.
		 *
		 * @return an empty list
		 */
		public List<? extends LineBean> someLines() {
			return List.of();
		}

		/**
		 * Overloads of which the more specific is called.
		 *
		 * @param prefix text
		 * @return the text
		 */
		public String caption(String prefix) {
			return prefix;
		}

		/**
		 * The less specific overload of {@link #caption(String)}.
		 *
		 * @param prefix anything
		 * @return its text
		 */
		public String caption(Object prefix) {
			return String.valueOf(prefix);
		}

		/**
		 * Overloads neither of which is more specific for two strings.
		 *
		 * @param a text
		 * @param b anything
		 * @return the text
		 */
		public String pair(String a, Object b) {
			return a + b;
		}

		/**
		 * The other overload of {@link #pair(String, Object)}.
		 *
		 * @param a anything
		 * @param b text
		 * @return the text
		 */
		public String pair(Object a, String b) {
			return a + b;
		}

		/**
		 * A primitive parameter.
		 *
		 * @param n a number
		 * @return its text
		 */
		public String sized(int n) {
			return String.valueOf(n);
		}

		/**
		 * A boxed whole parameter, with no other overload.
		 *
		 * @param n a number
		 * @return its text
		 */
		public String counted(java.lang.Integer n) {
			return String.valueOf(n);
		}

		/**
		 * A {@code byte} parameter, which EL wraps a whole number beyond its range into.
		 *
		 * @param n a number
		 * @return its text
		 */
		public String tiny(byte n) {
			return String.valueOf(n);
		}

		/**
		 * A {@code short} parameter, which EL wraps a whole number beyond its range into.
		 *
		 * @param n a number
		 * @return its text
		 */
		public String small(short n) {
			return String.valueOf(n);
		}

		/**
		 * A {@code BigInteger} parameter, which takes any whole number.
		 *
		 * @param n a number
		 * @return its text
		 */
		public String big(java.math.BigInteger n) {
			return String.valueOf(n);
		}

		/**
		 * A variable number of arguments, refused.
		 *
		 * @param names names
		 * @return their number
		 */
		public long tally(String... names) {
			return names.length;
		}

		/**
		 * No result.
		 */
		public void touch() {
			// nothing
		}

		/**
		 * A decimal2 parameter.
		 *
		 * @param amount an amount
		 * @return the amount
		 */
		public Decimal2 scaled(Decimal2 amount) {
			return amount;
		}

		/**
		 * An enum parameter.
		 *
		 * @param level a level
		 * @return its name
		 */
		public String level(Level level) {
			return level.name();
		}

		/**
		 * A {@code long} parameter, which EL would pass a decimal to by dropping its places.
		 *
		 * @param n a number
		 * @return the number
		 */
		public long whole(long n) {
			return n;
		}

		/**
		 * A value of an interface that inherits two {@code label()} methods.
		 *
		 * @return none: the stand-in is never called
		 */
		public Labelled labelled() {
			return null;
		}

		/**
		 * A value of an interface that inherits two {@code label()} methods, in the other order.
		 *
		 * @return none: the stand-in is never called
		 */
		public Captioned captioned() {
			return null;
		}

		/**
		 * A bean of a class with no module or document constants, which is typed as its class.
		 *
		 * @return this
		 */
		public FixtureBean anyBean() {
			return this;
		}

		/**
		 * A parameter of any Skyve decimal.
		 *
		 * @param value a decimal
		 * @return the decimal as text
		 */
		public String decimalOf(Decimal value) {
			return value.toString();
		}

		/**
		 * An {@code int} overload beside an {@code Integer} one: equally specific, so EL cannot choose between them.
		 *
		 * @param n a number
		 * @return the number as text
		 */
		public String boxed(int n) {
			return String.valueOf(n);
		}

		/**
		 * A {@code java.lang.Integer} overload beside an {@code int} one (the fixture imports Skyve's {@code Integer} field class).
		 *
		 * @param n a number
		 * @return the number as text
		 */
		public String boxed(java.lang.Integer n) {
			return String.valueOf(n);
		}

		/**
		 * A method no test registers.
		 *
		 * @return nothing
		 */
		public String notAllowed() {
			return "";
		}
	}

	/** The domain class of {@code test.Contact}. */
	public static class ContactBean extends FixtureBean {
		private static final long serialVersionUID = 1L;
		/** The module's name, as a generated class declares it. */
		public static final String MODULE_NAME = MODULE;
		/** The document's name, as a generated class declares it. */
		public static final String DOCUMENT_NAME = "Contact";

		@Override
		public String getBizDocument() {
			return DOCUMENT_NAME;
		}
	}

	/** The domain class of {@code test.Line}. */
	public static class LineBean extends FixtureBean {
		private static final long serialVersionUID = 1L;
		/** The module's name, as a generated class declares it. */
		public static final String MODULE_NAME = MODULE;
		/** The document's name, as a generated class declares it. */
		public static final String DOCUMENT_NAME = "Line";

		@Override
		public String getBizDocument() {
			return DOCUMENT_NAME;
		}
	}

	/** The module's name. */
	public static final String MODULE = "test";

	/** The customer, a {@link CustomerImpl} so that subtypes are found. */
	public final CustomerImpl customer = mock(CustomerImpl.class);
	/** The module. */
	public final Module module = mock(Module.class);
	/** {@code test.Order}. */
	public final DocumentImpl order;
	/** {@code test.Contact}. */
	public final DocumentImpl contact;
	/** {@code test.Line}. */
	public final DocumentImpl line;
	/** {@code test.SpecialOrder}, which extends {@code Order}. */
	public final DocumentImpl specialOrder;
	/** {@code test.Ghost}: {@code name} (text), and a domain class that cannot be loaded. */
	public final DocumentImpl ghost;
	/** The {@code status} enumeration of {@code Order}. */
	public final Enumeration status;

	/**
	 * Builds the metadata.
	 */
	public GateFixture() {
		when(customer.getModule(MODULE)).thenReturn(module);
		order = document("Order", OrderBean.class);
		status = new Enumeration();
		status.setName("status");
		status.setOwningDocument(order);
		status.getXmlValues().add(value("O", "Open"));
		status.getXmlValues().add(value("C", "Closed"));
		put(order, field(new Text(), "name"), field(new Memo(), "notes"), field(new Colour(), "colour"),
				field(new org.skyve.impl.metadata.model.document.field.Decimal2(), "amount"), field(new Decimal5(), "rate"), field(new Decimal10(), "factor"),
				field(new Integer(), "quantity"), field(new LongInteger(), "total"), field(new Boolean(), "paid"), status,
				field(new Date(), "due"), field(new DateTime(), "at"), field(new Time(), "startTime"),
				field(new Timestamp(), "stamp"), field(new Image(), "photo"), field(new Content(), "file"),
				field(new Geometry(), "shape"), association("contact", "Contact"), collection("lines", "Line"));
		order.getConditions().put("overdue", new ConditionImpl());
		contact = document("Contact", ContactBean.class);
		put(contact, field(new Text(), "name"), field(new org.skyve.impl.metadata.model.document.field.Decimal2(), "balance"), field(new Date(), "since"));
		line = document("Line", LineBean.class);
		line.setParentDocumentName("Order");
		put(line, field(new org.skyve.impl.metadata.model.document.field.Decimal2(), "amount"), field(new Decimal5(), "price"), field(new Integer(), "quantity"),
				field(new Text(), "description"), field(new Date(), "shipped"));
		specialOrder = document("SpecialOrder", OrderBean.class);
		Extends inherits = new Extends();
		inherits.setDocumentName("Order");
		specialOrder.setExtends(inherits);
		put(specialOrder, field(new Text(), "extra"));
		when(customer.getDerivedDocuments(order)).thenReturn(List.of(MODULE + ".SpecialOrder"));
		when(customer.getDerivedDocuments(contact)).thenReturn(List.of());
		when(customer.getDerivedDocuments(line)).thenReturn(List.of());
		when(customer.getDerivedDocuments(specialOrder)).thenReturn(List.of());
		ghost = document("Ghost", null);
		put(ghost, field(new Text(), "name"));
		when(customer.getDerivedDocuments(ghost)).thenReturn(List.of());
	}

	/**
	 * The data-mode context of {@code Order}.
	 *
	 * @param target the target, or {@code null}
	 * @return the context
	 */
	public @Nonnull GateContext data(@Nullable GateType target) {
		return GateContext.data(customer, order, target);
	}

	/**
	 * The metadata-mode context of {@code Order}.
	 *
	 * @param target the target, or {@code null}
	 * @return the context
	 */
	public @Nonnull GateContext metadata(@Nullable GateType target) {
		return GateContext.metadata(customer, order, target);
	}

	/**
	 * A task-mode context whose {@code bean} is {@code Order}'s fields read through the document, with more names.
	 *
	 * @param names the task's inputs and variables, and {@code bean} when given
	 * @param target the target, or {@code null}
	 * @return the context
	 */
	public @Nonnull GateContext task(@Nonnull Map<String, GateType> names, @Nullable GateType target) {
		return GateContext.task(customer, names, target);
	}

	/**
	 * The type of a value of an attribute type.
	 *
	 * @param type the attribute type
	 * @return the type
	 */
	public static @Nonnull GateType value(@Nonnull Attribute.AttributeType type) {
		return new GateType.Value(type, null);
	}

	private DocumentImpl document(String name, @Nullable Class<? extends FixtureBean> beanClass) {
		DocumentImpl result = new FixtureDocument(beanClass);
		result.setOwningModuleName(MODULE);
		result.setName(name);
		when(module.getDocument(customer, name)).thenReturn(result);
		return result;
	}

	/** A document whose domain class is a stand-in, with no repository to load it from (none: it cannot be loaded). */
	private static final class FixtureDocument extends DocumentImpl {
		private static final long serialVersionUID = 1L;

		private final Class<? extends FixtureBean> beanClass;

		FixtureDocument(Class<? extends FixtureBean> beanClass) {
			this.beanClass = beanClass;
		}

		@Override
		@SuppressWarnings("unchecked")
		public <T extends Bean> Class<T> getBeanClass(Customer c) throws ClassNotFoundException {
			if (beanClass == null) {
				throw new ClassNotFoundException("test." + getName() + " has no domain class");
			}
			return (Class<T>) beanClass;
		}
	}

	private static void put(DocumentImpl document, Attribute... attributes) {
		for (Attribute attribute : attributes) {
			document.putAttribute(attribute);
		}
	}

	private static <T extends Field> T field(T field, String name) {
		field.setName(name);
		return field;
	}

	private static EnumeratedValue value(String code, String description) {
		EnumeratedValue result = new EnumeratedValue();
		result.setCode(code);
		result.setDescription(description);
		return result;
	}

	private static AssociationImpl association(String name, String documentName) {
		AssociationImpl result = new AssociationImpl();
		result.setName(name);
		result.setDocumentName(documentName);
		return result;
	}

	private static CollectionImpl collection(String name, String documentName) {
		CollectionImpl result = new CollectionImpl();
		result.setName(name);
		result.setDocumentName(documentName);
		return result;
	}
}
