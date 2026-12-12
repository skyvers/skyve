package org.skyve.impl.bind.gate;

import java.util.List;

import org.locationtech.jts.geom.Coordinate;
import org.locationtech.jts.geom.Geometry;
import org.locationtech.jts.geom.GeometryFactory;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nullable;

/**
 * Beans of {@link GateFixture}'s documents with a value for every attribute, as its stand-in domain classes with
 * getters, so that a fix can be run through the evaluator with its registered methods, enumeration and relations.
 */
final class FixtureSamples {
	private FixtureSamples() {
		// static methods only
	}

	/** {@code test.Order} and {@code test.SpecialOrder}, with a value for every attribute. */
	@SuppressWarnings({"static-method", "java:S115"}) // getters EL calls on the bean; the shape of a generated enumeration's constants
	public static class SampleOrder extends GateFixture.OrderBean {
		private static final long serialVersionUID = 1L;

		/** {@code status}, as a generated enumeration. */
		public enum Status { open, closed }

		/**
		 * {@code name}, text that reads as a decimal, so that a fix converting text to a decimal runs.
		 *
		 * @return text
		 */
		public String getName() {
			return "1.5";
		}

		/**
		 * {@code notes}.
		 *
		 * @return text
		 */
		public String getNotes() {
			return "notes";
		}

		/**
		 * {@code colour}.
		 *
		 * @return a colour
		 */
		public String getColour() {
			return "#000000";
		}

		/**
		 * {@code amount}.
		 *
		 * @return 1.50
		 */
		public Decimal2 getAmount() {
			return new Decimal2("1.50");
		}

		/**
		 * {@code rate}.
		 *
		 * @return 0.12345
		 */
		public Decimal5 getRate() {
			return new Decimal5("0.12345");
		}

		/**
		 * {@code factor}.
		 *
		 * @return 2.5
		 */
		public Decimal10 getFactor() {
			return new Decimal10("2.5");
		}

		/**
		 * {@code quantity}.
		 *
		 * @return 7
		 */
		public Integer getQuantity() {
			return Integer.valueOf(7);
		}

		/**
		 * {@code total}.
		 *
		 * @return 7
		 */
		public Long getTotal() {
			return Long.valueOf(7);
		}

		/**
		 * {@code paid}.
		 *
		 * @return true
		 */
		public Boolean getPaid() {
			return Boolean.TRUE;
		}

		/**
		 * {@code status}.
		 *
		 * @return open
		 */
		public Status getStatus() {
			return Status.open;
		}

		/**
		 * {@code due}.
		 *
		 * @return today
		 */
		public DateOnly getDue() {
			return new DateOnly();
		}

		/**
		 * {@code at}.
		 *
		 * @return now
		 */
		public DateTime getAt() {
			return new DateTime();
		}

		/**
		 * {@code startTime}.
		 *
		 * @return now
		 */
		public TimeOnly getStartTime() {
			return new TimeOnly();
		}

		/**
		 * {@code stamp}.
		 *
		 * @return now
		 */
		public Timestamp getStamp() {
			return new Timestamp();
		}

		/**
		 * {@code photo}.
		 *
		 * @return a content id
		 */
		public String getPhoto() {
			return "photo";
		}

		/**
		 * {@code file}.
		 *
		 * @return a content id
		 */
		public String getFile() {
			return "file";
		}

		/**
		 * {@code shape}.
		 *
		 * @return a point
		 */
		public Geometry getShape() {
			return new GeometryFactory().createPoint(new Coordinate(1, 2));
		}

		/**
		 * {@code contact}.
		 *
		 * @return a contact
		 */
		public SampleContact getContact() {
			return new SampleContact();
		}

		/**
		 * {@code lines}.
		 *
		 * @return one line
		 */
		public List<SampleLine> getLines() {
			return List.of(new SampleLine());
		}

		/**
		 * The condition {@code overdue}.
		 *
		 * @return false
		 */
		public boolean isOverdue() {
			return false;
		}

		/**
		 * {@code SpecialOrder}'s {@code extra}.
		 *
		 * @return text
		 */
		public String getExtra() {
			return "extra";
		}
	}

	/** {@code test.Contact}, with a value for every attribute. */
	@SuppressWarnings("static-method") // getters EL calls on the bean
	public static class SampleContact extends GateFixture.ContactBean {
		private static final long serialVersionUID = 1L;

		/**
		 * {@code name}.
		 *
		 * @return text
		 */
		public String getName() {
			return "Contact 1";
		}

		/**
		 * {@code balance}.
		 *
		 * @return 10.00
		 */
		public Decimal2 getBalance() {
			return new Decimal2("10.00");
		}

		/**
		 * {@code since}.
		 *
		 * @return today
		 */
		public DateOnly getSince() {
			return new DateOnly();
		}
	}

	/** {@code test.Line}, with a value for every attribute. */
	@SuppressWarnings("static-method") // getters EL calls on the bean
	public static class SampleLine extends GateFixture.LineBean {
		private static final long serialVersionUID = 1L;

		/**
		 * {@code amount}.
		 *
		 * @return 2.00
		 */
		public Decimal2 getAmount() {
			return new Decimal2("2.00");
		}

		/**
		 * {@code price}.
		 *
		 * @return 0.50000
		 */
		public Decimal5 getPrice() {
			return new Decimal5("0.50000");
		}

		/**
		 * {@code quantity}.
		 *
		 * @return 3
		 */
		public Integer getQuantity() {
			return Integer.valueOf(3);
		}

		/**
		 * {@code description}.
		 *
		 * @return text
		 */
		public String getDescription() {
			return "a line";
		}

		/**
		 * {@code shipped}.
		 *
		 * @return today
		 */
		public DateOnly getShipped() {
			return new DateOnly();
		}

		/**
		 * {@code empty}, a boolean {@code FunctionsTest} adds to its own copy of the document, a reserved word as a name.
		 *
		 * @return true
		 */
		public Boolean getEmpty() {
			return Boolean.TRUE;
		}
	}

	/**
	 * Makes a bean of a fixture document.
	 *
	 * @param document the document, or {@code null}
	 * @return the bean, or {@code null} for no document or one with no domain class
	 */
	static @Nullable Bean sample(@Nullable Document document) {
		if (document == null) {
			return null;
		}
		switch (document.getName()) {
			case "Order", "SpecialOrder":
				return new SampleOrder();
			case "Contact":
				return new SampleContact();
			case "Line":
				return new SampleLine();
			default:
				return null;
		}
	}
}
