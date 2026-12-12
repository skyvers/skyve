package org.skyve.impl.bind.gate;

import java.util.List;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A node of the tree {@link ExpressionParser} makes from an expression the gate accepts the syntax of. Every node
 * records the offset in the expression text of the token a message about it points at: a literal or name itself, the
 * operator of an operation, the name after the dot of a property or method, the opening bracket of
 * <code>[...]</code>, the {@code ?} of a conditional. From it a {@link GateProblem} gives the line and column.
 * Parentheses leave no node: the tree's shape gives the grouping.
 *
 * <p>Every node also records its source span, {@link #start()} to {@link #end()}: the text of the whole construct,
 * operands included and enclosing parentheses excluded, so that a replacement can splice an operand's text unchanged.
 *
 * <p>The records that hold other nodes compute {@code equals}, {@code hashCode} and {@code toString} as records do, but
 * by iteration ({@link NodeMethods}), so that they use the same stack however high the tree is.
 */
public sealed interface Node permits Node.StringLiteral, Node.WholeLiteral, Node.DecimalLiteral, Node.BooleanLiteral,
										Node.NullLiteral, Node.Identifier, Node.Property, Node.Index, Node.MethodCall,
										Node.FunctionCall, Node.Unary, Node.Binary, Node.Conditional {
	/**
	 * Returns the offset of the first character of the construct, enclosing parentheses excluded.
	 *
	 * @return the offset, from 0
	 */
	int start();

	/**
	 * Returns the offset just after the last character of the construct, enclosing parentheses excluded.
	 *
	 * @return the offset, from 0
	 */
	int end();

	/**
	 * Returns the offset of the token a message about the node points at.
	 *
	 * @return the offset, from 0
	 */
	int offset();

	/**
	 * A string literal, in single or double quotes.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the opening quote
	 * @param value the literal's value, with its escapes resolved as EL resolves them
	 */
	record StringLiteral(int start, int end, int offset, @Nonnull String value) implements Node {
		// a record
	}

	/**
	 * A whole-number literal, such as {@code 42}. EL gives it as a {@code Long}.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the literal
	 * @param text the literal as written
	 */
	record WholeLiteral(int start, int end, int offset, @Nonnull String text) implements Node {
		// a record
	}

	/**
	 * A decimal or exponent literal, such as {@code 0.1} or {@code 1e3}. EL gives it as a binary {@code Double}, so the
	 * typer refuses it with the {@code Decimal2('0.1')} replacement at the scale of the decimal it meets.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the literal
	 * @param text the literal as written
	 */
	record DecimalLiteral(int start, int end, int offset, @Nonnull String text) implements Node {
		// a record
	}

	/**
	 * {@code true} or {@code false}.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the literal
	 * @param value the literal's value
	 */
	record BooleanLiteral(int start, int end, int offset, boolean value) implements Node {
		// a record
	}

	/**
	 * {@code null}.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the literal
	 */
	record NullLiteral(int start, int end, int offset) implements Node {
		// a record
	}

	/**
	 * A name: a variable of the context ({@code bean}, a task's input), an enumeration's simple name, or a
	 * {@code Decimal} class name before {@code .ZERO}.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the name
	 * @param name the name
	 */
	record Identifier(int start, int end, int offset, @Nonnull String name) implements Node {
		// a record
	}

	/**
	 * A property read: <code>target.name</code>, or <code>target['name']</code> with a string literal.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the name, or of the opening bracket
	 * @param target what the property is read from
	 * @param name the property's name
	 * @param bracketed {@code true} for <code>target['name']</code>
	 */
	record Property(int start, int end, int offset, @Nonnull Node target, @Nonnull String name, boolean bracketed) implements Node {
		/**
		 * Tests equality as a record does, without recursion: see {@link NodeMethods}.
		 *
		 * @param other the other object
		 * @return {@code true} when it is equal
		 */
		@Override
		public boolean equals(@Nullable Object other) {
			return NodeMethods.equal(this, other);
		}

		/**
		 * Returns the hash code, without recursion: see {@link NodeMethods}.
		 *
		 * @return the hash code
		 */
		@Override
		public int hashCode() {
			return NodeMethods.hash(this);
		}

		/**
		 * Returns the record's text, without recursion: see {@link NodeMethods}.
		 *
		 * @return the text
		 */
		@Override
		public String toString() {
			return NodeMethods.print(this);
		}
	}

	/**
	 * An element of a list: <code>target[index]</code> with anything but a string literal between the brackets.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the opening bracket
	 * @param target the list
	 * @param index the index
	 */
	record Index(int start, int end, int offset, @Nonnull Node target, @Nonnull Node index) implements Node {
		/**
		 * Tests equality as a record does, without recursion: see {@link NodeMethods}.
		 *
		 * @param other the other object
		 * @return {@code true} when it is equal
		 */
		@Override
		public boolean equals(@Nullable Object other) {
			return NodeMethods.equal(this, other);
		}

		/**
		 * Returns the hash code, without recursion: see {@link NodeMethods}.
		 *
		 * @return the hash code
		 */
		@Override
		public int hashCode() {
			return NodeMethods.hash(this);
		}

		/**
		 * Returns the record's text, without recursion: see {@link NodeMethods}.
		 *
		 * @return the text
		 */
		@Override
		public String toString() {
			return NodeMethods.print(this);
		}
	}

	/**
	 * A method call: <code>target.name(arguments)</code>.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the method's name
	 * @param target the receiver
	 * @param name the method's name
	 * @param arguments the arguments, in order
	 */
	record MethodCall(int start, int end, int offset, @Nonnull Node target, @Nonnull String name, @Nonnull List<Node> arguments) implements Node {
		/**
		 * Makes the arguments unmodifiable.
		 */
		public MethodCall {
			arguments = List.copyOf(arguments);
		}

		/**
		 * Tests equality as a record does, without recursion: see {@link NodeMethods}.
		 *
		 * @param other the other object
		 * @return {@code true} when it is equal
		 */
		@Override
		public boolean equals(@Nullable Object other) {
			return NodeMethods.equal(this, other);
		}

		/**
		 * Returns the hash code, without recursion: see {@link NodeMethods}.
		 *
		 * @return the hash code
		 */
		@Override
		public int hashCode() {
			return NodeMethods.hash(this);
		}

		/**
		 * Returns the record's text, without recursion: see {@link NodeMethods}.
		 *
		 * @return the text
		 */
		@Override
		public String toString() {
			return NodeMethods.print(this);
		}
	}

	/**
	 * A call in the default namespace: <code>name(arguments)</code>, a function of the gate's list or a
	 * {@code Decimal} constructor such as <code>Decimal2('0.1')</code>.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the name
	 * @param name the function's name
	 * @param arguments the arguments, in order
	 */
	record FunctionCall(int start, int end, int offset, @Nonnull String name, @Nonnull List<Node> arguments) implements Node {
		/**
		 * Makes the arguments unmodifiable.
		 */
		public FunctionCall {
			arguments = List.copyOf(arguments);
		}

		/**
		 * Tests equality as a record does, without recursion: see {@link NodeMethods}.
		 *
		 * @param other the other object
		 * @return {@code true} when it is equal
		 */
		@Override
		public boolean equals(@Nullable Object other) {
			return NodeMethods.equal(this, other);
		}

		/**
		 * Returns the hash code, without recursion: see {@link NodeMethods}.
		 *
		 * @return the hash code
		 */
		@Override
		public int hashCode() {
			return NodeMethods.hash(this);
		}

		/**
		 * Returns the record's text, without recursion: see {@link NodeMethods}.
		 *
		 * @return the text
		 */
		@Override
		public String toString() {
			return NodeMethods.print(this);
		}
	}

	/**
	 * A unary operator: {@code -}, {@code !}, {@code not} or {@code empty}.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the operator
	 * @param operator the operator as written
	 * @param operand the operand
	 */
	record Unary(int start, int end, int offset, @Nonnull String operator, @Nonnull Node operand) implements Node {
		/**
		 * Tests equality as a record does, without recursion: see {@link NodeMethods}.
		 *
		 * @param other the other object
		 * @return {@code true} when it is equal
		 */
		@Override
		public boolean equals(@Nullable Object other) {
			return NodeMethods.equal(this, other);
		}

		/**
		 * Returns the hash code, without recursion: see {@link NodeMethods}.
		 *
		 * @return the hash code
		 */
		@Override
		public int hashCode() {
			return NodeMethods.hash(this);
		}

		/**
		 * Returns the record's text, without recursion: see {@link NodeMethods}.
		 *
		 * @return the text
		 */
		@Override
		public String toString() {
			return NodeMethods.print(this);
		}
	}

	/**
	 * A binary operator, such as {@code +}, {@code div}, {@code ==}, {@code gt}, {@code &&}, {@code or} or {@code +=}.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the operator
	 * @param operator the operator as written
	 * @param left the left operand
	 * @param right the right operand
	 */
	record Binary(int start, int end, int offset, @Nonnull String operator, @Nonnull Node left, @Nonnull Node right) implements Node {
		/**
		 * Tests equality as a record does, without recursion: see {@link NodeMethods}.
		 *
		 * @param other the other object
		 * @return {@code true} when it is equal
		 */
		@Override
		public boolean equals(@Nullable Object other) {
			return NodeMethods.equal(this, other);
		}

		/**
		 * Returns the hash code, without recursion: see {@link NodeMethods}.
		 *
		 * @return the hash code
		 */
		@Override
		public int hashCode() {
			return NodeMethods.hash(this);
		}

		/**
		 * Returns the record's text, without recursion: see {@link NodeMethods}.
		 *
		 * @return the text
		 */
		@Override
		public String toString() {
			return NodeMethods.print(this);
		}
	}

	/**
	 * <code>condition ? whenTrue : whenFalse</code>.
	 *
	 * @param start the offset of the construct's first character
	 * @param end the offset just after the construct's last character
	 * @param offset the offset of the {@code ?}
	 * @param condition the condition
	 * @param whenTrue the value when the condition is true
	 * @param whenFalse the value otherwise
	 */
	record Conditional(int start, int end, int offset, @Nonnull Node condition, @Nonnull Node whenTrue, @Nonnull Node whenFalse) implements Node {
		/**
		 * Tests equality as a record does, without recursion: see {@link NodeMethods}.
		 *
		 * @param other the other object
		 * @return {@code true} when it is equal
		 */
		@Override
		public boolean equals(@Nullable Object other) {
			return NodeMethods.equal(this, other);
		}

		/**
		 * Returns the hash code, without recursion: see {@link NodeMethods}.
		 *
		 * @return the hash code
		 */
		@Override
		public int hashCode() {
			return NodeMethods.hash(this);
		}

		/**
		 * Returns the record's text, without recursion: see {@link NodeMethods}.
		 *
		 * @return the text
		 */
		@Override
		public String toString() {
			return NodeMethods.print(this);
		}
	}
}
