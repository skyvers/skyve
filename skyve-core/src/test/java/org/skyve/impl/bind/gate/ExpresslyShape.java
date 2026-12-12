package org.skyve.impl.bind.gate;

import java.util.ArrayList;
import java.util.List;

import org.glassfish.expressly.parser.AstCompositeExpression;
import org.glassfish.expressly.parser.AstDynamicExpression;
import org.glassfish.expressly.parser.AstFunction;
import org.glassfish.expressly.parser.AstString;
import org.glassfish.expressly.parser.ELParser;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Compares the gate's parse of an expression with Expressly's, the reference the gate's syntax must match (decision
 * 138: tests may use Expressly's parser). Both trees are reduced to a {@link Shape}: Expressly's node names without
 * {@code Ast}, with the image of a name, number, property or function and the value of a string.
 *
 * <p>The gate's tree maps to Expressly's as follows. Parentheses leave no node in either. A chain of suffixes
 * (<code>.name</code>, <code>.name(...)</code>, <code>[...]</code>) is one {@code Value} whose first child is the
 * chain's prefix; a suffix whose target was in parentheses (its start differs from the suffix's) starts a new
 * {@code Value} inside, as Expressly's {@code Value(Value(a .b) .c)} for <code>(a.b).c</code>.
 */
final class ExpresslyShape {
	private ExpresslyShape() {
		// static methods only
	}

	/**
	 * A tree reduced to labels.
	 *
	 * @param label the node's label, such as {@code Identifier[a]} or {@code Plus}
	 * @param children the children, in order
	 */
	record Shape(@Nonnull String label, @Nonnull List<Shape> children) {
		/**
		 * Writes the shape as an s-expression.
		 *
		 * @return the s-expression
		 */
		@Override
		public String toString() {
			if (children.isEmpty()) {
				return label;
			}
			StringBuilder result = new StringBuilder(label).append('(');
			for (int i = 0, l = children.size(); i < l; i++) {
				if (i > 0) {
					result.append(' ');
				}
				result.append(children.get(i));
			}
			return result.append(')').toString();
		}
	}

	/**
	 * What Expressly makes of an expression wrapped in <code>${</code> and <code>}</code>.
	 *
	 * @param shape the expression's shape when Expressly reads the text as exactly one <code>${...}</code>, otherwise
	 * 			{@code null}
	 * @param composite {@code true} when Expressly parses the text but not as exactly one <code>${...}</code> (a
	 * 			<code>}</code> ended it early)
	 * @param error the parse error, or {@code null}
	 */
	record Reading(@Nullable Shape shape, boolean composite, @Nullable String error) {
		/**
		 * Tests whether Expressly parses the text at all.
		 *
		 * @return {@code true} when it does
		 */
		boolean parses() {
			return error == null;
		}
	}

	/**
	 * Parses an expression with Expressly.
	 *
	 * @param text the expression without <code>${</code> and <code>}</code>
	 * @return what Expressly makes of it
	 */
	static @Nonnull Reading expressly(@Nonnull String text) {
		org.glassfish.expressly.parser.Node root;
		try {
			root = ELParser.parse("${" + text + '}');
		}
		catch (Exception | StackOverflowError e) {
			return new Reading(null, false, e.getClass().getSimpleName() + ": " + e.getMessage());
		}
		if ((root instanceof AstCompositeExpression) && (root.jjtGetNumChildren() == 1)) {
			org.glassfish.expressly.parser.Node dynamic = root.jjtGetChild(0);
			if ((dynamic instanceof AstDynamicExpression) && (dynamic.jjtGetNumChildren() == 1)) {
				return new Reading(expresslyShape(dynamic.jjtGetChild(0)), false, null);
			}
		}
		return new Reading(null, true, null);
	}

	/**
	 * Reduces an Expressly node to its shape.
	 *
	 * @param node the node
	 * @return the shape
	 */
	static @Nonnull Shape expresslyShape(@Nonnull org.glassfish.expressly.parser.Node node) {
		String name = node.getClass().getSimpleName().substring(3); // without Ast
		String label;
		if (node instanceof AstString string) {
			label = name + '[' + string.getString() + ']';
		}
		else if (node instanceof AstFunction function) {
			label = name + '[' + function.getOutputName() + ']';
		}
		else {
			String image = node.getImage();
			label = (image == null) ? name : name + '[' + image + ']';
		}
		int count = node.jjtGetNumChildren();
		List<Shape> children = new ArrayList<>(count);
		for (int i = 0; i < count; i++) {
			children.add(expresslyShape(node.jjtGetChild(i)));
		}
		return new Shape(label, children);
	}

	/**
	 * Reduces a node of the gate's tree to the shape Expressly would give it.
	 *
	 * @param node the node
	 * @return the shape
	 */
	static @Nonnull Shape shape(@Nonnull Node node) {
		if (node instanceof Node.StringLiteral string) {
			return leaf("String[" + string.value() + ']');
		}
		if (node instanceof Node.WholeLiteral whole) {
			return leaf("Integer[" + whole.text() + ']');
		}
		if (node instanceof Node.DecimalLiteral decimal) {
			return leaf("FloatingPoint[" + decimal.text() + ']');
		}
		if (node instanceof Node.BooleanLiteral bool) {
			return leaf(bool.value() ? "True" : "False");
		}
		if (node instanceof Node.NullLiteral) {
			return leaf("Null");
		}
		if (node instanceof Node.Identifier identifier) {
			return leaf("Identifier[" + identifier.name() + ']');
		}
		if (node instanceof Node.FunctionCall function) {
			return new Shape("Function[" + function.name() + ']', List.of(arguments(function.arguments())));
		}
		if (node instanceof Node.Unary unary) {
			return new Shape(unaryName(unary.operator()), List.of(shape(unary.operand())));
		}
		if (node instanceof Node.Binary binary) {
			return new Shape(binaryName(binary.operator()), List.of(shape(binary.left()), shape(binary.right())));
		}
		if (node instanceof Node.Conditional conditional) {
			return new Shape("Choice", List.of(shape(conditional.condition()), shape(conditional.whenTrue()), shape(conditional.whenFalse())));
		}
		return value(node);
	}

	/**
	 * Reduces a chain of suffixes to Expressly's {@code Value}.
	 *
	 * @param last the last suffix of the chain: a {@link Node.Property}, {@link Node.Index} or {@link Node.MethodCall}
	 * @return the shape
	 */
	private static @Nonnull Shape value(@Nonnull Node last) {
		List<Shape> suffixes = new ArrayList<>();
		Node node = last;
		Node target = target(node);
		while (target != null) {
			suffixes.add(0, suffix(node));
			if ((target.start() != node.start()) || (target(target) == null)) {
				break; // the target was in parentheses, or is the chain's prefix
			}
			node = target;
			target = target(node);
		}
		if (target == null) {
			throw new IllegalStateException("Unexpected node " + last);
		}
		List<Shape> children = new ArrayList<>(suffixes.size() + 1);
		children.add(shape(target));
		children.addAll(suffixes);
		return new Shape("Value", children);
	}

	/**
	 * Returns the target of a suffix node.
	 *
	 * @param node the node
	 * @return the target, or {@code null} when the node is not a suffix
	 */
	private static @Nullable Node target(@Nonnull Node node) {
		if (node instanceof Node.Property property) {
			return property.target();
		}
		if (node instanceof Node.Index index) {
			return index.target();
		}
		if (node instanceof Node.MethodCall call) {
			return call.target();
		}
		return null;
	}

	/**
	 * Reduces a suffix node to Expressly's suffix.
	 *
	 * @param node the suffix node
	 * @return the shape
	 */
	private static @Nonnull Shape suffix(@Nonnull Node node) {
		if (node instanceof Node.Property property) {
			return property.bracketed() ?
					new Shape("BracketSuffix", List.of(leaf("String[" + property.name() + ']'))) :
					leaf("DotSuffix[" + property.name() + ']');
		}
		if (node instanceof Node.Index index) {
			return new Shape("BracketSuffix", List.of(shape(index.index())));
		}
		Node.MethodCall call = (Node.MethodCall) node;
		return new Shape("DotSuffix[" + call.name() + ']', List.of(arguments(call.arguments())));
	}

	/**
	 * Reduces arguments to Expressly's {@code MethodArguments}.
	 *
	 * @param arguments the arguments
	 * @return the shape
	 */
	private static @Nonnull Shape arguments(@Nonnull List<Node> arguments) {
		List<Shape> children = new ArrayList<>(arguments.size());
		for (Node argument : arguments) {
			children.add(shape(argument));
		}
		return new Shape("MethodArguments", children);
	}

	/**
	 * Returns Expressly's node name for a prefix operator.
	 *
	 * @param operator the operator as written
	 * @return the name
	 */
	private static @Nonnull String unaryName(@Nonnull String operator) {
		switch (operator) {
			case "-":
				return "Negative";
			case "!", "not":
				return "Not";
			case "empty":
				return "Empty";
			default:
				throw new IllegalArgumentException(operator);
		}
	}

	/**
	 * Returns Expressly's node name for a binary operator.
	 *
	 * @param operator the operator as written
	 * @return the name
	 */
	@SuppressWarnings("java:S1479") // one case per spelling of EL's operators
	private static @Nonnull String binaryName(@Nonnull String operator) {
		switch (operator) {
			case "+":
				return "Plus";
			case "-":
				return "Minus";
			case "*":
				return "Mult";
			case "/", "div":
				return "Div";
			case "%", "mod":
				return "Mod";
			case "+=":
				return "Concat";
			case "==", "eq":
				return "Equal";
			case "!=", "ne":
				return "NotEqual";
			case "<", "lt":
				return "LessThan";
			case ">", "gt":
				return "GreaterThan";
			case "<=", "le":
				return "LessThanEqual";
			case ">=", "ge":
				return "GreaterThanEqual";
			case "&&", "and":
				return "And";
			case "||", "or":
				return "Or";
			default:
				throw new IllegalArgumentException(operator);
		}
	}

	/**
	 * Makes a shape with no children.
	 *
	 * @param label the label
	 * @return the shape
	 */
	private static @Nonnull Shape leaf(@Nonnull String label) {
		return new Shape(label, List.of());
	}
}
