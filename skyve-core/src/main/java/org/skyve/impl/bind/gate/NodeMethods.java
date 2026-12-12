package org.skyve.impl.bind.gate;

import java.lang.reflect.RecordComponent;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.List;
import java.util.Objects;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The {@code equals}, {@code hashCode} and {@code toString} of the {@link Node} records that hold other nodes, computed
 * by iteration with a stack of their own. A record's own methods recurse on its components, and run interpreted (before
 * the JIT compiles them) each level of a tree costs about 2 KB of the thread's stack: measured in a fresh JVM, the
 * first {@code equals}, {@code hashCode} and {@code toString} of a tree 128 nodes high needed up to 370 KB of stack,
 * and of one 256 high up to 620 KB. These use the same stack at any height, and give what the records' own methods
 * give: equal when the trees have the same kinds and components, and the record's text, such as
 * <code>Binary[start=0, end=3, offset=1, operator=+, left=..., right=...]</code>.
 *
 * <p>The records without nodes (literals and names) keep their own methods, which do not recurse.
 *
 * <p>Complexity: O(n) time and space in the number of nodes.
 */
final class NodeMethods {
	/** What {@link Walk#next()} returns after the last part. */
	private static final Object END = new Object();

	/** The component names of each record, in order, for {@link #print(Node)}. */
	private static final ClassValue<String[]> NAMES = new ClassValue<>() {
		@Override
		protected String[] computeValue(Class<?> type) {
			RecordComponent[] components = type.getRecordComponents();
			String[] result = new String[components.length];
			for (int i = 0; i < components.length; i++) {
				result[i] = components[i].getName();
			}
			return result;
		}
	};

	/**
	 * Not made.
	 */
	private NodeMethods() {
	}

	/**
	 * Tests whether a node equals another object, as the record's own {@code equals} would.
	 *
	 * @param node the node
	 * @param other the other object
	 * @return {@code true} when the other is a node of the same kind with equal components
	 */
	static boolean sameTree(@Nonnull Node node, @Nullable Object other) {
		if (node == other) {
			return true;
		}
		if ((other == null) || (other.getClass() != node.getClass())) {
			return false;
		}
		Walk mine = new Walk(node);
		Walk theirs = new Walk((Node) other);
		Object part = mine.next();
		while (Objects.equals(part, theirs.next())) {
			if (part == END) {
				return true;
			}
			part = mine.next();
		}
		return false;
	}

	/**
	 * Returns a node's hash code, the same for equal nodes.
	 *
	 * @param node the node
	 * @return the hash code
	 */
	static int hash(@Nonnull Node node) {
		int result = 1;
		Walk walk = new Walk(node);
		Object part = walk.next();
		while (part != END) {
			result = 31 * result + part.hashCode();
			part = walk.next();
		}
		return result;
	}

	/**
	 * Returns a node's text, as the record's own {@code toString} would.
	 *
	 * @param node the node
	 * @return the text
	 */
	static @Nonnull String print(@Nonnull Node node) {
		StringBuilder result = new StringBuilder(64);
		Deque<Object> pending = new ArrayDeque<>();
		pending.push(node);
		while (! pending.isEmpty()) {
			Object item = pending.pop();
			if (item instanceof Node child) {
				printNode(child, result, pending);
			}
			else if (item instanceof List<?> list) {
				pushList(list, pending);
			}
			else {
				result.append(item);
			}
		}
		return result.toString();
	}

	/**
	 * Prints a literal or a name, whose own {@code toString} does not recurse, or pushes the pieces of a record that
	 * holds nodes: its name, each component's name and value, and the closing bracket.
	 *
	 * @param node the node
	 * @param result the text so far
	 * @param pending the pieces still to print, the next on top
	 */
	private static void printNode(@Nonnull Node node, @Nonnull StringBuilder result, @Nonnull Deque<Object> pending) {
		Object[] values = components(node);
		if (values == null) {
			result.append(node);
			return;
		}
		Class<?> type = node.getClass();
		String[] names = NAMES.get(type);
		pending.push("]");
		for (int i = values.length - 1; i >= 0; i--) {
			pending.push(printable(values[i]));
			pending.push(((i == 0) ? "" : ", ") + names[i] + '=');
		}
		pending.push(type.getSimpleName() + '[');
	}

	/**
	 * Pushes the pieces of a list: its brackets, and its elements with commas between them.
	 *
	 * @param list the list
	 * @param pending the pieces still to print, the next on top
	 */
	private static void pushList(@Nonnull List<?> list, @Nonnull Deque<Object> pending) {
		pending.push("]");
		for (int i = list.size() - 1; i >= 0; i--) {
			pending.push(list.get(i));
			if (i > 0) {
				pending.push(", ");
			}
		}
		pending.push("[");
	}

	/**
	 * Returns a component's value as {@link #print(Node)} keeps it: a node or a list of nodes to print in turn, and
	 * anything else as its text.
	 *
	 * @param value the value
	 * @return the value to print
	 */
	private static @Nonnull Object printable(@Nonnull Object value) {
		return ((value instanceof Node) || (value instanceof List<?>)) ? value : String.valueOf(value);
	}

	/**
	 * Returns the components of a record that holds other nodes, in the record's order.
	 *
	 * @param node the node
	 * @return the components, or {@code null} for a literal or a name
	 */
	private static @Nullable Object[] components(@Nonnull Node node) {
		Integer start = Integer.valueOf(node.start());
		Integer end = Integer.valueOf(node.end());
		Integer offset = Integer.valueOf(node.offset());
		if (node instanceof Node.Binary binary) {
			return new Object[] {start, end, offset, binary.operator(), binary.left(), binary.right()};
		}
		if (node instanceof Node.Unary unary) {
			return new Object[] {start, end, offset, unary.operator(), unary.operand()};
		}
		if (node instanceof Node.Property property) {
			return new Object[] {start, end, offset, property.target(), property.name(), Boolean.valueOf(property.bracketed())};
		}
		if (node instanceof Node.Index index) {
			return new Object[] {start, end, offset, index.target(), index.index()};
		}
		if (node instanceof Node.MethodCall call) {
			return new Object[] {start, end, offset, call.target(), call.name(), call.arguments()};
		}
		if (node instanceof Node.FunctionCall call) {
			return new Object[] {start, end, offset, call.name(), call.arguments()};
		}
		if (node instanceof Node.Conditional conditional) {
			return new Object[] {start, end, offset, conditional.condition(), conditional.whenTrue(), conditional.whenFalse()};
		}
		return null;
	}

	/**
	 * Walks a tree in prefix order, giving its parts one at a time: for a record that holds nodes, its class and then its
	 * components in order (a list as its size and then its elements); for a literal or a name, the node itself. Two
	 * trees are equal when their walks give equal parts.
	 */
	private static final class Walk {
		/** The parts still to give, the next on top. */
		private final Deque<Object> pending = new ArrayDeque<>();

		/**
		 * Starts a walk.
		 *
		 * @param root the tree
		 */
		private Walk(@Nonnull Node root) {
			pending.push(root);
		}

		/**
		 * Returns the next part.
		 *
		 * @return the part, or {@link NodeMethods#END} after the last
		 */
		private @Nonnull Object next() {
			if (pending.isEmpty()) {
				return END;
			}
			Object item = pending.pop();
			if (item instanceof Node node) {
				Object[] values = components(node);
				if (values == null) {
					return node; // a literal or a name compares and hashes by its own methods, which do not recurse
				}
				for (int i = values.length - 1; i >= 0; i--) {
					pending.push(values[i]);
				}
				return node.getClass();
			}
			if (item instanceof List<?> list) {
				for (int i = list.size() - 1; i >= 0; i--) {
					pending.push(list.get(i));
				}
				return Integer.valueOf(list.size());
			}
			return item;
		}
	}
}
