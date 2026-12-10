package sail.parity;

import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import sail.parity.AuditNormaliser.Operation;

/**
 * Compares the normalised audit rows of a parity run's browser leg with its engine leg's, operation by operation:
 * the rows are aligned by their operation and document (a longest common subsequence, so that one missing row does not
 * shift every row after it), then each aligned pair is compared column by column and value by value. Every difference
 * is reported, as a line of text that says where it is and what each leg saved; a difference that a
 * {@link KnownDifference} of the IT's table matches is accepted with its reason, any other is unexpected.
 *
 * <p>Threading: stateless and thread-safe.
 */
public final class AuditComparison {
	/** What kind of difference a known one is, as the parity report names them. */
	public enum Kind {
		/** A step the engine executor cannot do yet, so the engine leg did not save what the browser leg did. */
		EXECUTOR_GAP("executor gap"),
		/** The engine saves something other than the renderers do. */
		ENGINE("engine difference"),
		/** A renderer saves something other than the engine and the other renderer do. */
		RENDERER("renderer difference"),
		/** Something that legitimately differs between legs that the normaliser does not yet normalise. */
		NORMALISATION("normalisation gap");

		/** The kind in words. */
		private final String words;

		/**
		 * Creates a kind.
		 *
		 * @param words the kind in words; never {@code null}
		 */
		Kind(@Nonnull String words) {
			this.words = words;
		}

		/**
		 * Returns the kind in words.
		 *
		 * @return the words; never {@code null}
		 */
		@Override
		public @Nonnull String toString() {
			return words;
		}
	}

	/**
	 * A difference the IT accepts, with why: an entry of its table of known differences. It accepts at most as many
	 * differences as the IT expects, in the order of the rows, so that a pattern cannot hide more of them: any more are
	 * unexpected.
	 *
	 * @param kind what kind of difference it is; never {@code null}
	 * @param reason why it is accepted, with the oracle code read; never {@code null}
	 * @param pattern found in the text of each difference it accepts; never {@code null}
	 * @param most the most differences it accepts, at least 1
	 */
	public record KnownDifference(@Nonnull Kind kind, @Nonnull String reason, @Nonnull Pattern pattern, int most) {
		/**
		 * Checks it accepts at least one difference.
		 */
		public KnownDifference {
			if (most < 1) {
				throw new IllegalArgumentException("A known difference accepts at least one difference, not " + most);
			}
		}

		/**
		 * Creates a known difference from a regular expression.
		 *
		 * @param kind what kind of difference it is; never {@code null}
		 * @param reason why it is accepted; never {@code null}
		 * @param regex the regular expression found in the text of each difference it accepts; never {@code null}
		 * @param most the most differences it accepts, at least 1
		 */
		public KnownDifference(@Nonnull Kind kind, @Nonnull String reason, @Nonnull String regex, int most) {
			this(kind, reason, Pattern.compile(regex), most);
		}
	}

	/**
	 * One difference between the legs.
	 *
	 * @param text where it is and what each leg saved; never {@code null}
	 * @param accepted the known difference that accepts it, or {@code null} if it is unexpected
	 */
	public record Difference(@Nonnull String text, @Nullable KnownDifference accepted) {
		/**
		 * Returns the difference as a report line.
		 *
		 * @return the line; never {@code null}
		 */
		@Nonnull String line() {
			KnownDifference known = accepted;
			return (known == null) ? ("UNEXPECTED " + text) : ("accepted (" + known.kind() + ": " + known.reason() + ") " + text);
		}
	}

	/**
	 * The comparison of two legs.
	 *
	 * @param browserRows how many rows the browser leg wrote
	 * @param engineRows how many rows the engine leg wrote
	 * @param matched how many rows aligned and had no difference
	 * @param differences every difference, in the order of the rows; never {@code null}
	 * @param unmet the known differences that accepted none, which the table may no longer need; never {@code null}
	 */
	public record Report(int browserRows,
							int engineRows,
							int matched,
							@Nonnull List<Difference> differences,
							@Nonnull List<KnownDifference> unmet) {
		/**
		 * Copies the lists, so that the report cannot change.
		 */
		public Report {
			differences = List.copyOf(differences);
			unmet = List.copyOf(unmet);
		}

		/**
		 * Returns the differences no known difference accepts.
		 *
		 * @return the differences; never {@code null}
		 */
		public @Nonnull List<Difference> unexpected() {
			return differences.stream().filter(d -> d.accepted() == null).toList();
		}

		/**
		 * Returns the report as text: the counts, every difference, and the known differences no longer met.
		 *
		 * @return the text; never {@code null}
		 */
		public @Nonnull String text() {
			StringBuilder result = new StringBuilder(4096);
			List<Difference> surprises = unexpected();
			result.append(String.format("Browser leg %d audit rows, engine leg %d; %d matched; %d differences, %d accepted, %d unexpected%n",
											Integer.valueOf(browserRows),
											Integer.valueOf(engineRows),
											Integer.valueOf(matched),
											Integer.valueOf(differences.size()),
											Integer.valueOf(differences.size() - surprises.size()),
											Integer.valueOf(surprises.size())));
			for (Difference difference : differences) {
				result.append(difference.line()).append('\n');
			}
			for (KnownDifference known : unmet) {
				result.append("no longer met (").append(known.kind()).append(": ").append(known.reason()).append(") /")
						.append(known.pattern().pattern()).append("/ at most ").append(known.most()).append('\n');
			}
			return result.toString();
		}
	}

	/** Not made: the comparison's methods are static. */
	private AuditComparison() {
	}

	/**
	 * Compares two legs' normalised rows.
	 *
	 * @param browser the browser leg's rows, normalised; never {@code null}
	 * @param engine the engine leg's rows, normalised; never {@code null}
	 * @param known the known differences, the IT's table; never {@code null}
	 * @return the report; never {@code null}
	 */
	public static @Nonnull Report compare(@Nonnull List<Operation> browser,
											@Nonnull List<Operation> engine,
											@Nonnull List<KnownDifference> known) {
		List<String> texts = new ArrayList<>();
		int matched = 0;
		int[][] common = commonSubsequence(browser, engine);
		int b = 0;
		int e = 0;
		int browserSize = browser.size();
		int engineSize = engine.size();
		while ((b < browserSize) || (e < engineSize)) {
			Operation browserRow = (b < browserSize) ? browser.get(b) : null;
			Operation engineRow = (e < engineSize) ? engine.get(e) : null;
			if ((browserRow != null) && (engineRow != null) && browserRow.key().equals(engineRow.key())) {
				int before = texts.size();
				compareRows(b, browserRow, e, engineRow, texts);
				if (texts.size() == before) {
					matched++;
				}
				b++;
				e++;
			}
			else if ((browserRow != null) && ((engineRow == null) || (common[b + 1][e] >= common[b][e + 1]))) {
				texts.add("browser only: " + describe("browser", b, browserRow));
				b++;
			}
			else {
				texts.add("engine only: " + describe("engine", e, Objects.requireNonNull(engineRow, "an engine row, as the browser's are used up")));
				e++;
			}
		}
		List<Difference> differences = new ArrayList<>(texts.size());
		Map<KnownDifference, Integer> met = new IdentityHashMap<>();
		for (String text : texts) {
			KnownDifference accepted = accepting(text, known, met);
			if (accepted != null) {
				met.merge(accepted, Integer.valueOf(1), (count, one) -> Integer.valueOf(count.intValue() + one.intValue()));
			}
			differences.add(new Difference(text, accepted));
		}
		List<KnownDifference> unmet = known.stream().filter(k -> ! met.containsKey(k)).toList();
		return new Report(browserSize, engineSize, matched, differences, unmet);
	}

	/**
	 * Returns the lengths of the longest common subsequences of the legs' suffixes, by their keys: entry
	 * {@code [i][j]} is that of the browser rows from {@code i} and the engine rows from {@code j}.
	 *
	 * @param browser the browser leg's rows; never {@code null}
	 * @param engine the engine leg's rows; never {@code null}
	 * @return the table; never {@code null}
	 */
	private static @Nonnull int[][] commonSubsequence(@Nonnull List<Operation> browser, @Nonnull List<Operation> engine) {
		int browserSize = browser.size();
		int engineSize = engine.size();
		int[][] result = new int[browserSize + 1][engineSize + 1];
		for (int i = browserSize - 1; i >= 0; i--) {
			String key = browser.get(i).key();
			for (int j = engineSize - 1; j >= 0; j--) {
				result[i][j] = key.equals(engine.get(j).key()) ? (result[i + 1][j + 1] + 1) : Math.max(result[i + 1][j], result[i][j + 1]);
			}
		}
		return result;
	}

	/**
	 * Compares an aligned pair of rows: each column, each bean of the detail, and each value of each bean.
	 *
	 * @param b the browser row's place in its leg
	 * @param browser the browser row; never {@code null}
	 * @param e the engine row's place in its leg
	 * @param engine the engine row; never {@code null}
	 * @param texts where each difference's text is added; never {@code null}
	 */
	private static void compareRows(int b, @Nonnull Operation browser, int e, @Nonnull Operation engine, @Nonnull List<String> texts) {
		String where = String.format("browser #%d engine #%d %s", Integer.valueOf(b), Integer.valueOf(e), browser.key());
		compareValues(where + " column ", browser.columns(), engine.columns(), texts);
		Map<String, Map<String, Object>> browserNodes = browser.nodes();
		Map<String, Map<String, Object>> engineNodes = engine.nodes();
		Set<String> bindings = new TreeSet<>(browserNodes.keySet());
		bindings.addAll(engineNodes.keySet());
		for (String binding : bindings) {
			Map<String, Object> browserNode = browserNodes.get(binding);
			Map<String, Object> engineNode = engineNodes.get(binding);
			String bean = binding.isEmpty() ? "the record" : binding;
			if (engineNode == null) {
				texts.add(where + " bean " + bean + ": browser only");
			}
			else if (browserNode == null) {
				texts.add(where + " bean " + bean + ": engine only");
			}
			else {
				compareValues(where + " value " + (binding.isEmpty() ? "" : (binding + '.')), browserNode, engineNode, texts);
			}
		}
	}

	/**
	 * Compares two maps of values, name by name.
	 *
	 * @param prefix where the values are, before each name; never {@code null}
	 * @param browser the browser leg's values; never {@code null}
	 * @param engine the engine leg's values; never {@code null}
	 * @param texts where each difference's text is added; never {@code null}
	 */
	private static void compareValues(@Nonnull String prefix,
										@Nonnull Map<String, Object> browser,
										@Nonnull Map<String, Object> engine,
										@Nonnull List<String> texts) {
		Set<String> names = new TreeSet<>(browser.keySet());
		names.addAll(engine.keySet());
		for (String name : names) {
			Object browserValue = browser.get(name);
			Object engineValue = engine.get(name);
			if (! Objects.equals(browserValue, engineValue)) {
				texts.add(prefix + name + ": browser " + quoted(browserValue) + " engine " + quoted(engineValue));
			}
		}
	}

	/**
	 * Describes a row that only one leg wrote.
	 *
	 * @param leg the leg; never {@code null}
	 * @param i the row's place in its leg
	 * @param operation the row; never {@code null}
	 * @return the description; never {@code null}
	 */
	private static @Nonnull String describe(@Nonnull String leg, int i, @Nonnull Operation operation) {
		return leg + " #" + i + ' ' + operation.key() + ' ' + operation.source().describe();
	}

	/**
	 * Quotes a value for a report: a text in double quotes, anything else as it is.
	 *
	 * @param value the value; may be {@code null}
	 * @return the value as text; never {@code null}
	 */
	private static @Nonnull String quoted(@Nullable Object value) {
		return (value instanceof String text) ? ('"' + text + '"') : String.valueOf(value);
	}

	/**
	 * Returns the first known difference whose pattern is found in a difference's text and that has not yet accepted
	 * as many as it may.
	 *
	 * @param text the difference's text; never {@code null}
	 * @param known the known differences; never {@code null}
	 * @param met how many differences each known difference has accepted so far; never {@code null}
	 * @return the known difference, or {@code null} if none accepts it
	 */
	private static @Nullable KnownDifference accepting(@Nonnull String text,
														@Nonnull List<KnownDifference> known,
														@Nonnull Map<KnownDifference, Integer> met) {
		for (KnownDifference each : known) {
			Integer count = met.get(each);
			if (((count == null) || (count.intValue() < each.most())) && each.pattern().matcher(text).find()) {
				return each;
			}
		}
		return null;
	}
}
