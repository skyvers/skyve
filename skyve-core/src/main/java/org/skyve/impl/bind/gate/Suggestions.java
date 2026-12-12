package org.skyve.impl.bind.gate;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;

import org.apache.commons.text.similarity.LevenshteinDistance;

import jakarta.annotation.Nonnull;

/**
 * Finds the names a misspelt name may have meant: those within an edit distance of {@value #MAX_DISTANCE}, for the
 * gate's "did you mean" (attributes, enumeration constants, methods and functions).
 *
 * <p>Threading: thread-safe; stateless.
 */
final class Suggestions {
	/** The most edits (insertions, deletions and substitutions of one character) a suggestion may be away. */
	static final int MAX_DISTANCE = 2;
	/** The edit distance, which stops at {@value #MAX_DISTANCE}; immutable, so shared. */
	private static final LevenshteinDistance DISTANCE = new LevenshteinDistance(Integer.valueOf(MAX_DISTANCE));

	/**
	 * Disallows instances: the suggestions are static methods.
	 */
	private Suggestions() {
	}

	/**
	 * Returns the names closest to a name, within {@value #MAX_DISTANCE} edits: those at the least distance, sorted, so
	 * that the result never depends on the candidates' order. A name that differs only in case is closer than any
	 * other.
	 *
	 * <p>Complexity: O(n * l) time, where n is the number of candidates and l the longer name's length, as the distance
	 * stops at {@value #MAX_DISTANCE}.
	 *
	 * @param name the name as written
	 * @param candidates the names it could have meant
	 * @return the closest names, sorted; empty when none is close enough
	 */
	static @Nonnull List<String> closest(@Nonnull String name, @Nonnull Collection<String> candidates) {
		List<String> result = new ArrayList<>();
		int best = MAX_DISTANCE + 1;
		for (String candidate : candidates) {
			if (! candidate.equals(name)) {
				int distance = candidate.equalsIgnoreCase(name) ? 0 : distance(name, candidate);
				if (distance < best) {
					best = distance;
					result.clear();
				}
				if ((distance == best) && (distance <= MAX_DISTANCE) && (! result.contains(candidate))) {
					result.add(candidate);
				}
			}
		}
		result.sort(null);
		return result;
	}

	/**
	 * Returns the edit distance between two names, or {@value #MAX_DISTANCE} + 1 when it is more than that.
	 *
	 * @param a one name
	 * @param b the other
	 * @return the distance
	 */
	private static int distance(@Nonnull String a, @Nonnull String b) {
		int result = DISTANCE.apply(a, b).intValue();
		return (result < 0) ? MAX_DISTANCE + 1 : result;
	}
}
