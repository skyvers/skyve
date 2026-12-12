package org.skyve.impl.bind.gate;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;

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

	private Suggestions() {
		// static methods only
	}

	/**
	 * Returns the names closest to a name, within {@value #MAX_DISTANCE} edits: those at the least distance, sorted, so
	 * that the result never depends on the candidates' order. A name that differs only in case is closer than any
	 * other.
	 *
	 * <p>Complexity: O(n * l * m) time, where n is the number of candidates and l and m the names' lengths.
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
				int distance = candidate.equalsIgnoreCase(name) ? 0 : distance(name, candidate, Math.min(best, MAX_DISTANCE));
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
	 * Returns the edit distance between two names, or a number above {@code limit} as soon as it must exceed it.
	 *
	 * @param a one name
	 * @param b the other
	 * @param limit the distance beyond which the exact value does not matter
	 * @return the distance, or more than {@code limit}
	 */
	static int distance(@Nonnull String a, @Nonnull String b, int limit) {
		int aLength = a.length();
		int bLength = b.length();
		if (Math.abs(aLength - bLength) > limit) {
			return limit + 1;
		}
		int[] previous = new int[bLength + 1];
		int[] current = new int[bLength + 1];
		for (int j = 0; j <= bLength; j++) {
			previous[j] = j;
		}
		for (int i = 1; i <= aLength; i++) {
			current[0] = i;
			int rowBest = i;
			char c = a.charAt(i - 1);
			for (int j = 1; j <= bLength; j++) {
				int cost = (c == b.charAt(j - 1)) ? 0 : 1;
				current[j] = Math.min(Math.min(current[j - 1] + 1, previous[j] + 1), previous[j - 1] + cost);
				rowBest = Math.min(rowBest, current[j]);
			}
			if (rowBest > limit) {
				return limit + 1;
			}
			int[] swap = previous;
			previous = current;
			current = swap;
		}
		return previous[bLength];
	}
}
