package sail.engine;

/**
 * The column filters of the converters' numbers list that fill the agent's query and rows tools' 20 filter terms, one
 * term each, so that a filter of one more column is over the tools' limit and not supported.
 */
final class TwentyTerms {
	/** The attributes that name the numbers list. */
	static final String NUMBERS = "module=\"kitchensink\" query=\"qConvertersNumbers\" ";
	/** The first column filtered, which a test may filter again or clear. */
	static final String FIRST_COLUMN = "decimal2DollarsAndCents";
	/** The value the first column is filtered by. */
	static final String FIRST_VALUE = "0.01";

	/** Each column and the value it is filtered by with equals, as the converters' numbers script filters them. */
	private static final String[][] FILTERS = {{FIRST_COLUMN, FIRST_VALUE},
												{"decimal2DollarsAndCentsAbsolute", "5.25"},
												{"decimal2Integer", "3"},
												{"decimal2IntegerPercentage", "12%"},
												{"decimal2OneDecimalPlace", "2.3"},
												{"decimal5Integer", "0"},
												{"decimal5IntegerPercentage", "7%"},
												{"decimal5DollarsAndCents", "99.99"},
												{"decimal5TimeDuration", "0:20"},
												{"decimal5OneDecimalPlace", "12.3"},
												{"decimal5TwoDecimalPlaces", "0.00"},
												{"decimal5TwoDecimalPlacesPercentage", "12.50%"},
												{"decimal10Integer", "0"},
												{"decimal10IntegerPercentage", "0%"},
												{"decimal10DollarsAndCents", "12.35"},
												{"decimal10OneDecimalPlace", "0.1"},
												{"decimal10TwoDecimalPlaces", "3.14"},
												{"decimal10TwoDecimalPlacesPercentage", "0.50%"},
												{"simplePercentage", "12%"},
												{"integerSeparator", "0"}};

	/** Prevents instances: the steps are static. */
	private TwentyTerms() {
		// nothing to do
	}

	/**
	 * Builds the twenty filter steps of the numbers list, each naming the list.
	 *
	 * @return the steps
	 */
	static String filters() {
		StringBuilder result = new StringBuilder(4096);
		for (String[] filter : FILTERS) {
			result.append("<listGridFilter ").append(NUMBERS).append("column=\"").append(filter[0])
					.append("\" operator=\"equals\" value=\"").append(filter[1]).append("\" />");
		}
		return result.toString();
	}
}
