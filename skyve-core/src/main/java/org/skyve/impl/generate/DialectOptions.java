package org.skyve.impl.generate;

import jakarta.annotation.Nonnull;

/**
 * Enumerates supported SQL/JPA dialect generation options.
 *
 * <p>Used by domain generation tooling to select dialect-specific output.
 */
@SuppressWarnings("java:S115") // Suppress "Constant names should comply with a naming convention" as these are not constants but enum values
public enum DialectOptions {
	// @formatter:off
	/**
	 * H2. Index names include the table, because H2 keeps index names per schema.
	 */
	H2("H2", true, true, 0, 1024), 
	/**
	 * H2 without foreign key indexes. Index names include the table, as for {@link #H2}.
	 */
	H2_NO_INDEXES("H2 without indexes", false, true, 0, 1024), 
	MYSQL_5("MySQL 5", true, false, 64, 1024), 
	MYSQL_5_4_BYTE_CHARSET("MySQL 5 (4 Byte charset)", true, false, 64, 768), 
	MYSQL_8("MySQL 8", true, false, 64, 1024),
	MYSQL_8_4_BYTE_CHARSET("MySQL 8", true, false, 64, 768),
	MSSQL_2014("SQL Server up to 2014", true, true, 128, 900), // SQL Server 2014 and below limits indexes to 900
	MSSQL_2016("SQL Server 2016+", true, true, 128, 1024),
	POSTGRESQL("PostgreSQL", true, true, 63, 1024);
	// @formatter:on

	private final String description;
	private final boolean dataStoreIndexForeignKeys;
	private final boolean dataStoreIndexNamesInGlobalNamespace;
	private final int dataStoreIdentifierCharacterLimit;
	private final int dataStoreBizKeyLength;

	DialectOptions(final @Nonnull String description,
					final boolean dataStoreIndexForeignKeys,
					final boolean dataStoreIndexNamesInGlobalNamespace,
					final int dataStoreIdentifierCharacterLimit,
					final int dataStoreBizKeyLength) {
		this.description = description;
		this.dataStoreIndexForeignKeys = dataStoreIndexForeignKeys;
		this.dataStoreIndexNamesInGlobalNamespace = dataStoreIndexNamesInGlobalNamespace;
		this.dataStoreIdentifierCharacterLimit = dataStoreIdentifierCharacterLimit;
		this.dataStoreBizKeyLength = dataStoreBizKeyLength;
	}

	public int getDataStoreBizKeyLength() {
		return dataStoreBizKeyLength;
	}

	public int getDataStoreIdentifierCharacterLimit() {
		return dataStoreIdentifierCharacterLimit;
	}

	public @Nonnull String getDescription() {
		return description;
	}

	public boolean isDataStoreIndexForeignKeys() {
		return dataStoreIndexForeignKeys;
	}

	public boolean isDataStoreIndexNamesInGlobalNamespace() {
		return dataStoreIndexNamesInGlobalNamespace;
	}
}
