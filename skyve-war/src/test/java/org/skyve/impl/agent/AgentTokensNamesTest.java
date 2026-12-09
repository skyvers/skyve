package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import modules.admin.domain.AgentToken;

/**
 * Pins the attribute names that {@link AgentTokens} binds and writes its SQL with (it is in skyve-ext, which cannot see
 * the generated domain), and its scope codes, to the generated {@code admin.AgentToken}.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AgentTokensNamesTest {
	/**
	 * Each attribute name, the document's name and each scope code is the generated domain's.
	 */
	@Test
	void theNamesAreTheGeneratedDomainsNames() {
		assertAll(() -> assertEquals(AgentToken.DOCUMENT_NAME, AgentTokens.AGENT_TOKEN_DOCUMENT_NAME),
					() -> assertEquals(AgentToken.userPropertyName, AgentTokens.USER_ATTRIBUTE_NAME),
					() -> assertEquals(AgentToken.namePropertyName, AgentTokens.NAME_ATTRIBUTE_NAME),
					() -> assertEquals(AgentToken.daysPropertyName, AgentTokens.DAYS_ATTRIBUTE_NAME),
					() -> assertEquals(AgentToken.tokenHashPropertyName, AgentTokens.TOKEN_HASH_ATTRIBUTE_NAME),
					() -> assertEquals(AgentToken.scopePropertyName, AgentTokens.SCOPE_ATTRIBUTE_NAME),
					() -> assertEquals(AgentToken.issuedPropertyName, AgentTokens.ISSUED_ATTRIBUTE_NAME),
					() -> assertEquals(AgentToken.expiresPropertyName, AgentTokens.EXPIRES_ATTRIBUTE_NAME),
					() -> assertEquals(AgentToken.lastUsedPropertyName, AgentTokens.LAST_USED_ATTRIBUTE_NAME),
					() -> assertEquals(AgentTokens.READ_SCOPE, AgentToken.Scope.read.toCode()),
					() -> assertEquals(AgentTokens.WRITE_SCOPE, AgentToken.Scope.write.toCode()));
	}
}
