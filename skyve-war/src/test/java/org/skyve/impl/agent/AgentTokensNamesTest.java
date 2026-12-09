package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.Arrays;

import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentScope;

import modules.admin.domain.AgentToken;

/**
 * Pins the attribute names that {@link AgentTokens} binds and writes its SQL with (it is in skyve-ext, which cannot see
 * the generated domain), and the agent scopes whose names it stores, to the generated {@code admin.AgentToken}.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AgentTokensNamesTest {
	/**
	 * Each attribute name and the document's name is the generated domain's, and the agent scopes' names are the
	 * generated scope codes, in order.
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
					() -> assertEquals(Arrays.stream(AgentScope.values()).map(AgentScope::name).toList(),
										Arrays.stream(AgentToken.Scope.values()).map(AgentToken.Scope::toCode).toList()));
	}
}
