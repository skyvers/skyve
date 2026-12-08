package modules.admin.AgentToken;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.repository.customer.CustomerFeatureRoleMetaData;
import org.skyve.impl.util.XMLMetaData;

/**
 * Pins the {@code <agentRoles>} of Skyve's own customers: agents are on in {@code demo}, for {@code admin.AgentUser}
 * only, and off in the others.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AgentRolesMetaDataTest {
	/**
	 * {@code demo} lists {@code admin.AgentUser}; {@code test}, {@code test2} and {@code bizhub} list no agent role.
	 */
	@Test
	void demoListsTheAgentUserRoleAndTheOtherCustomersNone() {
		assertAll(() -> assertEquals(List.of("admin.AgentUser"), agentRoles("demo")),
					() -> assertEquals(List.of(), agentRoles("test")),
					() -> assertEquals(List.of(), agentRoles("test2")),
					() -> assertEquals(List.of(), agentRoles("bizhub")));
	}

	/**
	 * The agent roles a customer's XML lists, as {@code module.role}.
	 */
	private static List<String> agentRoles(String customerName) {
		String file = "src/main/java/customers/" + customerName + '/' + customerName + ".xml";
		List<CustomerFeatureRoleMetaData> roles = XMLMetaData.unmarshalCustomerFile(file).getAgentRoles();
		return roles.stream().map(role -> role.getModuleName() + '.' + role.getName()).toList();
	}
}
