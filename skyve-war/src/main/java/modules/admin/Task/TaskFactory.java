package modules.admin.Task;

import org.skyve.util.test.SkyveFactory;

/**
 * Turns off the generated domain and action tests for agent tasks: a task saves only with XML that validates against
 * the customer's metadata, and its namespace and sharing change only through its actions, which random data cannot
 * satisfy. {@code TaskH2Test} tests them.
 */
@SkyveFactory(testDomain = false, testAction = false)
public class TaskFactory {
	// builder defaults
}
