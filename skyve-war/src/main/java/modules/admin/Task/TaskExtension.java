package modules.admin.Task;

import org.skyve.CORE;
import org.skyve.util.Binder;
import org.skyve.util.Util;

import modules.admin.domain.StoredDefinition;
import modules.admin.domain.Task;

/**
 * Extends {@link Task} with {@code shareTarget}: whom the task's sharing and target name, in words, for the person's
 * question when an agent shares the task (the Share action's {@code agentConfirm}).
 */
public class TaskExtension extends Task {
	private static final long serialVersionUID = 6127309458112460917L;

	/**
	 * Returns whom the sharing and target name, in words, as they are now (unsaved changes included): "no one" for
	 * private, "everyone in the customer", or the kind and the target's name as the Shared With field shows it (its
	 * description among the targets offered); "no one yet" when a kind that needs a target has none.
	 *
	 * @return the words; never {@code null}
	 */
	@Override
	public String getShareTarget() {
		Sharing sharing = getSharing();
		if ((sharing == null) || Sharing.none.equals(sharing)) {
			return Util.nullSafeI18n("admin.task.shareTarget.private");
		}
		if (Sharing.customer.equals(sharing)) {
			return Util.nullSafeI18n("admin.task.shareTarget.customer");
		}
		if (getSharedWith() == null) {
			return Util.nullSafeI18n("admin.task.shareTarget.unchosen");
		}
		String target = Binder.getDisplay(CORE.getCustomer(), this, StoredDefinition.sharedWithPropertyName);
		return Util.nullSafeI18n("admin.task.shareTarget." + sharing.toCode(), target);
	}
}
