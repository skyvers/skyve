package modules.admin;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.Util;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Group.GroupExtension;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.CockpitPreferences;
import modules.admin.domain.User;
import util.AbstractH2TestTruncate;

/**
 * Tests the columns that C2 adds to existing tables: the user's embedded cockpit preference
 * {@code ADM_SecurityUser.cockpit_digest}, which the cockpit reads and writes by SQL, and the two columns of
 * {@code ADM_Notification}. Commits, so each test ends by truncating.
 */
@SuppressWarnings("static-method")
class CockpitPreferencesH2Test extends AbstractH2TestTruncate {
	private static final String SELECT_DIGEST = "select cockpit_digest from ADM_SecurityUser where bizId = :bizId";
	private static final String UPDATE_DIGEST = "update ADM_SecurityUser set cockpit_digest = :digest, bizVersion = bizVersion + 1 where bizId = :bizId";

	@Test
	void aUserSavedWithoutThePreferenceHasANullDigestColumn() {
		UserExtension user = commit(newUser());

		assertNull(user.getCockpit());
		assertNull(digestColumn(user), "null, which the cockpit reads as on");
		User admin = CORE.getPersistence().retrieve(AdminDocument.USER, CORE.getUser().getId());
		assertNotNull(admin);
		assertNull(digestColumn(admin), "the existing admin user");
	}

	@Test
	void theEmbeddedPreferenceIsStoredInTheDigestColumn() {
		UserExtension user = newUser();
		CockpitPreferences preferences = CockpitPreferences.newInstance();
		preferences.setDigest(Boolean.FALSE);
		user.setCockpit(preferences);

		user = commit(user);

		assertEquals(Boolean.FALSE, digestColumn(user));
	}

	@Test
	void aSqlUpdateOfTheDigestIsSeenByALaterReadOfTheUser() {
		Persistence p = CORE.getPersistence();
		UserExtension user = commit(newUser());
		// read through the persistence first, so that a cached copy, if there were one, would hold the old value
		User before = p.retrieve(AdminDocument.USER, user.getBizId());
		assertNotNull(before);
		assertNull(before.getCockpit());

		updateDigest(user, Boolean.FALSE);

		User after = p.retrieve(AdminDocument.USER, user.getBizId());
		assertNotNull(after);
		CockpitPreferences preferences = after.getCockpit();
		assertNotNull(preferences);
		assertEquals(Boolean.FALSE, preferences.getDigest());
		Integer versionBefore = before.getBizVersion();
		assertNotNull(versionBefore);
		assertEquals(Integer.valueOf(versionBefore.intValue() + 1), after.getBizVersion());
	}

	@Test
	void aSqlUpdateOfTheDigestMakesTheSaveOfAUserReadBeforeItFail() {
		Persistence p = CORE.getPersistence();
		UserExtension user = commit(newUser());
		// an administrator has the user open in an edit view: read before the cockpit's update, held between
		// requests with its whole graph loaded, and saved in a later request
		UserExtension open = p.retrieve(AdminDocument.USER, user.getBizId());
		assertNotNull(open);
		Util.populateFully(open);
		p.evictAllCached();

		updateDigest(user, Boolean.FALSE);

		open.setHomeModule("admin");
		assertThrows(OptimisticLockException.class, () -> p.save(open),
						"the bumped bizVersion refuses to write the old preference back");
		p.rollback();
		p.evictAllCached();
		p.begin();
		assertEquals(Boolean.FALSE, digestColumn(user));
	}

	@Test
	void aNotificationSavedWithoutTheMessageColumnsHasThemNull() {
		Persistence p = CORE.getPersistence();
		Notification notification = Notification.newInstance(CORE.getUser());
		notification.setRecipientUserId(CORE.getUser().getId());
		notification.setKind(Kind.system);
		notification.setTitle("Title");
		notification = commit(notification);

		List<Object[]> rows = p.newSQL("select linkMessageId, digestedTime from ADM_Notification where bizId = :bizId")
								.putParameter("bizId", notification.getBizId(), false)
								.tupleResults();

		assertEquals(1, rows.size());
		assertNull(rows.get(0)[0], "linkMessageId");
		assertNull(rows.get(0)[1], "digestedTime");
	}

	/**
	 * Builds an unsaved user, renaming its groups so that no random group name can clash with the admin user's
	 * (group names are unique, and a user needs a role or a group).
	 */
	private static UserExtension newUser() {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		int groupNumber = 0;
		for (GroupExtension group : result.getGroups()) {
			group.setName("Cockpit preferences group " + (++groupNumber));
		}
		return result;
	}

	/**
	 * Saves and commits a bean, and empties the session as the next request's persistence would be.
	 */
	private static <T extends org.skyve.domain.PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	/**
	 * Updates the user's digest column by SQL, as the cockpit does, bumping its bizVersion, and commits.
	 */
	private static void updateDigest(User user, Boolean digest) {
		Persistence p = CORE.getPersistence();
		int updated = p.newSQL(UPDATE_DIGEST)
						.putParameter("digest", digest)
						.putParameter("bizId", user.getBizId(), false)
						.execute();
		assertEquals(1, updated);
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	private static Boolean digestColumn(User user) {
		return CORE.getPersistence().newSQL(SELECT_DIGEST)
				.putParameter("bizId", user.getBizId(), false)
				.scalarResult(Boolean.class);
	}
}
