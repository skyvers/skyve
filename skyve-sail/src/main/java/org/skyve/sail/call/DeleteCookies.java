package org.skyve.sail.call;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.browser.Cookies;

/**
 * Deletes cookies from the leg's browser, HttpOnly ones included, as if they had expired: {@code JSESSIONID} for a
 * session that has ended, with the remember-me cookie for one that can't be signed in again. Plain WebDriver sees only
 * the cookies of the site of the page in front, so open a page of the site first.
 * <ul>
 * <li>{@code names}: the cookie names, comma separated (required)</li>
 * </ul>
 * Its variable, if the step names one, is how many cookies it deleted. Needs {@code COOKIES}, which every browser has.
 */
@SuppressWarnings("java:S1192") // a call's parameter names are its published vocabulary, written as scripts write them
public final class DeleteCookies extends AbstractSailCall {

	/** Takes names. */
	public DeleteCookies() {
		super("names");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Context context) {
		parameters.required("names");
		Cookies cookies = require(context, Cookies.class);
		int deleted = 0;
		for (String name : parameters.list("names")) {
			deleted += cookies.deleteCookies(name);
		}
		return String.valueOf(deleted);
	}
}
