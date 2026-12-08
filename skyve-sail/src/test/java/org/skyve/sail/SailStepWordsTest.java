package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.sail.language.step.Call;
import org.skyve.metadata.sail.language.step.CallParameter;
import org.skyve.metadata.sail.language.step.Comment;
import org.skyve.metadata.sail.language.step.Execute;
import org.skyve.metadata.sail.language.step.ExecuteAsync;
import org.skyve.metadata.sail.language.step.TestScript;
import org.skyve.metadata.sail.language.step.interaction.session.Login;

/**
 * Tests {@link SailStepWords}: a step in the plain words the media pages show, for the steps and the shapes that
 * {@code SailMediaTest} (in skyve-war, with a whole run page) does not reach.
 */
@SuppressWarnings("static-method")
class SailStepWordsTest {
	@Test
	void anAsynchronousScriptIsRunLikeAScriptAndNamesWhereItsResultGoes() {
		ExecuteAsync async = new ExecuteAsync();
		async.setScript("return window.ready;");
		ExecuteAsync into = new ExecuteAsync();
		into.setScript("callback(1);");
		into.setVariable("answer");
		Execute sync = new Execute();
		sync.setScript("return 1 + 1;");
		sync.setVariable("two");
		assertAll(() -> assertEquals("Run: window.ready", SailStepWords.summary(async)),
					() -> assertEquals("Run: callback(1) (into answer)", SailStepWords.summary(into)),
					() -> assertEquals("Run: 1 + 1 (into two)", SailStepWords.summary(sync)));
	}

	@Test
	void aLoginIsRememberedOnlyWhenItSaysSo() {
		Login plain = new Login();
		plain.setUser("admin");
		Login no = new Login();
		no.setUser("admin");
		no.setRemember(Boolean.FALSE);
		Login yes = new Login();
		yes.setUser("admin");
		yes.setRemember(Boolean.TRUE);
		Login nobody = new Login();
		assertAll(() -> assertEquals("Sign in as admin", SailStepWords.summary(plain)),
					() -> assertEquals("Sign in as admin", SailStepWords.summary(no)),
					() -> assertEquals("Sign in as admin, remembered", SailStepWords.summary(yes)),
					() -> assertEquals("Sign in as ", SailStepWords.summary(nobody)));
	}

	@Test
	void aCallIsItsClassInWordsWithItsParametersAndHidesAPassword() {
		Call call = new Call();
		call.setClassName("org.skyve.sail.call.Outer$ReplaceFrontElevation");
		CallParameter user = new CallParameter();
		user.setName("user");
		user.setValue("sail");
		CallParameter password = new CallParameter();
		password.setName("newPassword");
		password.setValue("Secret1");
		call.getParameters().add(user);
		call.getParameters().add(password);
		call.setVariable("result");
		assertEquals("Replace front elevation (user: sail, newPassword: ********) (into result)", SailStepWords.summary(call));
	}

	@Test
	void aCallWithoutAClassIsJustACall() {
		assertEquals("Call", SailStepWords.summary(new Call()));
	}

	@Test
	void aCommentIsItsTextOnOneLineAndShortenedAtFourHundredCharacters() {
		Comment short1 = new Comment();
		short1.setComment("one\n  two");
		Comment none = new Comment();
		Comment longComment = new Comment();
		longComment.setComment("y".repeat(500));
		assertAll(() -> assertEquals("one two", SailStepWords.summary(short1)),
					() -> assertEquals("", SailStepWords.summary(none)),
					() -> assertEquals("y".repeat(399) + '…', SailStepWords.summary(longComment)));
	}

	@Test
	void aCheckIsItsMessageOrItsScript() {
		TestScript noMessage = new TestScript();
		TestScript scripted = new TestScript();
		scripted.setScript("return a;");
		assertAll(() -> assertEquals("Check: ", SailStepWords.summary(noMessage)),
					() -> assertEquals("Check: a", SailStepWords.summary(scripted)));
	}

	@Test
	void aScriptIsOneLineWithoutAReturnOrASemicolon() {
		assertAll(() -> assertEquals("a + b", SailStepWords.script("  return   a +\n b ;  ")),
					() -> assertEquals("returned", SailStepWords.script("returned")),
					() -> assertEquals("x", SailStepWords.script("x")),
					() -> assertEquals("", SailStepWords.script("return ;")));
	}

	@Test
	void shorteningKeepsTheWholeTextWhenItFits() {
		assertAll(() -> assertEquals("abc", SailStepWords.shorten("abc", 3)),
					() -> assertEquals("ab…", SailStepWords.shorten("abcd", 3)),
					() -> assertEquals("a b", SailStepWords.shorten("  a \n b ", 10)));
	}

	@Test
	void namesAreSplitIntoWordsKeepingAcronymsAndSingleLetters() {
		assertAll(() -> assertEquals("Replace front elevation", SailStepWords.words("ReplaceFrontElevation")),
					() -> assertEquals("Check URL bar", SailStepWords.words("CheckURLBar")),
					() -> assertEquals("Vue list grid2 check", SailStepWords.words("VueListGrid2Check")),
					// a single capital is a word, not an acronym
					() -> assertEquals("Open a tab", SailStepWords.words("OpenATab")),
					// an empty part (two spaces) is skipped
					() -> assertEquals("Open tab", SailStepWords.words("Open  Tab")),
					() -> assertEquals("", SailStepWords.words("")),
					() -> assertEquals("Call", SailStepWords.words("call")));
	}
}
