package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Interaction;
import org.skyve.metadata.sail.language.step.interaction.DataEnter;
import org.skyve.web.UserAgentType;

import jakarta.annotation.Nonnull;

/**
 * Records a run's snapshots and video in a headless Chrome, across a browser that is replaced part way through, as a
 * test that starts its browser again does: the video follows the new browser and the run's pages are written. It
 * needs no Skyve server, only Chrome; the pages are {@code data:} URLs. It is in this module for the metadata that
 * marshals each step into the film strip.
 */
@Tag("sail")
@SuppressWarnings("java:S5960") // test-only assertions
class SailMediaVideoSailIT {
	private static final String PAGE = "data:text/html,<title>video</title><p id=p>a page for the video</p>";

	@Nonnull private final PrimeFacesSelenide selenium = new PrimeFacesSelenide();
	@TempDir private Path base;
	private BrowserConfiguration configuration;
	private SailSettings browserSettings;

	@BeforeEach
	void startTheBrowser() {
		// the settings come from the code alone, so that a -Dsail.baseUrl for the other tests does not move this one
		browserSettings = SailSettings.resolve(SailSettings.Environment.none(),
												List.of(SailSettings.code().baseUrl("http://localhost:1/skyve/").layer()));
		configuration = new BrowserConfiguration().browser(BrowserConfiguration.Browsers.chrome);
		selenium.startBrowser(configuration, browserSettings);
	}

	@AfterEach
	void cleanUp() {
		selenium.stopBrowser();
		SailServerLock.releaseAll();
	}

	private static DataEnter step() {
		DataEnter result = new DataEnter();
		result.setBinding("text");
		result.setValue("x");
		return result;
	}

	@Test
	void theVideoFollowsTheBrowserThatTheNextStepUsesAndEndsWithTheRun() throws IOException {
		SailSettings.Environment environment = new SailSettings.Environment(Map.of(), Map.of(), null, base);
		SailSettings settings = SailSettings.resolve(environment, List.of(SailSettings.code().snapshotDir(Path.of("media"))
																					.videoDir(Path.of("video")).layer()));
		Automation automation = new Automation();
		automation.setUxui("desktop");
		automation.setUserAgentType(UserAgentType.desktop);
		Interaction interaction = new Interaction();
		interaction.setName("Interaction");
		automation.getInteractions().add(interaction);

		SailMedia media = SailMedia.start(selenium, automation, settings);
		assertNotNull(media);
		media.stepStarted("Interaction", null, 1, step());
		selenium.driver.get(PAGE);
		media.stepEnded(null);
		// the same browser again: the screencast carries on
		media.stepStarted("Interaction", null, 2, step());
		media.stepEnded(null);
		// a new browser: the first one's screencast is stopped, the new one's started
		selenium.stopBrowser();
		SailServerLock.releaseAll();
		selenium.startBrowser(configuration, browserSettings);
		media.stepStarted("Interaction", null, 3, step());
		selenium.driver.get(PAGE);
		media.stepEnded(null);
		media.finish(true);

		try (Stream<Path> files = Files.walk(base.resolve("video"))) {
			List<String> names = files.map(file -> file.getFileName().toString()).toList();
			assertAll(() -> assertTrue(names.contains("player.html"), names.toString()),
						() -> assertTrue(names.contains("video.js"), names.toString()));
		}
		try (Stream<Path> files = Files.walk(base.resolve("media"))) {
			assertTrue(files.anyMatch(file -> file.getFileName().toString().endsWith("-dataEnter.png")), "the snapshots were taken");
		}
	}
}
