package org.skyve.sail;

import static org.skyve.sail.SailMediaHtml.descriptionHtml;
import static org.skyve.sail.SailMediaHtml.duration;
import static org.skyve.sail.SailMediaHtml.escape;
import static org.skyve.sail.SailMediaHtml.startPage;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.openqa.selenium.json.Json;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

import org.skyve.sail.SailMedia.Frame;
import org.skyve.sail.SailMedia.RunInfo;
import org.skyve.sail.SailMedia.StepRecord;
import org.skyve.sail.SailMedia.Story;

/**
 * A run's pages, for {@link SailMedia}: the film strip ({@code index.html}) and the video player ({@code player.html})
 * with its data ({@code video.js}). Each has a header with the run's title, outcome and timing, links to the other
 * pages, and a Settings pop-up with the run's details and its settings that are not defaults. What the run's suite,
 * workflow and automation say they are for (their descriptions) comes under the header, and each interaction's
 * description under its name.
 */
final class SailRunPages {
	private static final String DD_CLOSE = "</dd>";
	private static final String SPAN_CLOSE = "</span>";
	private static final String SPAN_OPEN = "<span>";
	private static final String A_CLASS_BTN_HREF = "<a class=\"btn\" href=\"";
	private static final String DIV_CLOSE = "</div>";
	/** A setting as {@code name=value (source)}, as {@link SailSettings#describe()} writes it. */
	private static final Pattern SETTING = Pattern.compile("^([\\w.]+)=(.*) \\(([^()]*)\\)$", Pattern.DOTALL);
	/** The list of runs when it is in the directory of runs, beside the run's folder. */
	static final String RUNS_BESIDE = "../index.html";

	/** A run's outcome as a badge: passed, or how many steps failed. */
	private static @Nonnull String outcomeBadge(int failed) {
		return (failed == 0) ? "<span class=\"badge pass\">Passed</span>" : "<span class=\"badge fail\">" + failed + " failed</span>";
	}

	/**
	 * Writes a run page's header: its title, outcome, test and timing, and its place in the list of runs; links to its
	 * other pages, and to the previous and next runs' pages of the same kind; and a Settings button that opens the run's
	 * details and settings in a pop-up. The previous and next run buttons and the place are filled in by
	 * {@code runnav.js} from the directory's {@value SailMedia#RUNS_ORDER_JS}, and stay hidden without it.
	 *
	 * @param out	the page
	 * @param info	the run
	 * @param steps	its steps
	 * @param page	{@code steps} for the film strip, {@code video} for the player
	 * @param extraSub	more for the line under the title (HTML), or empty
	 * @param links	the links, as HTML
	 * @param runsLink	the list of runs, relative to the page
	 */
	private static void runHeader(@Nonnull StringBuilder out, @Nonnull RunInfo info, @Nonnull List<StepRecord> steps, @Nonnull String page,
									@Nonnull String extraSub, @Nonnull String links, @Nonnull String runsLink) {
		int failed = (int) steps.stream().filter(StepRecord::failed).count();
		out.append("<header class=\"top\"><div class=\"heading\"><h1>").append(escape(info.title())).append("</h1><div class=\"sub\">")
			.append(outcomeBadge(failed))
			.append(SPAN_OPEN).append(escape(info.test())).append((info.label() == null) ? "" : " &middot; " + escape(info.label())).append(SPAN_CLOSE)
			.append(SPAN_OPEN).append(escape(info.started())).append(SPAN_CLOSE)
			.append(SPAN_OPEN).append(steps.size()).append(" steps &middot; ").append(duration(SailMedia.runMillis(steps))).append(SPAN_CLOSE)
			.append("<span id=\"runPos\" hidden></span>")
			.append(extraSub).append("</div></div><nav class=\"nav\" data-run=\"").append(escape(info.name())).append("\" data-page=\"").append(page).append("\">")
			.append(links)
			.append("<a id=\"prevRun\" class=\"btn\" hidden>&lsaquo; Run</a>")
			.append(A_CLASS_BTN_HREF).append(escape(runsLink)).append("\">All runs</a>")
			.append("<a id=\"nextRun\" class=\"btn\" hidden>Run &rsaquo;</a>")
			.append("<button class=\"btn\" type=\"button\" popovertarget=\"settings\">Settings</button></nav></header>")
			.append(SailMediaHtml.RUN_NAV_SCRIPT);
		settingsPopup(out, info);
	}

	/**
	 * Writes what a run's suite, workflow and automation say they are for, each under its heading, in an element of the
	 * given tag and class.
	 *
	 * @param story	the run's story
	 * @param tag	the element, such as {@code section}
	 * @param cssClass	its class
	 * @return the HTML, or empty when none of them has a description
	 */
	static @Nonnull String storyHtml(@Nonnull Story story, @Nonnull String tag, @Nonnull String cssClass) {
		StringBuilder parts = new StringBuilder(512);
		if (story.suiteDescription() != null) {
			parts.append("<div class=\"story-part\"><h2>Suite <span class=\"muted\">").append(escape(story.suite())).append("</span></h2>")
					.append(descriptionHtml(story.suiteDescription(), "desc")).append(DIV_CLOSE);
		}
		if (story.workflowDescription() != null) {
			parts.append("<div class=\"story-part\"><h2>Workflow</h2>").append(descriptionHtml(story.workflowDescription(), "desc")).append(DIV_CLOSE);
		}
		if (story.description() != null) {
			parts.append("<div class=\"story-part\"><h2>This run</h2>").append(descriptionHtml(story.description(), "desc")).append(DIV_CLOSE);
		}
		return parts.isEmpty() ? "" : '<' + tag + " class=\"" + cssClass + "\">" + parts + "</" + tag + '>';
	}

	/** Writes the pop-up with a run's details and its settings that are not defaults, with their sources. */
	private static void settingsPopup(@Nonnull StringBuilder out, @Nonnull RunInfo info) {
		out.append("<div id=\"settings\" class=\"pop\" popover><div class=\"pop-head\"><h2>Run details</h2>")
			.append("<button class=\"btn\" type=\"button\" popovertarget=\"settings\" popovertargetaction=\"hide\">Close</button></div><dl>")
			.append("<dt>Test</dt><dd>").append(escape(info.test())).append(DD_CLOSE);
		if (info.label() != null) {
			out.append("<dt>Script</dt><dd>").append(escape(info.label())).append(DD_CLOSE);
		}
		out.append("<dt>Started</dt><dd>").append(escape(info.started())).append(DD_CLOSE)
			.append("<dt>UX/UI</dt><dd>").append(escape(info.uxui())).append(DD_CLOSE)
			.append("<dt>Folder</dt><dd>").append(escape(info.name())).append("</dd></dl>")
			.append("<h3>Settings that are not defaults</h3>");
		if (info.settings().isEmpty()) {
			out.append("<p class=\"muted\">Settings: all defaults</p>");
		}
		else {
			out.append("<dl class=\"settings\">");
			for (String setting : info.settings()) {
				Matcher matcher = SETTING.matcher(setting);
				if (matcher.matches()) {
					out.append("<dt>").append(escape(matcher.group(1))).append("</dt><dd>").append(escape(matcher.group(2)))
						.append(" <span class=\"muted\">(").append(escape(matcher.group(3))).append(")</span></dd>");
				}
				else {
					out.append("<dt></dt><dd>").append(escape(setting)).append(DD_CLOSE);
				}
			}
			out.append("</dl>");
		}
		out.append(DIV_CLOSE);
	}

	/**
	 * Writes the film strip of a run: one row per executed step, under its interaction.
	 *
	 * @param info	the run
	 * @param steps	the executed steps, in order
	 * @param playerLink	the run's video player, relative to the film strip, or null
	 * @return the page
	 */
	static @Nonnull String filmStripHtml(@Nonnull RunInfo info, @Nonnull List<StepRecord> steps, @Nullable String playerLink) {
		return filmStripHtml(info, steps, playerLink, RUNS_BESIDE);
	}

	/**
	 * Writes the film strip of a run, as {@link #filmStripHtml(RunInfo, List, String)} does, with its list of runs where
	 * it is.
	 *
	 * @param runsLink	the list of runs, relative to the film strip
	 */
	static @Nonnull String filmStripHtml(@Nonnull RunInfo info, @Nonnull List<StepRecord> steps, @Nullable String playerLink, @Nonnull String runsLink) {
		StepRecord firstFailure = steps.stream().filter(StepRecord::failed).findFirst().orElse(null);
		StringBuilder result = new StringBuilder(8192 + (steps.size() * 768));
		startPage(result, info.title() + " · steps", "", null);
		runHeader(result, info, steps, "steps",
					(firstFailure == null) ? "" : "<a href=\"#step-" + firstFailure.sequence() + "\">Jump to the first failure</a>",
					(playerLink == null) ? "" : A_CLASS_BTN_HREF + escape(playerLink) + "\">Video</a>",
					runsLink);
		result.append("<main class=\"content\">").append(storyHtml(info.story(), "section", "story card"))
				.append("<div class=\"card table-wrap\"><table class=\"strip\"><thead><tr><th>#</th><th>Step</th>")
				.append("<th>Outcome</th><th>Time</th><th>Screenshot</th></tr></thead><tbody>");
		String group = null;
		for (StepRecord step : steps) {
			if (! step.procedure().equals(group)) {
				group = step.procedure();
				result.append("<tr class=\"group\"><td colspan=\"5\">").append(escape(group))
						.append(descriptionHtml(step.procedureDescription(), "desc")).append("</td></tr>");
			}
			result.append("<tr id=\"step-").append(step.sequence()).append('"').append(step.failed() ? " class=\"fail\"" : "").append('>')
					.append("<td class=\"num\">").append(step.sequence()).append("</td>")
					.append("<td><div class=\"summary\">").append(escape(step.summary())).append(DIV_CLOSE);
			if (step.failed()) {
				result.append("<div class=\"failure\">").append(escape(step.failure())).append(DIV_CLOSE);
			}
			result.append("<code class=\"xml\">").append(escape(step.xml())).append("</code></td><td>")
					.append(step.failed() ? "<span class=\"badge fail\">failed</span>" : "<span class=\"badge pass\">passed</span>")
					.append("</td><td class=\"num\">").append(duration(step.endMillis() - step.startMillis())).append("</td><td class=\"shot\">");
			if (step.screenshot() != null) {
				String file = escape(step.screenshot());
				result.append("<a target=\"_blank\" rel=\"noopener\" href=\"").append(file).append("\"><img loading=\"lazy\" src=\"").append(file).append("\" alt=\"step ")
						.append(step.sequence()).append("\"></a>");
			}
			if (step.source() != null) {
				result.append("<a class=\"small\" target=\"_blank\" rel=\"noopener\" href=\"").append(escape(step.source())).append("\">page source</a>");
			}
			result.append("</td></tr>");
		}
		result.append("</tbody></table></div></main></body></html>\n");
		return result.toString();
	}

	/**
	 * Writes the player's data: the frames with their times and the steps with theirs, as a script the static player
	 * loads (a page opened from the file system cannot fetch JSON).
	 *
	 * @param info	the run
	 * @param frames	the frames, in order
	 * @param steps	the executed steps, in order
	 * @param filmStripLink	the run's film strip, relative to the player, or null
	 * @return the script
	 */
	static @Nonnull String videoScript(@Nonnull RunInfo info, @Nonnull List<Frame> frames, @Nonnull List<StepRecord> steps, @Nullable String filmStripLink) {
		List<Map<String, Object>> stepData = new ArrayList<>(steps.size());
		String group = null;
		for (StepRecord step : steps) {
			Map<String, Object> data = new LinkedHashMap<>();
			data.put("n", Integer.valueOf(step.sequence()));
			data.put("p", step.procedure());
			// the interaction's description, once: on the first step of its group, where the player heads the group
			if ((! step.procedure().equals(group)) && (step.procedureDescription() != null)) {
				data.put("pd", step.procedureDescription());
			}
			group = step.procedure();
			data.put("d", step.summary());
			data.put("x", step.xml());
			data.put("s", Long.valueOf(step.startMillis()));
			data.put("e", Long.valueOf(step.endMillis()));
			if (step.failed()) {
				data.put("f", step.failure());
			}
			stepData.add(data);
		}
		List<Object> frameData = new ArrayList<>(frames.size());
		for (Frame frame : frames) {
			frameData.add(List.of(frame.file(), Long.valueOf(frame.millis())));
		}
		Map<String, Object> video = new LinkedHashMap<>();
		video.put("title", info.title());
		video.put("test", info.test() + ((info.label() == null) ? "" : " · " + info.label()));
		video.put("started", info.started());
		video.put("settings", info.settings());
		video.put("filmStrip", filmStripLink);
		video.put("frames", frameData);
		video.put("steps", stepData);
		return "window.SAIL_VIDEO = " + new Json().toJson(video) + ";\n";
	}

	/**
	 * Writes the player page, which plays {@code video.js}'s frames at their real timing, fitted to the window, with
	 * the running step's caption under them and the steps, by interaction, beside them.
	 *
	 * @param info	the run
	 * @param steps	the executed steps, in order
	 * @param filmStripLink	the run's film strip, relative to the player, or null
	 * @return the page
	 */
	static @Nonnull String playerHtml(@Nonnull RunInfo info, @Nonnull List<StepRecord> steps, @Nullable String filmStripLink) {
		return playerHtml(info, steps, filmStripLink, RUNS_BESIDE);
	}

	/**
	 * Writes the video player of a run, as {@link #playerHtml(RunInfo, List, String)} does, with its list of runs where
	 * it is.
	 *
	 * @param runsLink	the list of runs, relative to the player
	 */
	static @Nonnull String playerHtml(@Nonnull RunInfo info, @Nonnull List<StepRecord> steps, @Nullable String filmStripLink, @Nonnull String runsLink) {
		StringBuilder result = new StringBuilder(16384);
		startPage(result, info.title() + " · video", SailMediaHtml.PLAYER_STYLE, "player-page");
		runHeader(result, info, steps, "video", "",
					(filmStripLink == null) ? "" : A_CLASS_BTN_HREF + escape(filmStripLink) + "\">Steps</a>",
					runsLink);
		String story = storyHtml(info.story(), "div", "story");
		if (! story.isEmpty()) {
			// folded, so that the video keeps the window's height until it is opened
			result.append("<details class=\"story-bar\"><summary>What this run tests</summary>").append(story).append("</details>");
		}
		result.append("<div class=\"toolbar\"><button id=\"play\" class=\"btn primary\" type=\"button\">Play</button>")
				.append("<button id=\"prev\" class=\"btn\" type=\"button\" title=\"Previous step (left arrow)\">&lsaquo; Step</button>")
				.append("<button id=\"next\" class=\"btn\" type=\"button\" title=\"Next step (right arrow)\">Step &rsaquo;</button>")
				.append("<label>Speed <select id=\"speed\"><option value=\"0.5\">0.5x</option><option value=\"1\" selected>1x</option>")
				.append("<option value=\"2\">2x</option><option value=\"4\">4x</option><option value=\"8\">8x</option></select></label>")
				.append("<input id=\"seek\" type=\"range\" min=\"0\" value=\"0\" aria-label=\"Position\"><span id=\"clock\" class=\"num\"></span></div>")
				.append("<main class=\"stage\"><section class=\"screen\"><div class=\"frame-box\"><img id=\"frame\" alt=\"The browser\"></div>")
				.append("<div id=\"caption\" class=\"card caption\"></div></section>")
				.append("<aside class=\"card steps-panel\"><div class=\"panel-head\">Steps <span class=\"muted\">click to jump; space plays</span></div>")
				.append("<div id=\"steps\"></div></aside></main>")
				.append("<script src=\"video.js\"></script>").append(SailMediaHtml.PLAYER_SCRIPT).append("</body></html>\n");
		return result.toString();
	}

	private SailRunPages() {
		// static methods only
	}
}
