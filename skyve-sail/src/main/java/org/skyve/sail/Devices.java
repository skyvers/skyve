package org.skyve.sail;

import org.openqa.selenium.Dimension;

/** Names mobile devices by their user agent string and screen size, for a {@link BrowserConfiguration}. */
@SuppressWarnings({
	"java:S115", // the names are SAIL device identifiers that scripts use
	"java:S1192" // several devices share one user agent text, and an enum constant cannot name a constant declared after it
})
public enum Devices {
	/** An iPhone ({@code 375x667}). */
	iphone("Mozilla/5.0 (iPhone; CPU iPhone OS 11_0 like Mac OS X) AppleWebKit/604.1.38 (KHTML, like Gecko) Version/11.0 Mobile/15A372 Safari/604.1", new Dimension(375, 667)),
	/** An iPhone Plus ({@code 414x736}). */
	iphonePlus("Mozilla/5.0 (iPhone; CPU iPhone OS 11_0 like Mac OS X) AppleWebKit/604.1.38 (KHTML, like Gecko) Version/11.0 Mobile/15A372 Safari/604.1", new Dimension(414, 736)),
	/** An iPhone X ({@code 375x812}). */
	iphoneX("Mozilla/5.0 (iPhone; CPU iPhone OS 11_0 like Mac OS X) AppleWebKit/604.1.38 (KHTML, like Gecko) Version/11.0 Mobile/15A372 Safari/604.1", new Dimension(375, 812)),
	/** An iPad ({@code 768x1024}). */
	ipad("Mozilla/5.0 (iPad; CPU OS 11_0 like Mac OS X) AppleWebKit/604.1.34 (KHTML, like Gecko) Version/11.0 Mobile/15A5341f Safari/604.1", new Dimension(768, 1024)),
	/** An iPad Pro ({@code 1024x1366}). */
	ipadPro("Mozilla/5.0 (iPad; CPU OS 11_0 like Mac OS X) AppleWebKit/604.1.34 (KHTML, like Gecko) Version/11.0 Mobile/15A5341f Safari/604.1", new Dimension(1024, 1366)),
	/** A Pixel 2 ({@code 411x731}). */
	pixel("Mozilla/5.0 (Linux; Android 8.0; Pixel 2 Build/OPD3.170816.012) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/65.0.3325.181 Mobile Safari/537.36", new Dimension(411, 731)),
	/** A Galaxy S5 ({@code 360x640}). */
	galaxyS5("Mozilla/5.0 (Linux; Android 5.0; SM-G900P Build/LRX21T) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/65.0.3325.181 Mobile Safari/537.36", new Dimension(360, 640));
	
	/** The device's screen size in pixels. */
	public final Dimension resolution;
	/** The user agent string the device's browser sends. */
	public final String userAgentString;
	
	/**
	 * Creates a device with its user agent string and screen size.
	 *
	 * @param userAgentString	the user agent string the device's browser sends
	 * @param resolution	the screen size in pixels
	 */
	private Devices(String userAgentString, Dimension resolution) {
		this.userAgentString = userAgentString;
		this.resolution = resolution;
	}
}
