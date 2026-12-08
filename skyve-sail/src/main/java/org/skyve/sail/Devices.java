package org.skyve.sail;

import org.openqa.selenium.Dimension;

@SuppressWarnings("java:S115") // Enum names are SAIL device identifiers.
public enum Devices {
	@SuppressWarnings("java:S1192c") // the same user agent text for several devices
	iphone("Mozilla/5.0 (iPhone; CPU iPhone OS 11_0 like Mac OS X) AppleWebKit/604.1.38 (KHTML, like Gecko) Version/11.0 Mobile/15A372 Safari/604.1", new Dimension(375, 667)),
	iphonePlus("Mozilla/5.0 (iPhone; CPU iPhone OS 11_0 like Mac OS X) AppleWebKit/604.1.38 (KHTML, like Gecko) Version/11.0 Mobile/15A372 Safari/604.1", new Dimension(414, 736)),
	iphoneX("Mozilla/5.0 (iPhone; CPU iPhone OS 11_0 like Mac OS X) AppleWebKit/604.1.38 (KHTML, like Gecko) Version/11.0 Mobile/15A372 Safari/604.1", new Dimension(375, 812)),
	ipad("Mozilla/5.0 (iPad; CPU OS 11_0 like Mac OS X) AppleWebKit/604.1.34 (KHTML, like Gecko) Version/11.0 Mobile/15A5341f Safari/604.1", new Dimension(768, 1024)),
	ipadPro("Mozilla/5.0 (iPad; CPU OS 11_0 like Mac OS X) AppleWebKit/604.1.34 (KHTML, like Gecko) Version/11.0 Mobile/15A5341f Safari/604.1", new Dimension(1024, 1366)),
	pixel("Mozilla/5.0 (Linux; Android 8.0; Pixel 2 Build/OPD3.170816.012) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/65.0.3325.181 Mobile Safari/537.36", new Dimension(411, 731)),
	galaxyS5("Mozilla/5.0 (Linux; Android 5.0; SM-G900P Build/LRX21T) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/65.0.3325.181 Mobile Safari/537.36", new Dimension(360, 640));
	
	@SuppressWarnings("java:S3066") // public fields that apps read: changing them to getters would break callers
	public Dimension resolution;
	@SuppressWarnings("java:S3066") // public fields that apps read: changing them to getters would break callers
	public String userAgentString;
	
	private Devices(String userAgentString, Dimension resolution) {
		this.userAgentString = userAgentString;
		this.resolution = resolution;
	}
}
