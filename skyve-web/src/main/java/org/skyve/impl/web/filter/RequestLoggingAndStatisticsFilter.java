package org.skyve.impl.web.filter;

import java.io.IOException;
import java.security.Principal;
import java.util.Enumeration;
import java.util.Locale;
import java.util.Set;

import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.WebStatsUtil;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.WebContainer;
import org.skyve.impl.web.service.agent.mcp.McpServlet;
import org.skyve.util.logging.Category;
import org.skyve.util.monitoring.Measure;
import org.skyve.util.monitoring.Monitoring;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebContext;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.ServletRequest;
import jakarta.servlet.ServletResponse;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;

/**
 * Log and collect stats on requests, if this is not a static resource. The HTTP trace masks credentials: passwords,
 * tokens and the {@code Authorization}, {@code Proxy-Authorization} and {@code Cookie} headers. A request to the MCP
 * endpoint ({@link McpServlet#PATH}) neither reads the session nor counts a hit.
 */
public class RequestLoggingAndStatisticsFilter extends ExcludeStaticFilter {

    private static final Logger HTTP_LOGGER = Category.HTTP.logger();
    private static final Logger COMMAND_LOGGER = Category.COMMAND.logger();

	/** What the trace logs in place of a credential. */
	static final String MASK = "***";
	/** The start of an agent token, which the trace never logs. */
	private static final String AGENT_TOKEN_PREFIX = "skyve_";
	/** The lower case text of a parameter name or value that the trace masks as a password. */
	private static final String PASSWORD = "password";
	/** The lower case text of a parameter name that the trace masks as a token. */
	private static final String TOKEN = "token";
	/** The longest parameter value the trace logs; a longer one is logged as its length. */
	private static final int MAXIMUM_LOGGED_VALUE_LENGTH = 51200; // 50K
	/** The lower case names of the request headers that carry credentials, which the trace masks. */
	private static final Set<String> CREDENTIAL_HEADERS = Set.of("authorization", "proxy-authorization", "cookie");

    @Override
	public void doFilter(@SuppressWarnings("null") @Nonnull ServletRequest request,
						@SuppressWarnings("null") @Nonnull ServletResponse response,
						@SuppressWarnings("null") @Nonnull FilterChain chain)
	throws IOException, ServletException {
		HttpServletRequest httpRequest = (HttpServletRequest) request;
    	if (staticURLPrefix(httpRequest)) {
    		chain.doFilter(request, response);
    		return;
    	}

		try {
			// Set the request and response in WebContainer
			WebContainer.setHttpServletRequestResponse((HttpServletRequest) request, (HttpServletResponse) response);

			if (UtilImpl.HTTP_TRACE) {
				log(httpRequest);
			}

			// the MCP endpoint authenticates a bearer token and never a session: it neither reads one nor counts a hit
			UserImpl user = null;
			if (! McpServlet.PATH.equals(httpRequest.getServletPath())) {
				HttpSession session = httpRequest.getSession(false);
				user = (session == null) ? null : (UserImpl) session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME);
			}

			try {
				// It is possible that the user has not been determined for
				// this web request yet, so ignore this stat as these
				// types of requests are few and far between.
				if (user != null) {
					String userAgentHeader = httpRequest.getHeader("User-Agent");
					UserAgentType userAgentType = UserAgent.detectType(httpRequest);
					WebStatsUtil.recordHit(user, userAgentHeader, userAgentType);
				}
				else {
					if (UtilImpl.COMMAND_TRACE) COMMAND_LOGGER.info("DIDNT RECORD HIT AS WE ARE NOT LOGGED IN");
				}
			}
			catch (Exception e) {
				throw new ServletException(e);
			}
			finally {
				Monitoring.start();

				// pass the request/response on
				chain.doFilter(request, response);

				Measure measure = Monitoring.end();

				if (UtilImpl.HTTP_TRACE) {
					HTTP_LOGGER.info("******************************* TIMING/RESOURCES *******************************");
					String log = String.format("TIME=%,d PRE/POST(DELTA) CPU=%,.2f/%,.2f(%,.2f) MEM=%.2f%%/%.2f%%(%.2f%%)",
												Integer.valueOf(measure.getMillis()),
												Float.valueOf(measure.getStartCpu()), Float.valueOf(measure.getEndCpu()), Float.valueOf(measure.getCpuUsage()),
												Float.valueOf(measure.getStartMem()), Float.valueOf(measure.getEndMem()), Float.valueOf(measure.getMemUsage()));
					HTTP_LOGGER.info(log);
					HTTP_LOGGER.info("********************************************************************************");
				}
			}
		}
		finally {
			// Clear the request/response in WebContainer
			WebContainer.clear();
		}
	}
    
    @SuppressWarnings({"java:S3776", "java:S2254", "java:S2629"})
    private static void log(@Nonnull HttpServletRequest request) {
		HTTP_LOGGER.info("*********************************** REQUEST ************************************");
		HTTP_LOGGER.info("ContextPath={}", request.getContextPath());
		HTTP_LOGGER.info("LocalAddr={}", request.getLocalAddr());
		HTTP_LOGGER.info("LocalName={}", request.getLocalName());
		HTTP_LOGGER.info("LocalPort={}", Integer.valueOf(request.getLocalPort()));
		HTTP_LOGGER.info("Method={}", request.getMethod());
		HTTP_LOGGER.info("PathInfo={}", request.getPathInfo());
		HTTP_LOGGER.info("PathTranslated={}", request.getPathTranslated());
		HTTP_LOGGER.info("Protocol={}", request.getProtocol());
		HTTP_LOGGER.info("QueryString={}", queryString(request.getQueryString()));
		HTTP_LOGGER.info("RemoteAddr={}", request.getRemoteAddr());
		HTTP_LOGGER.info("RemoteHost={}", request.getRemoteHost());
		HTTP_LOGGER.info("RemotePort={}", Integer.valueOf(request.getRemotePort()));
		HTTP_LOGGER.info("RemoteUser={}", request.getRemoteUser());
		HTTP_LOGGER.info("RequestedSessionId={}", request.getRequestedSessionId());
		HTTP_LOGGER.info("RequestURI={}", request.getRequestURI());
		HTTP_LOGGER.info("RequestURL={}", request.getRequestURL());
		HTTP_LOGGER.info("Scheme={}", request.getScheme());
		HTTP_LOGGER.info("ServerName={}", request.getServerName());
		HTTP_LOGGER.info("ServerPort={}", Integer.valueOf(request.getServerPort()));
		HTTP_LOGGER.info("ServletPath={}", request.getServletPath());
		Principal principal = request.getUserPrincipal();
		HTTP_LOGGER.info("UserPrincipal={}", ((principal == null) ? "<null>" : principal.getName()));
		HTTP_LOGGER.info("********************************** PARAMETERS **********************************");
		Enumeration<String> parameterNames = request.getParameterNames();
		while (parameterNames.hasMoreElements()) {
			String parameterName = parameterNames.nextElement();
			if (parameterName != null) {
				String[] parameterValues = request.getParameterValues(parameterName);
				if (parameterValues != null) {
					for (String parameterValue : parameterValues) {
						HTTP_LOGGER.info("{}={}", parameterName, parameterValue(parameterName, parameterValue));
					}
				}
			}
		}
		HTTP_LOGGER.info("*********************************** HEADERS ************************************");
		Enumeration<String> headerNames = request.getHeaderNames();
		while (headerNames.hasMoreElements()) {
			String headerName = headerNames.nextElement();
			HTTP_LOGGER.info("{}={}", headerName, headerValue(headerName, request.getHeader(headerName)));
		}
		HTTP_LOGGER.info("***************************** SESSION/CONVERSATION *****************************");
		StateUtil.logStateStats();
    }

	/**
	 * Returns a request parameter's value as the trace logs it: masked for a password (by its name or its value), an
	 * agent token or another token (a name containing "token", or a value starting {@value #AGENT_TOKEN_PREFIX}), and
	 * cut to its length when it is over 50 KB.
	 *
	 * @param name the parameter's name; must not be {@code null}
	 * @param value the parameter's value; must not be {@code null}
	 * @return the value to log; never {@code null}
	 */
	static @Nonnull String parameterValue(@Nonnull String name, @Nonnull String value) {
		String lowerName = name.toLowerCase(Locale.ROOT);
		if (lowerName.contains(PASSWORD)) {
			return "***PASSWORD***";
		}
		if (lowerName.contains(TOKEN) || value.startsWith(AGENT_TOKEN_PREFIX)) {
			return MASK;
		}
		int length = value.length();
		if (length > MAXIMUM_LOGGED_VALUE_LENGTH) {
			return "***LENGTH " + (length / 1024) + "K***";
		}
		if (value.toLowerCase(Locale.ROOT).contains(PASSWORD)) {
			return "***CONTAINS PASSWORD***";
		}
		return value;
	}

	/**
	 * Returns a request header's value as the trace logs it: {@value #MASK} for the credential headers
	 * ({@code Authorization}, {@code Proxy-Authorization} and {@code Cookie}).
	 *
	 * @param name the header's name; must not be {@code null}
	 * @param value the header's value, or {@code null}
	 * @return the value to log, or {@code null} for none
	 */
	static @Nullable String headerValue(@Nonnull String name, @Nullable String value) {
		return CREDENTIAL_HEADERS.contains(name.toLowerCase(Locale.ROOT)) ? MASK : value;
	}

	/**
	 * Returns a query string as the trace logs it: each parameter whose name contains "password" or "token", or whose
	 * value starts {@value #AGENT_TOKEN_PREFIX}, has its value masked as {@value #MASK}.
	 *
	 * @param query the request's query string, or {@code null}
	 * @return the query string to log, or {@code null} for none
	 */
	static @Nullable String queryString(@Nullable String query) {
		if (query == null) {
			return null;
		}
		StringBuilder result = new StringBuilder(query.length());
		for (String parameter : query.split("&", -1)) {
			if (! result.isEmpty()) {
				result.append('&');
			}
			int equals = parameter.indexOf('=');
			String lowerName = ((equals < 0) ? parameter : parameter.substring(0, equals)).toLowerCase(Locale.ROOT);
			if ((equals >= 0) &&
					(lowerName.contains(PASSWORD) || lowerName.contains(TOKEN) || parameter.startsWith(AGENT_TOKEN_PREFIX, equals + 1))) {
				result.append(parameter, 0, equals + 1).append(MASK);
			}
			else {
				result.append(parameter);
			}
		}
		return result.toString();
	}
}
