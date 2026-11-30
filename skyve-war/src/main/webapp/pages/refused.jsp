<%@page session="false" language="java" contentType="text/html; charset=UTF-8" pageEncoding="UTF-8"%>
<%@page import="java.security.Principal"%>
<%@page import="java.util.List"%>
<%@page import="java.util.Locale"%>
<%@page import="java.util.Map"%>
<%@page import="jakarta.servlet.http.HttpServletResponse"%>
<%@page import="org.skyve.domain.messages.SkyveException"%>
<%@page import="org.skyve.impl.cache.StateUtil"%>
<%@page import="org.skyve.impl.util.UtilImpl"%>
<%@page import="org.skyve.impl.web.AccessRefusal"%>
<%@page import="org.skyve.impl.web.UserAgent"%>
<%@page import="org.skyve.impl.web.WebUtil"%>
<%@page import="org.skyve.metadata.user.User"%>
<%@page import="org.skyve.util.OWASP"%>
<%@page import="org.skyve.util.Util"%>
<%
	String basePath = Util.getSkyveContextUrl() + "/";
	boolean mobile = UserAgent.detectType(request).isMobile();
	Principal p = request.getUserPrincipal();
	User user = null;
	try {
		user = WebUtil.processUserPrincipalForRequest(request, (p == null) ? null : p.getName());
	}
	catch (SkyveException e) {
		// The principal name is not a user in the database - continue on...
	}
	Locale locale = (user == null) ? request.getLocale() : user.getLocale();
	if (locale == null) {
		locale = Locale.ENGLISH;
	}

	// This page's own form posts to switch to another UX/UI
	AccessRefusal refusal = new AccessRefusal(request, user);
	String target = refusal.switchUxUi(request);
	if (target != null) {
		response.sendRedirect(response.encodeRedirectURL(target));
		return;
	}

	response.setStatus(HttpServletResponse.SC_FORBIDDEN);
	response.setHeader("Cache-Control", "private,no-cache,no-store");
	HttpSession refusedSession = request.getSession(false);
	List<String> uxuis = refusal.getUxUis();
%>
<!DOCTYPE html>
<html dir="<%=Util.isRTL(locale) ? "rtl" : "ltr"%>" lang="<%=locale.getLanguage()%>" xml:lang="<%=locale.getLanguage()%>">
	<head>
		<!-- Standard Meta -->
	    <meta charset="utf-8" />
	    <meta http-equiv="X-UA-Compatible" content="IE=edge,chrome=1" />
		<meta http-equiv="pragma" content="no-cache" />
		<meta http-equiv="cache-control" content="private,no-cache,no-store" />
		<meta http-equiv="expires" content="0" />
	    <meta name="viewport" content="width=device-width, initial-scale=1.0">

		<!-- Site Properties -->
		<title><%=Util.i18n("page.refused.title", locale)%></title>
		<base href="<%=basePath%>" />

		<% if (mobile) { %>
			<meta name="format-detection" content="telephone=no" />
			<meta name="format-detection" content="email=no">
		<% } %>

		<%@include file="fragments/favicon.html" %>
		<link rel="stylesheet" href="semantic24/semantic.min.css">

		<%@include file="fragments/styles.html" %>
		<%@include file="fragments/backgroundImage.html" %>
	</head>
	<body>
		<%@include file="fragments/environmentBanners.jsp" %>
		<div class="ui middle aligned center aligned grid">
		    <div class="column">
		    	<div style="text-align: center; margin: 0 auto; margin-bottom: 10px;">
		    		<%@include file="fragments/logo.html" %>
		    	</div>

		        <div class="ui large form">
		            <div class="ui segment" id="refused">
		            	<div class="ui warning message" style="display: block">
		            		<div class="ui header">
		            			<%=Util.i18n("page.refused.banner", locale)%>
		            		</div>
		            		<div class="field">
		            			<%=Util.i18n((uxuis.isEmpty() || (refusedSession == null)) ? "page.refused.explanation" : "page.refused.switch.explanation", locale)%>
		            		</div>
						</div>
						<% if (refusedSession != null) { %>
							<% for (String uxui : uxuis) { %>
								<!-- The whole window, in case this page is in a frame -->
								<form action="pages/refused.jsp" method="post" target="_top" class="field">
									<input type="hidden" name="<%=AccessRefusal.CSRF_TOKEN_PARAMETER%>" value="<%=StateUtil.maskToken(StateUtil.getSessionToken(refusedSession))%>" />
									<% for (Map.Entry<String, String> parameter : refusal.getParameters().entrySet()) { %>
										<input type="hidden" name="<%=parameter.getKey()%>" value="<%=OWASP.escapeHtml(parameter.getValue())%>" />
									<% } %>
									<button type="submit" name="<%=AccessRefusal.UXUI_PARAMETER%>" value="<%=OWASP.escapeHtml(uxui)%>" class="ui fluid large blue submit button">
										<%=OWASP.escapeHtml((uxuis.size() == 1) ? Util.i18n("page.refused.switch", locale) : Util.i18n("page.refused.switchTo", locale, uxui))%>
									</button>
								</form>
							<% } %>
						<% } %>
						<div class="field">
							<a href="<%=Util.getBaseUrl()%>" target="_top" class="ui fluid large blue basic button"><%=Util.i18n("page.refused.home", locale)%></a>
						</div>
		            </div>
		        </div>
		    </div>
		</div>
	</body>
</html>
