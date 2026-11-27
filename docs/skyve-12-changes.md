# Skyve 12 Changes

What is new in Skyve 12, and what an application has to do to take it.

**Upgrading?** Read [Upgrading: what breaks](#upgrading-what-breaks) first.

## Headlines

- **One CSRF token per session, for PrimeFaces and SmartClient.** The rotating tokens are
  gone. SmartClient changes (saves, deletes, actions, snapshots and tags) are now checked,
  which they were not before, and PrimeFaces postbacks are checked before any value is applied
  or action run. See [CSRF token](#csrf-token).
- **Gzip.** Skyve compresses its script, style and SVG files for browsers that accept gzip,
  on WildFly. See [Gzip](#gzip).
- **The Vue list grid loads as ES modules, and downloads less.** A PrimeFaces view loads a
  small entry module, `skyve/vue/listgrid.js`, which imports the rest of the list grid from
  hashed chunks. The date and time filter calendars load when a filter first opens. It
  replaces `skyve/vue/skyve.js` and `skyve/vue/skyve.css`, which are gone. See
  [The Vue list grid's tags](#the-vue-list-grids-tags).
  - A default grid's first render downloads 618 KB of script (159 KB gzipped) and 225 KB of
    style (27 KB gzipped), against 744 KB (188 KB) and 563 KB (63 KB) for `skyve.js` and
    `skyve.css` before these changes (Skyve 10.0). Opening a date or time filter adds 18 KB
    gzipped.
  - Pages with the Vue list grid no longer load PrimeFlex 3, the primeicons stylesheet
    (PrimeFaces loads its own) or luxon. See item 7 below.
- **The cockpit, off until you switch it on.** A panel beside every signed-in page, in
  SmartClient and the editorial PrimeFaces template, with a button and badge by the avatar.
  Its Activity tab holds the user's notifications and reminders, and push keeps the badge
  current. Application code sends them with `EXT.getCockpit()`. A customer has it only when its
  customer XML lists `<cockpitRoles>`. See [The cockpit](#the-cockpit).
- **Error messages are markup, the same in PrimeFaces, SmartClient and the Vue list grid.**
  Validation, field, required-field and action errors, list and snapshot errors, growls and
  messages, pushed ones included, and server-side questions show their bold, lists, line breaks
  and links, where some
  showed them as text before. Skyve sanitises this text on the server as it is sent, so
  scripts and event handlers never reach the page. Escape what a user typed when you put it
  in a message. See
  [Error messages are markup](#error-messages-are-markup).
- **Security: `OWASP.sanitise` no longer turns escaped text back into markup.** It decoded the
  sanitiser's output, so a stored value such as `&lt;img src=x onerror=...&gt;` ran as script in
  a list column with `escape="false"` (SmartClient and the Vue grid), an unescaped label, a rich
  text or HTML widget, an HTML formatter or a dashboard tile, and a crafted reset-password link
  ran script on `resetPassword.jsp`. See [Sanitised values](#sanitised-values).
- **The Vue list grid's snapshot picker shows its failures.** A failed list, create, update or
  delete is shown in the grid's error dialog, in English like the rest of the grid's text. A
  failed create keeps the name you typed, and while the list reloads the old one is shown
  disabled.

## Upgrading: what breaks

Work through this list. Each item links to the detail.

1. **Your own PrimeFaces pages need the token.** A page of yours that uses a Skyve template
   and posts back from a plain `<h:form>` must use `<s:csrfForm managedBean="...">` instead,
   or add the hidden input to the form. Otherwise its postbacks go to the expired page. See
   [CSRF token](#csrf-token).
2. **Your own SmartClient or HTTP clients must POST their changes with `_csrf`** to
   `smartedit`, `smartlist`, `smartsnap` or `smarttag`; a change sent any other way is refused.
   Skyve's own clients (the SmartClient widgets, the Vue list grid and the Flutter client)
   already do.
3. **Java that used the old token API no longer compiles.** `CSRFTokenCacheConfig`,
   `UtilImpl.CSRF_TOKEN_CACHE` and the `StateUtil` token-set methods are gone, and
   `StateUtil.createToken()` returns a `String`. See [Java API](#java-api).
4. **Tidy `skyve.json`** (optional). The `state.csrfTokens` block is ignored and can be
   deleted. So can the old `tokens` disk store in the cache directory.
5. **Update (re-copy) the PrimeFaces templates.** Your project's copies of the templates'
   `view.xhtml` load `vue/skyve.js` and `vue/skyve.css`, so the Vue list grid does not load
   until they are updated. See [The Vue list grid's tags](#the-vue-list-grids-tags).
6. **Take the new `undertow-handlers.conf`** to get gzip. See [Gzip](#gzip).
7. **PrimeFlex 3 classes no longer come with the Vue list grid.** Its stylesheet keeps only
   the classes the grid uses (`flex`, `flex-row`, `flex-column`, `gap-2`, `gap-3`, `gap-5`,
   `justify-content-center` and `field`). A view of yours with the Vue list grid that relied
   on another PrimeFlex 3 class (`grid`, `col-6`, `align-items-center`, ...) loses it.
8. **If you rebuild skyve-vue yourself, bump `WEB_RESOURCE_FILE_VERSION`.** See
   [Caching the Vue list grid](#caching-the-vue-list-grid-and-bumping-the-version).
9. **A user's push streams over the cap now take turns** (every installation). See
   [Push streams over the cap](#push-streams-over-the-cap).
10. **Two new tables, `ADM_Notification` and `ADM_Reminder`.** With `ddlSync` on they are made
    at startup; otherwise create them before you start. See [The cockpit](#the-cockpit).
11. **To switch the cockpit on, re-copy its files first, then add `<cockpitRoles>`.** Without
    `<cockpitRoles>` nothing changes. See [Switching it on](#switching-it-on).
12. **Building skyve-vue needs Node ^22.22.2, ^24.15.0 or 26 and later** (it was ^20.19.0 or
    22.12.0 and later), for its tests (Vitest), which its build runs first.
13. **A change of public user can take up to 30 minutes to be seen, and a failed lookup no
    longer passes the public user off as an ordinary user.** Skyve keeps each customer's public
    user for 30 minutes on each server. See [The public user is cached](#the-public-user-is-cached).
14. **Escape user-entered values in your messages.** A message's markup is now applied
    everywhere, so a value a user typed that you put into an error, growl or message is shown
    as markup unless you escape it: `{name|EscapedHTML}` in a document's `<message>`, or
    `OWASP.escapeHtml(value)` in Java. See [Error messages are markup](#error-messages-are-markup).
15. **`OWASP.sanitise` returns HTML, not text.** Code of yours that sanitises a value to store it,
    compare it, put it in a URL or script, or show it escaped gets `Tom &amp; Jerry` where it got
    `Tom & Jerry`: call `OWASP.sanitiseToText(policy, value)` instead, which returns the text.
    Output that writes it as HTML needs no change. Re-copy `pages/expired.jsp`, `loggedOut.jsp`, `login.jsp`, `resetPassword.jsp` and
    `htmlEdit/browseImages.jsp` if your project has its own copies. See
    [Sanitised values](#sanitised-values).

`skyve:assemble` does items 5 and 6 and most of 11, but it does not merge: it deletes and
replaces the Skyve files in your project, among them everything under `WEB-INF/pages` (your own
template families included), `desktop/`, `undertow-handlers.conf`, `web.xml`,
`faces-config.xml`, the i18n bundles under `resources/`, `schemas/` and the admin module. If you changed
any of them, keep them in version control, assemble, and then put your changes back on top of
Skyve's new files: for a template, Skyve's new tags below; for `undertow-handlers.conf`,
Skyve's gzip rule.

---

## Details

### CSRF token

Each HTTP session has one CSRF token: 128 random bits, kept in the session and never
rotated, so requests in flight together all carry a valid token. Signing in replaces it. A
missing or wrong token is refused and logged, and does not sign the user out. The design,
its scope and why Spring Security's own CSRF filter is not used are in
[Architecture: CSRF token](architecture-design.md#csrf-token).

**PrimeFaces.** `<s:csrfForm>` renders the token in a hidden `csrfToken` input, and the
templates' UX/UI form in `uxuicsrf`. Each render is masked afresh, so the value differs on
every page while the token stays the same. A view that has rendered the token must send it with
every postback; one that does not is sent to the expired page. For a plain `<h:form>` on a
page of your own, add:

```xml
<input type="hidden" name="csrfToken" value="#{bean.csrfToken}" />
```

where `bean` is the page's Skyve view bean (any `FacesView`, or any other bean that extends
`LocalisableView`).

**Templates.** The templates' `uxuicsrf` input and `<s:csrfForm>` no longer auto-update
after each AJAX request: any mask of the session's token stays valid. The templates' `uxuicsrf`
is now a plain `<input type="hidden">`. Copies of the old templates keep working and are masked
too; re-copying them only drops the old `h:inputHidden` binding and its auto-update.

**SmartClient.** Every response carries the token in its `X-CSRF-TOKEN` header. Send it
back as the `_csrf` parameter with every change, as a POST. Fetches and listings are not
checked. A refused change is answered with SmartClient's login-required marker, on which a
SmartClient page goes to the home page with the session's current token, as after a session
timeout. A page left open while the user signed in again in another tab recovers this way;
unsaved changes on it are lost. Other clients see a failed request.

### Java API

- Removed: `org.skyve.cache.CSRFTokenCacheConfig`, `UtilImpl.CSRF_TOKEN_CACHE`, and
  `StateUtil.checkToken`, `replaceToken`, `removeToken`, `clearTokens` and
  `evictExpiredSessionTokens`. The Control Panel no longer lists a "CSRF Tokens" cache.
- Added: `StateUtil.getSessionToken(HttpSession)`, `checkSessionToken(HttpSession, String)`
  (it accepts the token or a mask of it), `maskToken(String)`, `removeSessionToken(HttpSession)`
  and `isSameToken(String, String)`;
  `FacesUtil.getCsrfToken()`; `LocalisableView.getCsrfToken()`.
- Added for the cockpit: `EXT.getCockpit()`, which returns an `org.skyve.cockpit.Cockpit`
  (`notify(user)...send()`, `remind(user)...save()`, also injectable as `@Inject Cockpit`; what the
  panel reads and changes is Skyve's own, `org.skyve.impl.cockpit.InternalCockpit`, not for applications);
  `PushMessage.cockpit(String)`; `User.canUseCockpit()`, a default method answering `false`, so
  a `User` implementation of your own still compiles and its users get no cockpit until it says
  otherwise.
- Added: `ProvidedRepository.resetPublicUserName(String)` and
  `primePublicUserName(String, String)`, default methods that do nothing, so a repository of your
  own still compiles. A repository of yours that delegates to others should pass them on, as
  Skyve's delegating repositories do. See [The public user is cached](#the-public-user-is-cached).
- Changed: `ProvidedRepository.retrievePublicUserName(String)` throws when it cannot find out the
  public user, rather than answering `null` (Skyve's repository throws a `DomainException`), and
  so does `ProvidedRepositoryFactory.isPublicUser`.
- Changed: `EXT.push` throws an `IllegalArgumentException` for a message with a cockpit item
  that names no users, rather than broadcast it.
- Changed: `JSON.unmarshall` refuses JSON whose objects and arrays nest more than 128 deep as
  malformed, instead of overflowing the stack.
- Added: `OWASP.sanitiseMessage(String)`, which sanitises a message for the user as the markup
  the clients show, and `OWASP.messageText(String)`, a message's plain text. See
  [Error messages are markup](#error-messages-are-markup).
- Changed: `PushMessage.growl` and `PushMessage.message` keep the message sanitised, as
  `OWASP.sanitiseMessage` does, and so do the PrimeFaces and SmartClient web contexts'
  `growl` and `message`. A `WebContext` of your own does not.
- Added: `OWASP.sanitiseToText(Sanitisation, String)`, a sanitised value as plain text, for code
  that used `OWASP.sanitise` to get text. See [Sanitised values](#sanitised-values).
- Changed: `OWASP.sanitise` returns the sanitiser's HTML, and `OWASP.unescapeHtmlChars` decodes in
  one pass (`&amp;lt;` becomes `&lt;`, not `<`) and also decodes the sanitiser's references to
  characters outside the Basic Multilingual Plane (`&#x1f600;`). See [Sanitised values](#sanitised-values).
- Changed signatures (code that extends SmartClient's view processing): `ViewBindings.putBinding`,
  the `ViewBinding` constructor and `ViewBinding.merge` take a last `boolean markup` (the client shows
  the value as markup, not text), and the protected `ViewJSONManipulator.addNamedFormat` takes one
  too.
- Changed: `StateUtil.createToken()` returns a 32-digit hex `String`, not an `Integer`.
  `FacesView.setCsrfToken(String)` keeps nothing: the token is checked when the view is
  restored.

### Sanitised values

`OWASP.sanitise(policy, value)` returns what the OWASP sanitiser writes: the allowed markup, with
the text's `&`, `<`, `>`, quotes, `=`, `+`, `@` and backquote as character references. It used to
decode them, so text that was escaped in the value came back as live markup, and a quote could end
the attribute the value was written into. Now the result is safe to write as HTML content. The
`text` policy's result, which has no tags, is also safe in a quoted attribute value; the other
policies keep the quoted attributes of their own tags (`<a href="...">`), so to put one in an
attribute, decode it and encode it for the attribute. It is not encoded for a URL, JavaScript or
JSON: decode it and encode it for that context.

- **Who is affected:** code that uses the result as text. To store it, compare it, put it in a URL,
  JavaScript or JSON, or hand it to something that escapes it again, use
  `OWASP.sanitiseToText(policy, value)`, which sanitises and then decodes once
  (`OWASP.unescapeHtmlChars(OWASP.sanitise(policy, value))`). Its result is text: never write it
  out as HTML.
  Otherwise a value such as `Tom & Jerry` shows as `Tom &amp; Jerry`. Code that writes the result
  as HTML needs no change, and is now safe. A value that is only letters, digits, `-`, `_`, `.`
  or `/` (an id, a module or binding name) is the same either way.
- **What Skyve does with it:** a value the browser shows as markup gets the HTML (a list or data
  grid column with `escape="false"`, an unescaped label or blurb, a rich text or HTML widget, the
  HTML formatters, PrimeFaces output); a value shown as text gets the decoded text (an escaped
  column, which SmartClient and the Vue grid escape themselves, lookups and other form values,
  snapshot and tag names, report parameters, titles). `OWASP.sanitiseAndEscapeHtml` decodes once
  before it escapes, so each character shows once.
- `OWASP.unescapeHtmlChars` reads its input once: `&amp;lt;` becomes `&lt;`, not `<`. It also
  decodes the `&#x1f600;` form the sanitiser writes for an emoji and other characters outside the
  Basic Multilingual Plane, so `sanitiseToText(text, value)` gives the value's text back.
- A list flag comment is stored as the sanitiser's HTML (the basic policy), as the grid shows it as
  markup; an escaped tag in it stays text.
- A SmartClient blurb or label that is not escaped and has no `sanitise` attribute is now sanitised
  with the relaxed policy, as bindings were and as PrimeFaces already did, rather than shown raw.
- PrimeFaces links no longer HTML-sanitise the values substituted into their `href`, which is a
  URL: a value with `=`, `+` or `@` came out as a character reference. The values are not
  URL-encoded, so a link should substitute only ids.
- `WebUtil.getRefererHeader` no longer sanitises the referer. It returns the URL as sent when it
  is an http or https URL in the application (its context URL, host, port and scheme, no user
  information), and `null` otherwise, also when it is not a valid URI (an unencoded `|` or `{`, for
  example), so the page offers the home link. `expired.jsp` and `loggedOut.jsp` encode it for the
  link's `href`; a page of yours that writes it out must encode it too. `login.jsp` and
  `resetPassword.jsp` encode their hidden values for the attribute as well.

### The Vue list grid's tags

The Vue list grid is now an ES module (`listgrid.js`) that imports its chunks by relative
URL. Each template's `view.xhtml` loads it with plain tags, not `h:outputScript` and
`h:outputStylesheet`, in its `<c:if test="#{vue}">` block:

```xml
<c:if test="#{vue}">
	<script type="module" src="skyve/vue/listgrid.js?v=#{bean.webResourceFileVersion}"></script>
	<link type="text/css" rel="stylesheet" href="skyve/vue/listgrid.css?v=#{bean.webResourceFileVersion}" />
</c:if>
```

- The URLs are relative to the template's `<base href="#{bean.baseHref}" />`, so they work
  from any page path.
- **Do not load the entry as a Faces resource** (`h:outputScript library="skyve"`). A Faces
  resource URL (`jakarta.faces.resource/vue/listgrid.js.xhtml?ln=skyve`) breaks the entry's
  relative imports: each chunk would be asked for at `jakarta.faces.resource/vue/<chunk>.js`,
  which is not found.
- **Editorial's stylesheet order matters.** Editorial also loads its colour bridge for the
  grid, `editorial/assets/css/vue.css`, as a plain `<link>` after `listgrid.css`, using
  `#{resource['skyve:editorial/assets/css/vue.css']}`. Keep this order:
  - `main-min.css` (from `head-resources.xhtml`) before `listgrid.css`: editorial's
    `@layer main` overrides of PrimeVue's Lara theme (`@layer primevue`) win only in that
    order;
  - `vue.css` after `listgrid.css`. Faces moves an `h:outputStylesheet` above the view's
    plain tags, which is why the bridge is a plain `<link>`.

### Caching the Vue list grid, and bumping the version

The entry modules (`listgrid.js`, and `cockpit.js`
where the cockpit is on) keep fixed names and are loaded under
`?v=#{bean.webResourceFileVersion}`, as Skyve's other bundles are, and cached for a year. Their
stylesheets are loaded under the same `?v=` and sent `Cache-Control: public`, so the browser
checks them again. The hashed chunks the entries import are cached for a year: a chunk's name
changes whenever its content does. So **every release that changes skyve-vue's output must
bump `WEB_RESOURCE_FILE_VERSION`**. The build deletes the old chunks, and a browser still
holding an old entry asks for chunks that are gone, so the grid does not mount. An application
that rebuilds skyve-vue itself and serves the result must bump the version too (it is
`UtilImpl.WEB_RESOURCE_FILE_VERSION`, so in its own build of Skyve).

### Gzip

Skyve compresses script, style, SVG, JSON and source map files, static or served as Faces
resources, with gzip, for browsers that ask for it. The rule is in
`WEB-INF/undertow-handlers.conf`, ahead of the two `samesite-cookie` rules:

```
path-suffix('.js', '.css', '.svg', '.json', '.map') or (path-prefix('/jakarta.faces.resource/') and path-suffix('.js.xhtml', '.css.xhtml', '.svg.xhtml', '.json.xhtml', '.map.xhtml')) -> { header(header=Vary, value=Accept-Encoding); compress }
```

- **Where it applies:** Undertow reads `undertow-handlers.conf`, so this works on WildFly with
  no server change. Other servlet containers ignore the file; there, compress at the
  container or the proxy.
- **What is compressed:** the first suffixes cover Skyve's and SmartClient's (`isomorphic130/`)
  static files and the Vue list grid's chunks. Under `jakarta.faces.resource/` a file's URL
  ends in `.xhtml`, so the same five types are named again with it; they cover PrimeFaces'
  script, style and SVG.
- **What is not:** pages, Faces partial responses, servlet responses such as `smartlist`,
  and the push stream `/sse/stream`. Pages and servlet responses hold session data, and they
  also carry the session's CSRF token: a page in its body, the SmartClient servlets in the
  `X-CSRF-TOKEN` header. Session data compressed in responses that carry a secret is the case
  the BREACH attack on compressed HTTPS needs, so they stay uncompressed. The push stream must
  not be buffered.
- **Images, fonts and downloads:** raster images, fonts and zip downloads match no rule,
  static or Faces resources. Raster images, WOFF2 fonts and zips are already compressed; the
  other font formats (TTF, OTF, EOT) are not, but browsers fetch them only when they cannot
  use WOFF2.
- **Caching:** each matching response says `Vary: Accept-Encoding`, so a shared cache keeps
  the compressed and uncompressed copies apart. Skyve's other caching headers are unchanged.
- **Sizes:** for example SmartClient's `ISC_Core.js` goes from 1.6 MB to 415 KB, and
  PrimeFaces' `components.js` from 501 KB to 104 KB.
- **Turning it off:** put `#` at the start of the rule's line. Responses are then sent
  uncompressed, with no other change.
- **Behind a proxy:** a proxy that compresses too should pass through a response that already
  has a `Content-Encoding`, as nginx and Apache do by default. If yours compresses everything
  itself, you can turn Skyve's gzip off.

### The cockpit

The cockpit is a panel of the things that come to a user. In Skyve 12 it has the Activity tab:
notifications, which application code sends, and reminders, which users set in the panel and
code can set too. It is on SmartClient's desktop and on pages that use the editorial template;
ecuador, diamond and ultima do not show it. The super user and the customer's public user never
get it.

```java
EXT.getCockpit().notify(user).title("Timesheet approved").text("Week ending 22 November").link(timesheet).send();
EXT.getCockpit().remind(user).at(due).text("Chase the invoice").about(invoice).save();
```

`send()` and `save()` write and commit in a transaction of their own and then push to the user,
so a notification is not undone if the caller's transaction later rolls back. Each call takes
database connections of its own, so do not call them in a long loop. For a user who cannot use the cockpit
they do nothing. A reminder must be due in the future: `save()` throws a `ValidationException` for one
that is not, so send something due now as a notification. A user's unfired reminders and the reminder
notifications they got in the last 24 hours may come to at most 200; `save()` throws a
`ValidationException` beyond that. A reminder that has fired cannot be updated.

**Tables.** `admin.Notification` and `admin.Reminder` are new documents in the admin module, with
the tables `ADM_Notification` and `ADM_Reminder`. Generate the domain after assembling. With
`ddlSync` on, the tables are made at startup; otherwise create them (and their indexes) before you
start. No role has privileges on them: users reach them only through the panel.

**Settings.** `skyve.json` can have a `cockpit` block (it is in Skyve's sample, commented out):
`notificationRetentionDays` (default 30), how long a read notification, and a reminder after it
fired, is kept; and `unreadNotificationRetentionDays` (default 365), how long an unread
notification is kept. The second must be at least the first, or startup fails.

**Tests.** `EXT.getCockpit()` throws until a cockpit is installed. Skyve's H2 test base
(`InternalBaseH2Test`, which `skyve:assemble` copies) installs the default one; a test base of your
own that does not build on it must call `CockpitStaticSingleton.setDefault()` before code under test
sends a notification or a reminder. A replacement installed with `CockpitStaticSingleton.set(...)`
must be an `org.skyve.impl.cockpit.InternalCockpit`.

#### Switching it on

1. Take the cockpit's files (`skyve:assemble` replaces all but your security configuration):
   - `web.xml`: the `CockpitServlet` mapped to `/cockpit/*`. `<cockpitRoles>` is the only switch:
     commenting the servlet out does not turn the cockpit off, as its button and panel stay and
     their calls get 404s.
   - Your project's `SpringSecurityConfig`: these two lines with the other servlets, before the
     rule that permits every `GET`:

     ```java
     .requestMatchers(HttpMethod.GET, "/cockpit/**").authenticated()
     .requestMatchers(HttpMethod.POST, "/cockpit/**").authenticated()
     ```
   - `desktop/home.xhtml`, for SmartClient. With an older copy SmartClient shows no cockpit.
   - The editorial template's `template.xhtml` and `head-resources.xhtml`, together. An older
     copy shows no cockpit.
   - The i18n bundles (`resources/i18n*.properties`): the panel's `cockpit.*` keys and the
     `admin.notification.*` and `admin.reminder.*` keys.
   - `customer.xsd`, if your project keeps a copy of the schemas: `<cockpitRoles>` is new and
     optional, so existing customer files stay valid.
2. List the roles whose users get the cockpit in the customer XML, after `<switchModeRoles>`:

   ```xml
   <cockpitRoles>
   	<role module="admin" name="BasicUser" />
   </cockpitRoles>
   ```
3. Restart. Reminders fire from a job that runs every minute, on the server whose `jobScheduler`
   is on. It works out at startup which customers have cockpit roles, so every customer that gets its
   first cockpit roles needs a restart before its reminders fire. A customer that loses all its roles
   is still worked until the restart: its notifications are purged, and its due reminders are marked
   fired without a notification, as its users can no longer use the cockpit.

### Push streams over the cap

A user can have `push.maxReceiversPerUser` push streams open (5 by default in `skyve.json`).
Before, a stream over the cap silently stopped receiving pushes. Now the oldest stream is closed,
and its tab connects again after 20 seconds, which closes the next oldest. So a user with a sixth
tab open has the tabs take turns: each is without pushes for 20 seconds in each round. Raise the
cap if your users keep more tabs open. The last event of a closed stream is an empty array, `[]`:
an `onPushMessage` handler of your own must ignore it.

### The public user is cached

Skyve asks for a customer's public user (the user its configuration names for public pages) for
public pages, the cockpit and concurrent-session warnings. Before, each ask was a query on a
database connection of its own. Now each server keeps each customer's answer, a user or none, for
30 minutes, so most asks take no connection.

- **Seen at once, on the server that saved it:** saving the configuration with another public
  user, or none, and renaming a user account. A configuration save tells the server the new name
  before it commits; a rename makes it forget the name it kept, so it loads the new one once the
  rename commits.
- **Seen within 30 minutes, or at a restart:**
  - on other servers;
  - after a database restore, or a change made directly in the database;
  - after a configuration save that then rolls back: the server keeps the name it was told;
  - after a rename of the public user's account, when the server looked the public user up
    between the save and its commit (for example another user's request), as that lookup read the
    old name.
- **A failed lookup** throws a `DomainException`, and nothing is kept, so the next ask tries
  again. Before, Skyve logged it and carried on as if the customer had no public user, so the
  public user was taken for an ordinary user. Now:
  - a public page fails with an error, instead of going to the "no public user" page;
  - a page with the cockpit shows no cockpit button (and logs a warning);
  - a cockpit call answers 500;
  - `notify(user)...send()` and `remind(user)...save()` throw and write nothing;
  - the reminder job leaves the reminder unfired for its next run, counting it as a failure;
  - a sign-in goes on without its concurrent-session warning, and the failure is logged.
- **A repository of your own** that keeps public user names should forget a customer's in
  `resetPublicUserName(String)` and take the new one in `primePublicUserName(String, String)`.
  One that is not a `DefaultRepository`, and does not pass these on, keeps its answers for as
  long as it keeps them.

### Error messages are markup

An error message's markup is applied, not escaped, in PrimeFaces, SmartClient and the Vue
list grid. Skyve sanitises the message on the server as it is sent, with
`OWASP.sanitiseMessage`, on these paths: validation, field, required-field and action errors
(SmartClient and PrimeFaces), SmartClient's list, snapshot, tag and view-generation errors,
growls and messages (the PrimeFaces and SmartClient web contexts, and pushed ones), the
messages of server-side questions (`EXT.getDialogs().ask(...)`; their titles and buttons stay
text), the upload and import pages' refusals, and the download and export refusal pages. A message
stays as it was written where it is logged or emailed.

- **What is kept:** inline formatting (`<b>`, `<i>`, `<u>`, `<code>`, `<em>`, `<strong>`...),
  `<br>`, paragraphs, headings, lists and block quotes (the `simple` sanitisation), and now
  links too: `http`, `https`, `mailto` or relative, given `rel="nofollow"`. A line break in
  the text becomes `<br />`.
- **What is removed:** scripts, event handlers, styles, `<span>` and other elements outside
  the list above (their text stays), images, and links with any other scheme, such as
  `javascript:`. Text that looks like a tag, such as `Use <name> here`, is dropped as one.
- **Escape what the user typed.** A value a user typed, or that came from their data, is
  markup too unless the message escapes it. In metadata, use the `EscapedHTML` formatter,
  as Skyve's own modules now do in their uniqueness messages:
  `<message>The group {name|EscapedHTML} already exists.</message>`. In Java, use
  `OWASP.escapeHtml(value)`. An escaped value stays text after sanitising. An unescaped one
  can now show as a working link.
- **Skyve's own messages** escape the values a user typed: format errors, an invalid request
  value, a referential constraint's business key, the other user's name in an optimistic
  lock, upload file names, and the admin module's messages, including those that show an
  administrator's own values (report, template, parameter, backup, heap dump, job and cache
  names, binding expressions, import column titles, SAIL builder classes and mail errors).
  Escape what a user typed in a question's message too.
- **Plain-text consumers.** Because escaped values are character references in the message
  text, code that shows a message as plain text sees `&lt;`, `&amp;` and so on. Use
  `OWASP.messageText(text)`, which removes the markup and decodes the references once. Skyve
  does so for the cockpit panel's errors, a job's log, an upload's problems and the
  password pages' alerts. A client of your own that shows `Message` text as plain text, such
  as one reading the REST API, should do the same.

What changed in each client:

| Where | Before | Now |
|---|---|---|
| SmartClient action errors | Markup, unsanitised; an apostrophe made the response invalid JSON | Sanitised markup, valid JSON |
| SmartClient field errors | Shown as text | Sanitised markup |
| SmartClient unavailable action (-51) | Shown as text | Sanitised markup |
| SmartClient snapshot, tag and view-generation errors | Markup, unsanitised | Sanitised markup |
| SmartClient growls, messages and pushed ones | Markup, unsanitised | Sanitised markup |
| PrimeFaces global messages and growls, pushed ones too | Markup, unsanitised | Sanitised markup |
| PrimeFaces field messages | Their text in the icon's tooltip | The same (a tooltip cannot show markup) |
| PrimeFaces required-field messages | Markup, unsanitised | Sanitised markup |
| Server-side questions (SmartClient and PrimeFaces) | Shown as text | Sanitised markup (title and buttons stay text) |
| Upload and import pages | Refusals shown as text, file names unescaped | Refusals as sanitised markup, file names escaped; problems as plain text |
| Download and export refusal pages | Shown as text | Sanitised markup |
| Change and reset password pages | Alert text unescaped (a quote broke the page) | Plain text, escaped for the script |
| Vue list grid, list error | Not shown when the message had an apostrophe | Sanitised markup |
| Vue list grid, snapshot error | Shown as plain text | Sanitised markup |

The SmartClient servlets now write each message JSON-escaped in their JSON responses
(`smartedit`, `smartlist`, `smartcomplete`), and JavaScript-escaped in their `isc.warn(...)`
scripts (`smartsnap`, `smarttag`, `smartgen`). A client of your own that read the old
escaping (`\'` inside a JSON string) should parse the response as JSON.
