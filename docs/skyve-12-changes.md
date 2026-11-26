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
- **The Vue list grid loads as ES modules.** A PrimeFaces view loads a small entry module,
  `skyve/vue/listgrid.js`, which imports the rest of the list grid from hashed chunks that the
  browser caches until they change. The date and time filter calendars load when a filter
  first opens. A default grid's first render downloads 159 KB of script gzipped, against
  171 KB before; opening a date filter adds 18 KB, a little more than before in all. It
  replaces `skyve/vue/skyve.js` and `skyve/vue/skyve.css`, which are gone. See
  [The Vue list grid's tags](#the-vue-list-grids-tags).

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

`skyve:assemble` does items 5 and 6, but it does not merge: it deletes and replaces the Skyve
files in your project, among them everything under `WEB-INF/pages` (your own template
families included), `undertow-handlers.conf`, `web.xml` and `faces-config.xml`. If you changed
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
- Changed: `JSON.unmarshall` refuses JSON whose objects and arrays nest more than 128 deep as
  malformed, instead of overflowing the stack.
- Changed: `StateUtil.createToken()` returns a 32-digit hex `String`, not an `Integer`.
  `FacesView.setCsrfToken(String)` keeps nothing: the token is checked when the view is
  restored.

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

### Gzip

Skyve compresses static script, style, SVG, JSON and source map files, and Faces resources,
with gzip, for browsers that ask for it. The rule is in `WEB-INF/undertow-handlers.conf`,
ahead of the two `samesite-cookie` rules:

```
path-suffix('.js', '.css', '.svg', '.json', '.map') or path-prefix('/jakarta.faces.resource/') -> { header(header=Vary, value=Accept-Encoding); compress }
```

- **Where it applies:** Undertow reads `undertow-handlers.conf`, so this works on WildFly with
  no server change. Other servlet containers ignore the file; there, compress at the
  container or the proxy.
- **What is compressed:** the suffixes cover Skyve's and SmartClient's (`isomorphic130/`)
  static files and the Vue list grid's chunks; the prefix covers PrimeFaces' resources.
- **What is not:** pages, Faces partial responses, servlet responses such as `smartlist`,
  and the push stream `/sse/stream`. Pages and servlet responses carry session data next to
  the rotating CSRF token, which is what the BREACH attack on compressed HTTPS needs. The
  push stream must not be buffered. Images, WOFF2 fonts and zip downloads are already
  compressed.
- **Caching:** each matching response says `Vary: Accept-Encoding`, so a shared cache keeps
  the compressed and uncompressed copies apart. Skyve's other caching headers are unchanged.
- **Sizes:** for example SmartClient's `ISC_Core.js` goes from 1.6 MB to 415 KB, and
  PrimeFaces' `components.js` from 501 KB to 104 KB.
- **Turning it off:** put `#` at the start of the rule's line. Responses are then sent
  uncompressed, with no other change.
- **Behind a proxy:** a proxy that compresses too should pass through a response that already
  has a `Content-Encoding`, as nginx and Apache do by default. If yours compresses everything
  itself, you can turn Skyve's gzip off.
