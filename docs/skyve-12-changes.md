# Skyve 12 Changes

What is new in Skyve 12, and what an application has to do to take it.

**Upgrading?** Read [Upgrading: what breaks](#upgrading-what-breaks) first.

## Headlines

- **Gzip.** Skyve compresses its script, style and SVG files for browsers that accept gzip,
  on WildFly. See [Gzip](#gzip).
- **The Vue list grid loads as ES modules.** A PrimeFaces view loads a small entry module,
  `skyve/vue/listgrid.js`, which loads the rest of the list grid in shared, cached chunks. It
  replaces `skyve/vue/skyve.js` and `skyve/vue/skyve.css`, which are gone. See
  [The Vue list grid's tags](#the-vue-list-grids-tags).

## Upgrading: what breaks

Work through this list. Each item links to the detail.

1. **Update the PrimeFaces templates.** Your project's copies of the templates' `view.xhtml`
   load `vue/skyve.js` and `vue/skyve.css`, so the Vue list grid does not load until they are
   updated. See [The Vue list grid's tags](#the-vue-list-grids-tags).
2. **Take the new `undertow-handlers.conf`** to get gzip. Behind a proxy, check the proxy
   passes compressed responses through. See [Gzip](#gzip).

`skyve:assemble` does both, but it does not merge: it deletes every file under your project's
`WEB-INF/pages` (your own template families included) and its `WEB-INF/undertow-handlers.conf`,
then copies Skyve's. If you changed any of them, keep them in version control, assemble, and
then put your changes back on top of Skyve's new files: for a template, Skyve's new tags
below; for `undertow-handlers.conf`, Skyve's gzip rule.

---

## Details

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
with gzip or deflate, for browsers that ask for it. The rule is in `WEB-INF/undertow-handlers.conf`,
ahead of the two `samesite-cookie` rules:

```
path-suffix('.js', '.css', '.svg', '.json', '.map') or path-prefix('/jakarta.faces.resource/') -> { header(header=Vary, value=Accept-Encoding); compress }
```

- **Where it applies:** Undertow reads `undertow-handlers.conf`, so this works on WildFly with
  no server change. Other servlet containers ignore the file; there, compress at the
  container or the proxy.
- **What is compressed:** files ending `.js`, `.css`, `.svg`, `.json` or `.map`, which covers
  Skyve's and SmartClient's (`isomorphic130/`) static files and the Vue list grid's chunks;
  and anything under `jakarta.faces.resource/`, which covers PrimeFaces' resources.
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
