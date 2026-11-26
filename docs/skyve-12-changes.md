# Skyve 12 Changes

What is new in Skyve 12, and what an application has to do to take it.

**Upgrading?** Read [Upgrading: what breaks](#upgrading-what-breaks) first.

## Headlines

- **Gzip.** Skyve now compresses its script, style and SVG files for browsers that accept
  gzip. A first SmartClient load drops from about 7 MB to about 1.7 MB. See [Gzip](#gzip).
- **The Vue list grid loads as ES modules.** A PrimeFaces view loads a small entry module,
  which loads the rest of the list grid in shared, cached chunks. See
  [The Vue list grid's tags](#the-vue-list-grids-tags).

## Platform and APIs

- **Gzip** is switched on in the WAR's `WEB-INF/undertow-handlers.conf`, so it needs no
  WildFly change. See [Gzip](#gzip).
- **skyve-vue is an ES-module build.** The old `skyve/vue/skyve.js` and `skyve/vue/skyve.css`
  are replaced by the `listgrid.js` entry module, its stylesheet `listgrid.css` and hashed
  chunks, all under `skyve/vue/`.

## Removed

- `skyve/vue/skyve.js` and `skyve/vue/skyve.css`, replaced by `skyve/vue/listgrid.js` and
  `skyve/vue/listgrid.css`.

## Upgrading: what breaks

Work through this list. Each item links to the detail.

1. **Re-copy the PrimeFaces templates.** Your project's copies of the templates'
   `view.xhtml` load `vue/skyve.js` and `vue/skyve.css`, which are gone, so the Vue list grid
   does not load. `skyve:assemble` copies the new ones. If you customised a template, change
   its tags by hand. See [The Vue list grid's tags](#the-vue-list-grids-tags).
2. **Take the new `undertow-handlers.conf`** to get gzip. `skyve:assemble` copies it. If your
   project keeps its own copy, add the rule. Behind a proxy, check the proxy passes
   compressed responses through. See [Gzip](#gzip).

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
- Editorial also loads `editorial/assets/css/vue.css`, its colour bridge for the grid. It is
  now a plain `<link>` after `listgrid.css`, using `#{resource['skyve:editorial/assets/css/vue.css']}`,
  so that it still comes after the grid's styles. Faces would move an `h:outputStylesheet`
  above the plain tags.
- In a project with an unchanged copy of the templates (`editorial`, `ecuador`, `diamond`,
  `ultima`), `skyve:assemble` replaces them. In a customised or renamed copy, replace the old
  `vue/skyve.js` and `vue/skyve.css` tags with the ones above.

### Gzip

Skyve compresses static script, style, SVG, JSON and source map files, and Faces resources,
with gzip or deflate, for browsers that ask for it. The rule is the first line of
`WEB-INF/undertow-handlers.conf`:

```
path-suffix('.js', '.css', '.svg', '.json', '.map') or path-prefix('/jakarta.faces.resource/') -> { header(header=Vary, value=Accept-Encoding); compress }
```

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
- **Sizes:** for example SmartClient's `ISC_Core.js` goes from 1.6 MB to 415 KB, PrimeFaces'
  `components.js` from 501 KB to 104 KB, and Skyve's `desktop/skyve-min.js` from 209 KB to
  51 KB.
- **Turning it off:** comment out the rule with `#`:

  ```
  # path-suffix('.js', '.css', '.svg', '.json', '.map') or path-prefix('/jakarta.faces.resource/') -> { header(header=Vary, value=Accept-Encoding); compress }
  ```

  Responses are then sent uncompressed, with no other change. Keep the two `samesite-cookie`
  rules below it.
- **Behind a proxy:** a proxy that compresses too should pass through a response that already
  has a `Content-Encoding`, as nginx and Apache do by default. If yours compresses everything
  itself, you can turn Skyve's gzip off.
