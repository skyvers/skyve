import { fileURLToPath, URL } from 'node:url'

import { defineConfig, normalizePath } from 'vite'
import vue from '@vitejs/plugin-vue'

// https://vitejs.dev/config/
// PrimeFaces adds the icon stylesheet to a Skyve page, so the build leaves it out; the dev page (npm run dev) has no
// PrimeFaces, so it gets primeicons here.
const devIcons = {
    name: 'skyve-dev-primeicons',
    apply: 'serve',
    transformIndexHtml: () => [{
        tag: 'link',
        attrs: { rel: 'stylesheet', href: '/node_modules/primeicons/primeicons.css' },
        injectTo: 'head'
    }]
};

/**
 * The entry modules, each with its own stylesheet (<name>.js and <name>.css), loaded by a page with
 * <script type="module" src="skyve/vue/<name>.js?v=..."> and a <link> to <name>.css. index.html is only the dev page.
 */
const ENTRIES = ['listgrid', 'cockpit'];
const ENTRY_FILES = Object.fromEntries(ENTRIES.map((name) => [name, fileURLToPath(new URL(`./src/${name}.js`, import.meta.url))]));
const ENTRY_IDS = new Set(Object.values(ENTRY_FILES).map((file) => normalizePath(file)));

export default defineConfig({
    plugins: [vue(), devIcons],
    build: {
        // ES modules: the entries keep fixed names (a page names them, with Skyve's web resource version); the chunks
        // they share or load on first use are named by content hash, so a browser keeps them until they change.
        // Module scope keeps the minified top-level names (eg L, $) away from the page's other scripts.
        modulePreload: { polyfill: false },
        rolldownOptions: {
            input: ENTRY_FILES,
            output: {
                entryFileNames: '[name].js',
                // Everything an entry imports statically goes into "shared" chunks (one per set of entries and lazy
                // parts using it), so an entry chunk holds only its own module and nothing imports it: a chunk
                // importing ./listgrid.js would load a second copy, as the page loads listgrid.js?v=...
                codeSplitting: {
                    groups: [{
                        name: 'shared',
                        tags: ['$initial'],
                        entriesAware: true,
                        test: (id) => !ENTRY_IDS.has(id)
                    }]
                },
                chunkFileNames: (chunkInfo) => chunkInfo.name.startsWith('shared~') ? 'shared-[hash].js' : '[name]-[hash].js',
                // An entry's styles all land on the shared chunk that only that entry uses (shared~<entry>), as
                // shared modules and lazy parts import no CSS: name them for the entry.
                // build.xml copies the whole output to skyve/vue.
                assetFileNames: (assetInfo) => {
                    const name = assetInfo.names?.[0] ?? assetInfo.name;
                    const entry = ENTRIES.find((candidate) => name === `shared~${candidate}.css`);
                    return entry ? `${entry}.css` : '[name]-[hash][extname]';
                }
            }
        },
    },
    resolve: {
        alias: {
            '@': fileURLToPath(new URL('./src', import.meta.url))
        }
    },
    base: './',
    baseAssets: './',
    server: {
        proxy: {
            '/smartlist': {
                target: 'http://127.0.0.1:8080/skyve/',
                changeOrigin: true
            },
            '/smartsnap': {
                target: 'http://127.0.0.1:8080/skyve/',
                changeOrigin: true
            },
            '/content': {
                target: 'http://127.0.0.1:8080/skyve/',
                changeOrigin: true
            },
        }
    },
    define: {
        __VUE_PROD_HYDRATION_MISMATCH_DETAILS__: false
    }
})
