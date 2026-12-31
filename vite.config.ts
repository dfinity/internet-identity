import { replicaForwardPlugin } from "@dfinity/internet-identity-vite-plugins";
import tailwindcss from "@tailwindcss/vite";
import { readReplicaPort } from "@dfinity/internet-identity-vite-plugins/utils";
import adapter from "@sveltejs/adapter-static";
import { sveltekit } from "@sveltejs/kit/vite";
import { vitePreprocess } from "@sveltejs/vite-plugin-svelte";
import basicSsl from "@vitejs/plugin-basic-ssl";
import {
  type AliasOptions,
  type Plugin,
  type UserConfig,
  defineConfig,
} from "vite";
import { lingui } from "@lingui/vite-plugin";
import { sveltePreprocessor } from "./src/lingui-svelte";
import { basename, extname, resolve } from "path";
import packagejson from "./package.json" with { type: "json" };

export const aliasConfig: AliasOptions = {
  // Polyfill stream for the browser. e.g. needed in "Recovery Phrase" features.
  stream: "stream-browserify",
  $lib: resolve(import.meta.dirname, "src/frontend/src/lib"),
};

export const sveltekitPlugin = () =>
  sveltekit({
    preprocess: vitePreprocess(),
    adapter: adapter({
      pages: "dist",
      assets: "dist",
      fallback: "200.html",
      precompress: true,
    }),
    files: {
      appTemplate: "src/frontend/src/app.html",
      routes: "src/frontend/src/routes",
      assets: "src/frontend/static",
      serviceWorker: "src/frontend/src/service-worker",
      hooks: {
        client: "src/frontend/src/hooks.client",
        server: "src/frontend/src/hooks.server",
        universal: "src/frontend/src/hooks",
      },
    },
    // The OpenID provider's `response_mode=form_post` callback is a
    // cross-origin form POST to /callback, which SvelteKit's CSRF origin
    // check would reject with a 403 before the server hook that forwards it
    // to the canister in dev can run. The check only ever applies to the dev
    // server — adapter-static ships no server in production — and the dev
    // server holds no cookie-backed state a forged POST could abuse.
    csrf: { trustedOrigins: ["*"] },
    // Registered from the opt-in rather than on every load, so a browser that never
    // turns notifications on never installs a worker.
    serviceWorker: { register: false },
    // The canister serves the frontend with a fixed version name, so polling
    // for a new one would only add requests.
    version: { name: packagejson.version, pollInterval: 0 },
  });

// SvelteKit's entry only starts loading the rest, and has to stay apart from it.
const SVELTEKIT_ENTRY = "/@sveltejs/kit/src/runtime/client/entry.js";

/** Every translation is its own chunk, everything else is one. */
const chunkName = (id: string): string | null => {
  if (id.endsWith(SVELTEKIT_ENTRY)) {
    return null;
  }
  return extname(id) === ".po" ? basename(id) : "index";
};

/**
 * Puts the code of every page in the main chunk. SvelteKit imports a page when
 * it's opened, so a tab that stays open during a release would ask for a file
 * that is gone by then.
 */
const bundlePagesPlugin = (): Plugin => ({
  name: "bundle-pages",
  apply: "build",
  transform: {
    filter: { id: /\/client-optimized\/app\.js$/ },
    handler: (code) => {
      const imports: string[] = [];
      const transformed = code.replace(
        /\(\) => import\('(\.\/nodes\/(\d+))'\)/g,
        (_, path: string, index: string) => {
          imports.push(`import * as page_${index} from '${path}';`);
          return `() => Promise.resolve(page_${index})`;
        },
      );
      return { code: [...imports, transformed].join("\n"), map: null };
    },
  },
  generateBundle(_, bundle) {
    const isImportingPages = Object.values(bundle).some(
      (file) =>
        file.type === "chunk" &&
        file.dynamicImports.some((name) => name.includes("/nodes/")),
    );
    if (this.environment.name === "client" && isImportingPages) {
      this.error("SvelteKit still imports pages when they're opened");
    }
  },
});

export default defineConfig(({ command, mode }): UserConfig => {
  // Expand process.env variables with default values to ensure build reproducibility
  process.env = {
    ...process.env,
    II_FETCH_ROOT_KEY: `${process.env.II_FETCH_ROOT_KEY ?? "0"}`,
    II_DUMMY_AUTH: `${process.env.II_DUMMY_AUTH ?? "0"}`,
    II_DUMMY_CAPTCHA: `${process.env.II_DUMMY_CAPTCHA ?? "0"}`,
    II_VERSION: `${process.env.II_VERSION ?? ""}`,
  };

  return {
    envPrefix: "II_",
    // `borc` expects Node's `global`.
    define: { global: "globalThis" },
    resolve: {
      alias: aliasConfig,
    },
    build: {
      assetsInlineLimit: 0,
      // The browsers Vite 7 built for; Vite 8 no longer includes the oldest.
      target: ["chrome107", "edge107", "firefox104", "safari16"],
      emptyOutDir: true,
      rolldownOptions: {
        // Bundle only english words in bip39.
        external: /.*\/wordlists\/(?!english).*\.json/,
      },
    },
    environments: {
      client: {
        build: {
          rolldownOptions: {
            output: {
              codeSplitting: {
                groups: [{ name: chunkName }],
              },
            },
          },
        },
      },
    },
    plugins: [
      tailwindcss(),
      sveltePreprocessor(),
      sveltekitPlugin(),
      bundlePagesPlugin(),
      lingui(),
      [...(process.env.TLS_DEV_SERVER === "1" ? [basicSsl()] : [])],
      {
        ...replicaForwardPlugin({
          forwardDomains: ["icp0.io", "ic0.app"],
          forwardRules: [
            {
              // `denied-app.com` is a second test-app origin used as an unlisted
              // (denied) dapp in the per-app gating e2e test.
              // `a.` and `b.` are siblings of one domain, with `auth.` as the
              // derivation origin they share, so the session designs'
              // cross-subdomain behaviour has somewhere to happen. All of them
              // are the same canister, so one alternative-origins list serves
              // every one of them.
              // The long `*.nice-name.com` host is wider than the sign-in panel
              // and has no hyphen to wrap at, for the authorize layout e2e test.
              hosts: [
                "nice-name.com",
                "a.nice-name.com",
                "b.nice-name.com",
                "auth.nice-name.com",
                "denied-app.com",
                "averyveryverylongappsubdomainwithnohyphenstobreakat.nice-name.com",
              ],
              canisterName: "test_app",
            },
            {
              hosts: ["nice-issuer-custom-orig.com"],
              canisterName: "issuer",
            },
            ...(process.env.NO_HOT_RELOAD === "1"
              ? [
                  {
                    hosts: [
                      "id.ai",
                      "identity.ic0.app",
                      "identity.internetcomputer.org",
                    ],
                    canisterName:
                      process.env.SEPARATE_FRONTEND_CANISTER === "1"
                        ? "internet_identity_frontend"
                        : "internet_identity",
                  },
                  ...(process.env.SEPARATE_FRONTEND_CANISTER === "1"
                    ? [
                        {
                          hosts: ["backend.id.ai"],
                          canisterName: "internet_identity",
                        },
                      ]
                    : []),
                ]
              : []),
          ],
        }),
        apply: "serve",
      },
    ],
    server:
      command !== "serve"
        ? {}
        : {
            https: process.env.TLS_DEV_SERVER === "1" ? {} : undefined,
            proxy: {
              "/api": {
                // `readReplicaPort` shells out to `icp`, so it must not run while
                // the config is merely being resolved — svelte-check resolves it
                // in serve mode to preprocess `<style>` blocks, where no replica
                // is running. Vite reads `target` when it creates the proxy at
                // dev-server start, by which point the replica is up.
                get target() {
                  return `http://127.0.0.1:${readReplicaPort()}`;
                },
                changeOrigin: true,
              },
            },
            allowedHosts: ["icp-api.io"],
            cors: {
              origin: [
                "https://id.ai",
                "https://identity.internetcomputer.org",
                "https://identity.ic0.app",
                "https://nice-name.com",
                "https://a.nice-name.com",
                "https://b.nice-name.com",
                "https://auth.nice-name.com",
                "https://denied-app.com",
                "https://nice-issuer-custom-orig.com",
                "https://be2us-64aaa-aaaaa-qaabq-cai.icp0.io",
                // Test app
                "https://bd3sg-teaaa-aaaaa-qaaba-cai.icp0.io",
                // Test app
                "https://bd3sg-teaaa-aaaaa-qaaba-cai.ic0.app",
                // Issuer
                "https://bkyz2-fmaaa-aaaaa-qaaaq-cai.icp0.io",
                // Issuer
                "https://bkyz2-fmaaa-aaaaa-qaaaq-cai.ic0.app",
              ],
            },
          },
  };
});
