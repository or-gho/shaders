import { fileURLToPath } from 'node:url'
import { dirname, resolve } from 'node:path'

const here = dirname(fileURLToPath(import.meta.url))
const webRoot = resolve(here, '../_build/default/web')
const nm = resolve(webRoot, 'output/node_modules')

// Melange emits bare imports like "melange/stdlib.js" and
// "shaders_of_ocaml.core/shaders_of_ocaml.js"; the generated
// output/node_modules dirs have no package.json, so point vite
// straight at them.
const pkgs = [
  'melange',
  'melange.js',
  'melange.dom',
  'melange-fetch',
  'melange-webapi',
  'melange.__private__.melange_mini_stdlib',
  'reason-react',
  'shaders_of_ocaml.core',
  'shaders_of_ocaml.utils',
]

export default {
  root: webRoot,
  resolve: {
    alias: {
      ...Object.fromEntries(pkgs.map((p) => [p, resolve(nm, p)])),
    },
  },
  // These packages are dune build artifacts rewritten by `dune build @web`;
  // never let vite's dep optimizer serve a stale pre-bundled copy.
  optimizeDeps: { exclude: pkgs },
  server: { port: 8000, strictPort: true },
}
