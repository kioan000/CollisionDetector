import fs from 'node:fs'
import path from 'node:path'

/**
 * Writes index.html from a template, with a script tag for each JavaScript
 * file of the main entry (whose names carry a content hash in production).
 * It stands in for html-webpack-plugin, which brings dependencies with open
 * security advisories (html-minifier-terser, domutils, css-what).
 */
class InjectScripts {
  /** @param {string} template absolute path of the HTML template */
  constructor(template) {
    this.template = template
  }

  /** @param {import('webpack').Compiler} compiler */
  apply(compiler) {
    const { Compilation, sources } = compiler.webpack
    compiler.hooks.thisCompilation.tap('InjectScripts', (compilation) => {
      // Rebuild when the template changes (devServer.watchFiles reloads the page).
      compilation.fileDependencies.add(this.template)
      compilation.hooks.processAssets.tap(
        { name: 'InjectScripts', stage: Compilation.PROCESS_ASSETS_STAGE_SUMMARIZE },
        () => {
          const scripts = [...compilation.entrypoints.get('main').getFiles()]
            .filter((file) => file.endsWith('.js'))
            .map((file) => `<script defer src="${file}"></script>`)
            .join('\n')
          const html = fs
            .readFileSync(this.template, 'utf8')
            .replace('</head>', `${scripts}\n</head>`)
          compilation.emitAsset('index.html', new sources.RawSource(html))
        },
      )
    })
  }
}

/** @type {import('@elm-toolkit/webpack-elm-loader').ElmLoaderOptions} */
const elmLoaderOptions = {
  cwd: import.meta.dirname,
  // The demos send a message on every animation frame: the Elm debugger would
  // keep all of them in its history and slow the page down.
  debug: false,
  pathToElm: path.resolve(import.meta.dirname, '../node_modules/.bin/elm'),
}

/** @type {(env: unknown, argv: { mode?: string }) => import('webpack').Configuration} */
export default (_env, { mode = 'development' }) => ({
  mode,
  context: import.meta.dirname,
  entry: './index.js',
  output: {
    path: path.resolve(import.meta.dirname, 'dist'),
    filename: mode === 'production' ? '[name].[contenthash].js' : '[name].js',
    clean: true,
  },
  resolve: { extensions: ['.js', '.elm'] },
  module: {
    rules: [
      {
        test: /\.elm$/,
        exclude: [/elm-stuff/, /node_modules/],
        use: { loader: '@elm-toolkit/webpack-elm-loader', options: elmLoaderOptions },
      },
    ],
  },
  plugins: [new InjectScripts(path.resolve(import.meta.dirname, 'index.html'))],
  devServer: {
    hot: true,
    open: true,
    port: 8080,
    static: false,
    // The template is not a module, so hot updates cannot apply it: reload the page.
    watchFiles: [path.resolve(import.meta.dirname, 'index.html')],
  },
})
