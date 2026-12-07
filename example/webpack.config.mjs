import path from 'node:path'
import HtmlWebpackPlugin from 'html-webpack-plugin'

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
  plugins: [new HtmlWebpackPlugin({ template: './index.html' })],
  devServer: { hot: true, open: true, port: 8080, static: false },
})
