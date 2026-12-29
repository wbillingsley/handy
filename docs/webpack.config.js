// The entry point (the linked Scala.js output) is passed in by build.sbt, so it follows Scala version changes
const path = require('path');

module.exports = (env) => {
  return {
    mode: env.mode,
    entry: env.entry,
    resolve: {
      // sbt 2 puts the linked JS under the root target/out/..., outside docs/, so its imports can't find
      // docs/node_modules by searching upwards. Tell webpack where they are.
      modules: [path.resolve(__dirname, 'node_modules'), 'node_modules'],
      alias: {
        // The repository's own markdown (README.md, SEMANTICS.md, CHANGELOG.md), so the site and the repo say the same
        'handy-root': path.resolve(__dirname, '..'),
        // The examples' own source, so the code a page shows is the code it runs
        'handy-docs-src': path.resolve(__dirname, 'src/main/scala'),
        // The logo lives in the top-level branding/ directory (not MIT licensed; see LICENSE.txt and TRADEMARKS.md).
        'handy-branding': path.resolve(__dirname, '../branding'),
      },
    },
    module: {
      rules: [
        // Bundle markdown and Scala source into packed.js as strings
        { test: /\.(md|scala)$/, type: 'asset/source' },
        // Bundle SVGs into packed.js as data URLs, so the deployed site needs no separate image files
        { test: /\.svg$/, type: 'asset/inline' },
      ],
    },
    output: {
      filename: 'packed.js',
      path: path.resolve(__dirname, 'packed'),
    },
  };
}
