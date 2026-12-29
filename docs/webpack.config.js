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
      },
    },
    module: {
      rules: [
        // Bundle markdown and Scala source into packed.js as strings
        { test: /\.(md|scala)$/, type: 'asset/source' },
      ],
    },
    output: {
      filename: 'packed.js',
      path: path.resolve(__dirname, 'packed'),
    },
  };
}
