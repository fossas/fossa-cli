module.exports = {
  resolvers: [{
    canResolve: (wanted) => wanted.alias === 'foo',
    resolve: async () => ({
      id: 'foo@1.0.0',
      resolution: { type: 'crate', integrity: 'sha512-8ND1j3y9/HP94TOvGzr69/FgbkX2ruOldhLEsTWwcJVfo4oRjwemJmJxt7RJkKYH8tz7vYBP9JcKQY8CLuJ90Q==', tarball: 'https://registry.npmjs.org/is-positive/-/is-positive-3.1.0.tgz' },
      manifest: { name: 'foo', version: '1.0.0' },
    }),
  }],
}
