# Deployment

Releases are published on [npm], [crates.io][crates], and [PyPI][pypi] whenever
a tag of form `vMajor.Minor.Revision` is pushed. The Go module is available
via the tag itself. The workflow `publish.yml` builds the packages, creates a
GitHub release, and publishes the packages via [trusted publishing][trusted].
For this to work, the trusted publishers on the three registries have to
reference the workflow and the matching GitHub environments `npm`, `crates`,
and `pypi`.

The version is bumped right after each release, so the main branch always
carries the version of the next release. To prepare a release, update the
dependencies, commit the changes, and run the pre-release checks:

```bash
scripts/maintain.py update
scripts/maintain.py check --remote
```

The option `--remote` runs the publish workflow on GitHub without publishing
anything to check that all packages build. Afterward, tag and push the release
and bump the version for the next one:

```bash
git tag vX.Y.Z
git push origin vX.Y.Z
scripts/maintain.py bump <next version>
```

## Documentation

The documentation is published to GitHub Pages whenever a release tag is
pushed. It can also be published manually by running the workflow `doc.yml`.
To enable this, go to the repository's **Settings**, open **Pages**, and set
the **Source** under **Build and deployment** to **GitHub Actions**. The
documentation is then available at
<https://docs.potassco.org/tree-sitter-clingo/>.

[crates]: https://crates.io/crates/tree-sitter-clingo
[npm]: https://www.npmjs.com/package/@potassco/tree-sitter-clingo
[pypi]: https://pypi.org/project/tree-sitter-clingo/
[trusted]: https://docs.pypi.org/trusted-publishers/
