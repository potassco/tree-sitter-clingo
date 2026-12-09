# Development

The grammar is defined in `grammar.js` together with the external scanner in
`src/scanner.c`. The generated parser in `src` is committed to the repository
so that the packages can be built without the [tree-sitter CLI][cli]. After
changing the grammar, regenerate the parser and run the tests:

```bash
npm install
npx tree-sitter generate
npx tree-sitter test
```

The tests in `test/corpus` check the syntax trees of example programs, and the
tests in `test/highlight` check the highlight queries.

## Maintenance

The script `scripts/maintain.py` automates recurring maintenance tasks. It
needs Node.js, Rust, Go, and Python 3.11 or newer, and the GitHub CLI `gh` for
the remote check.

`scripts/maintain.py check`
:   Runs the tests of all bindings (Node.js, Rust, Go, and Python), checks that
    the generated parser is up to date, that the versions in all package files
    agree and are newer than the published ones, that `npm audit` finds no
    vulnerabilities, and that the working tree is clean and in sync with the
    remote. With `--remote`, it additionally runs the publish workflow on
    GitHub, which builds all packages without publishing them.

`scripts/maintain.py update`
:   Updates the npm, Cargo, and Go dependencies to their latest versions,
    regenerates the parser, and runs the tests and `npm audit`.

`scripts/maintain.py bump VERSION`
:   Sets the version in all package files and lock files and regenerates the
    parser.

The commands `check` and `update` accept the option `--skip-python` to skip
the tests of the Python bindings.

See [deployment](DEPLOYMENT.md) for how the script is used for releases.

## Comparing with clingo

The grammar follows the parser of clingo 6. The script `scripts/fuzz.py`
generates random programs and mutants of them and checks that tree-sitter and
`clingo --mode=parse` accept the same programs, split them into the same
tokens, and build the same operator structure. It uses the program generator
of clingo's own parser fuzzer (`fuzz/parse.py` in the clingo repository) and
needs the Python packages `tree-sitter` and `tree-sitter-clingo` built from
this repository:

```bash
python3 -m venv .venv
.venv/bin/pip install ".[core]"
.venv/bin/python scripts/fuzz.py --clingo path/to/clingo --generator path/to/clingo/fuzz 0 1000
```

Reinstall the package after changing the grammar. Known differences, which
are deliberately not detected by tree-sitter, are listed in `KNOWN` in the
script:

- projections like `p(*)` are accepted in all terms, while clingo only permits
  them in body atoms and conditions;
- f-string format specifications like `{X:,x}` are not checked;
- arities and theory operator priorities are not range checked.

## Documentation

The documentation is built with [zensical] from the files in `docs`. Install
the documentation dependencies with

```bash
pip install zensical pygments-clingo
```

To run the documentation locally use the following command and click the
provided link to open it in the browser.

```bash
zensical serve
```

[cli]: https://tree-sitter.github.io/tree-sitter/cli/
[zensical]: https://zensical.org/
