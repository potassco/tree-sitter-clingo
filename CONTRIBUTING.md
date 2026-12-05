# Contributing

Thank you for considering contributing to tree-sitter-clingo.
This file contains instructions that will help you to make a contribution.

## How to make a contribution

* Open an [issue](https://github.com/potassco/tree-sitter-clingo/issues/new) describing what you want to do.
* Fork the [potassco/tree-sitter-clingo](https://github.com/potassco/tree-sitter-clingo/) repo and create a branch for your changes.
* Submit a pull request to master with your changes.
* Respond to feedback on your pull request.
* If everything is fine your pull request is merged.

## Comparing with clingo

The grammar follows the parser of clingo 6. The script `scripts/fuzz.py`
generates random programs and mutants of them and checks that tree-sitter and
`clingo --mode=parse` accept the same programs and build the same operator
structure. It uses the program generator of clingo's own parser fuzzer
(`fuzz/parse.py` in the clingo repository) and needs the Python packages
`tree-sitter` and `tree-sitter-clingo` built from this repository:

```bash
python3 -m venv .venv
.venv/bin/pip install ".[core]"
.venv/bin/python scripts/fuzz.py --clingo path/to/clingo --generator path/to/clingo/fuzz 0 1000
```

Reinstall the package after changing the grammar. Known differences, which
are deliberately not detected by tree-sitter, are listed in `KNOWN` in the
script:

* projections like `p(*)` are accepted in all terms, while clingo only permits
  them in body atoms and conditions;
* f-string format specifications like `{X:,x}` are not checked;
* arities and theory operator priorities are not range checked;
* `;;` without a space between theory term and atom definitions is accepted,
  while clingo reads it as a theory operator.

## License

Any contribution intentionally submitted for inclusion in the work by you, shall be licensed under the terms of the [MIT license](https://github.com/potassco/tree-sitter-clingo/blob/master/LICENSE) without any additional terms or conditions.
