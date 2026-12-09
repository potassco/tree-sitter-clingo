# Syntax Trees

The following program parses two rules and prints the syntax tree as an
S-expression:

```python
import tree_sitter_clingo
from tree_sitter import Language, Parser

parser = Parser(Language(tree_sitter_clingo.language()))
tree = parser.parse(b"""
reach(X, Y) :- edge(X, Y).
reach(X, Z) :- reach(X, Y), edge(Y, Z).
""")
print(tree.root_node)
```

The tree of the first rule looks as follows. Named nodes like `rule` and
`body` describe the structure of the program, and fields like `head:` and
`atom:` name the children of a node:

```
(source_file
  (rule
    head: (literal
      atom: (symbolic_atom
        name: (identifier)
        arguments: (terms
          (variable)
          (variable))))
    body: (body
      (body_literal
        atom: (symbolic_atom
          name: (identifier)
          arguments: (terms
            (variable)
            (variable)))))))
```

!!! tip
    In a clone of the repository, `npx tree-sitter parse example.lp` prints the
    tree of a file in the same format, and `npx tree-sitter parse --cst
    example.lp` also shows the tokens.

The node types and their fields are listed in
[`src/node-types.json`](https://github.com/potassco/tree-sitter-clingo/blob/main/src/node-types.json).
