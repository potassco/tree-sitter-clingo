# Queries

[Queries](https://tree-sitter.github.io/tree-sitter/using-parsers/queries/)
match patterns in syntax trees. The following program finds the predicates
defined by rules, that is, the atoms in rule heads, together with their arities:

```python
import tree_sitter_clingo
from tree_sitter import Language, Parser, Query, QueryCursor

language = Language(tree_sitter_clingo.language())
parser = Parser(language)
tree = parser.parse(b"""
reach(X, Y) :- edge(X, Y).
reach(X, Z) :- reach(X, Y), edge(Y, Z).
:- reach(X, X), node(X).
""")

# predicates defined by rules (atoms in rule heads)
query = Query(language, """
(rule
  head: (literal
    atom: (symbolic_atom
      name: (identifier) @name
      arguments: (terms)? @args)))
""")
defined = set()
for _, match in QueryCursor(query).matches(tree.root_node):
    name = match["name"][0].text.decode()
    arity = match["args"][0].named_child_count if "args" in match else 0
    defined.add(f"{name}/{arity}")
print(sorted(defined))
```

It prints:

```
['reach/2']
```

The integrity constraint has no head and does not define a predicate. The
highlight queries in
[`queries/highlights.scm`](https://github.com/potassco/tree-sitter-clingo/blob/main/queries/highlights.scm)
use the same kind of patterns to distinguish atoms in heads from atoms in
bodies.
