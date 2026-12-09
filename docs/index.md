---
hide:
  - navigation
  - toc
---

# tree-sitter-clingo

*tree-sitter-clingo* is a [tree-sitter](https://tree-sitter.github.io/) grammar
for the input language of [clingo](https://potassco.org/clingo/). It turns
answer set programs into concrete syntax trees, which editors use for syntax
highlighting, indentation, and code navigation, and which tools can query to
analyze programs. The grammar follows the parser of *clingo* 6 and extends it
with [doc comments](doc-comments.md) to document predicates.

```clingo
%*! reach(X, Y)
Node `Y` is reachable from node `X`.

Args:
- X: the start node
- Y: the reachable node
*%
reach(X, Y) :- edge(X, Y).
reach(X, Z) :- reach(X, Y), edge(Y, Z).

:- node(X), not reach(1, X).
#show reach/2.
```

<div class="grid cards" markdown>

-   :material-download: **[Getting Started](use/index.md)**

    Parse programs from Python, Node.js, Rust, Go, and C.

-   :material-comment-text-outline: **[Doc Comments](doc-comments.md)**

    Document predicates and their arguments right next to the rules.

-   :material-lightbulb-on: **[Examples](examples/index.md)**

    Inspect syntax trees, query programs, and extract documentation.

-   :material-puzzle: **[Projects](projects.md)**

    Editor plugins and tools built on the grammar.

</div>

!!! info
    *tree-sitter-clingo* is part of the [Potassco](https://potassco.org) suite.
