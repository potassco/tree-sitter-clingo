# Doc Comments

[Doc comments](../doc-comments.md) are part of the syntax tree, so generating
documentation for a program takes only a few lines. The following program
turns the doc comments between statements into Markdown:

```python
import tree_sitter_clingo
from tree_sitter import Language, Parser

parser = Parser(Language(tree_sitter_clingo.language()))
tree = parser.parse(b"""
%*! reach(X, Y)
Node Y is reachable from node X.

Args:
- X: the start node
- Y: the reachable node
*%
reach(X, Y) :- edge(X, Y).
reach(X, Z) :- reach(X, Y), edge(Y, Z).
""")

for node in tree.root_node.children:
    if node.type != "doc_comment":
        continue
    predicate = node.child_by_field_name("predicate")
    print(f"## {predicate.text.decode().strip()}\n")
    description = node.child_by_field_name("description")
    if description is not None:
        print(description.text.decode().strip() + "\n")
    arguments = node.child_by_field_name("arguments")
    if arguments is not None:
        for arg in arguments.named_children:
            if arg.type == "doc_arg":
                var = arg.child_by_field_name("variable").text.decode()
                desc = arg.child_by_field_name("description")
                print(f"- `{var}`: {desc.text.decode().strip() if desc else ''}")
```

It prints:

```markdown
## reach(X, Y)

Node Y is reachable from node X.

- `X`: the start node
- `Y`: the reachable node
```
