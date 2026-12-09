# Doc Comments

Doc comments document predicates right where they are defined. They are block
comments starting with `%*!`, so *clingo* ignores them, while tools built on the
grammar can read them.

```clingo
%*! reach(X, Y)
Node `Y` is reachable from node `X`.

The relation is the transitive closure of `edge/2`.

Args:
- X: the start node
- Y: the reachable node,
     which might be `X` itself if there is a cycle
*%
reach(X, Y) :- edge(X, Y).
reach(X, Z) :- reach(X, Y), edge(Y, Z).
```

## Syntax

A doc comment consists of three parts:

Predicate
:   After `%*!` comes the name of the predicate followed by its arguments as a
    comma-separated list of variables in parentheses. The parentheses are
    omitted for predicates without arguments, as in `%*! done`.

Description
:   The text after the predicate describes it. It can span multiple lines and
    is meant to be written in Markdown.

Arguments
:   An optional section starting with `Args:` at the beginning of a line
    describes the arguments. Each argument starts with `-` at the beginning of
    a line followed by the variable, a colon, and its description, which can
    continue on the following lines.

The doc comment ends with `*%`. Like other block comments, doc comments can
contain nested block comments, which are part of the description:

```clingo
%*! p(X)
Some description. %* a nested comment *%

Args:
- X: an argument
*%
```

If the text after `%*!` does not start with a predicate, as in
`%*! TODO: check this *%`, the comment is an ordinary block comment.

## Placement

Doc comments can appear anywhere a comment can appear. Usually, they are placed
between statements right before the rules defining the predicate. Editors only
highlight doc comments between statements; inside statements, they are shown as
ordinary comments.

## Syntax Tree

In the syntax tree, a doc comment is a `doc_comment` node with the fields
`predicate`, `description`, and `arguments`. The doc comment of the first
example looks as follows:

```
(doc_comment
  predicate: (doc_predicate
    name: (identifier)
    variables: (variables
      (variable)
      (variable)))
  description: (doc_desc)
  arguments: (doc_args
    (doc_arg
      variable: (variable)
      description: (doc_desc))
    (doc_arg
      variable: (variable)
      description: (doc_desc))))
```

See [the examples](examples/doc-comments.md) for how to extract
documentation from a program.
