# Bindings

The grammar is available as a package for several languages. Each package
provides the language, which is then passed to the tree-sitter parser of the
respective language.

=== "Python"

    Install the package from [PyPI](https://pypi.org/project/tree-sitter-clingo/)
    together with the tree-sitter bindings:

    ```bash
    pip install tree-sitter-clingo[core]
    ```

    ```python
    import tree_sitter_clingo
    from tree_sitter import Language, Parser

    parser = Parser(Language(tree_sitter_clingo.language()))
    tree = parser.parse(b"reach(X, Y) :- edge(X, Y).")
    print(tree.root_node)
    ```

=== "Node.js"

    Install the package from
    [npm](https://www.npmjs.com/package/@potassco/tree-sitter-clingo):

    ```bash
    npm install tree-sitter @potassco/tree-sitter-clingo
    ```

    ```javascript
    const Parser = require("tree-sitter");
    const Clingo = require("@potassco/tree-sitter-clingo");

    const parser = new Parser();
    parser.setLanguage(Clingo);
    const tree = parser.parse("reach(X, Y) :- edge(X, Y).");
    console.log(tree.rootNode.toString());
    ```

=== "Rust"

    Add the crate from [crates.io](https://crates.io/crates/tree-sitter-clingo)
    ([API documentation](https://docs.rs/tree-sitter-clingo)):

    ```bash
    cargo add tree-sitter tree-sitter-clingo
    ```

    ```rust
    fn main() {
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&tree_sitter_clingo::LANGUAGE.into())
            .expect("Error loading Clingo parser");
        let tree = parser.parse("reach(X, Y) :- edge(X, Y).", None).unwrap();
        println!("{}", tree.root_node().to_sexp());
    }
    ```

=== "Go"

    Add the module with the
    [Go bindings](https://github.com/tree-sitter/go-tree-sitter):

    ```bash
    go get github.com/potassco/tree-sitter-clingo
    ```

    ```go
    package main

    import (
        "fmt"

        tree_sitter "github.com/tree-sitter/go-tree-sitter"
        tree_sitter_clingo "github.com/potassco/tree-sitter-clingo/bindings/go"
    )

    func main() {
        parser := tree_sitter.NewParser()
        defer parser.Close()
        parser.SetLanguage(tree_sitter.NewLanguage(tree_sitter_clingo.Language()))

        tree := parser.Parse([]byte("reach(X, Y) :- edge(X, Y)."), nil)
        defer tree.Close()
        fmt.Println(tree.RootNode().ToSexp())
    }
    ```

=== "C"

    Build the library with the
    [tree-sitter CLI](https://tree-sitter.github.io/tree-sitter/cli/) or
    `make`, which also installs a `pkg-config` file:

    ```bash
    make
    make install
    ```

    The library provides the function `tree_sitter_clingo()`, which returns the
    language to pass to `ts_parser_set_language()`.

## Command Line

The [tree-sitter CLI](https://tree-sitter.github.io/tree-sitter/cli/) can parse
and highlight files directly. In a clone of the repository, run:

```bash
npx tree-sitter parse example.lp
npx tree-sitter highlight example.lp
```
