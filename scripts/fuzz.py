#!/usr/bin/env python3
"""
Differential fuzzer: tree-sitter-clingo against the clingo 6 parser.

Random programs come from the generator of clingo's own parser fuzzer
(fuzz/parse.py in the clingo repository), extended with more lexical variety
(number formats, string escapes, identifiers with primes, comments). For each
program and a number of mutants (tokens deleted, duplicated, swapped or
replaced), clingo 6 (`clingo --mode=parse`) and tree-sitter must agree on
whether the input is syntactically valid. If both accept a program, they must
also agree on its tokens and structure: the program is rebuilt from the
tree-sitter tree with spaces between all tokens and, in a second step, with
parentheses around every operation, and clingo must print the rebuilt
programs exactly like the original. Disagreements are shrunk to a minimal
input and printed once per distinct shrunk input. Differences listed in KNOWN
are skipped.

usage: scripts/fuzz.py [--clingo PATH] [--generator DIR] [-j N] SEED0 SEED1

Requires the Python packages tree-sitter and tree-sitter-clingo (install this
repository with `pip install ".[core]"`, which builds the current grammar).
"""

import argparse
import importlib.util
import multiprocessing
import os
import random
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DEFAULT_CLINGO = ROOT.parent / "parsertest" / "build" / "relinfo" / "bin" / "clingo"
DEFAULT_GENERATOR = ROOT.parent / "parsertest" / "fuzz"

# lexical variants mixed into the generated programs as (valid, invalid)
# pairs; invalid ones are picked rarely so that most programs stay valid
NUMBERS = (
    ["0", "7", "42", "123456789012345678901234567890", "0x1F", "0xff", "0x0",
     "0o17", "0o10", "0o0", "0o777", "0b101", "0b0", "1'000", "12'345'678"],
    ["0X1F", "0xG", "0o8", "0O7", "0b2", "0B1", "1'00", "0'000", "1''000", "00", "017"],
)
STRING_PARTS = (
    ["x", " ", "\\n", "\\t", "\\r", '\\"', "\\\\", "\\u{48}", "\\u{1F600}", "%", "#"],
    ["\\u{}", "\\u{1234567}", "\\q"],
)
FSPECS = (
    ["", ":", ":>3", ": <5", ":x^10", ":*=+#08_x", ":05", ":,", ":_d", ":b", ":c",
     ":o", ":X", ":n", ":s", "!r", "!s", "!r:>4", "[0]", "[12].a", ".a.b",
     "[0]!s: ^7", ":-", ": ", ":#", ":<<"],
    [":{", "!x", "[01]", ".A", ":5.", ":,x", ":_c"],
)
INVALID = 0.05
IDS = ["a", "b", "c", "f", "g", "p", "q", "a'", "_a", "'b", "x_1"]
VARS = ["X", "Y", "Z", "_", "_X", "X'", "'Y"]
RELS = ["<", "<=", ">", ">=", "=", "!=", "==", "<>"]
THEORY_OPS = ["+", "-", "*", "**", "<=", "=", "!", "@@", "-*", "..", ";", "&"]
SEPARATORS = [
    (0.03, " %* c *% "),
    (0.01, " %* a %* nested *% b *% "),
    (0.04, " % c\n"),
    (0.01, " %\n"),
    (0.01, "\n#! shebang\n"),
    # doc comments where statements may start, block comments elsewhere
    (0.01, " %*! p(X, Y) desc\nArgs:\n- X: x %* - Y: *% y\n- Y:*% "),
    (0.005, " %*! P *% "),
    (0.1, "\n"),
    (0.02, "\t"),
    # glue tokens together to check how they are lexed
    (0.15, ""),
]


def load_generator(path):
    spec = importlib.util.spec_from_file_location("clingo_parse_fuzz", Path(path) / "parse.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    mod.IDS[:] = IDS
    mod.VARS[:] = VARS
    mod.RELS[:] = RELS

    class Gen(mod.Gen):
        def variant(self, pair):
            return self.pick(pair[1] if self.chance(INVALID) else pair[0])

        def number(self):
            if self.chance(0.3):
                return [self.variant(NUMBERS)]
            return super().number()

        def fstring(self, d):
            if self.chance(0.5):
                return super().fstring(d)
            res = 'f"'
            for _ in range(self.rnd.randint(0, 2)):
                res += self.pick(["a", "{{", "}}", " ", "\\n", "\\u{48}"])
                if self.chance(0.8):
                    res += "{" + " ".join(self.term(d)) + self.variant(FSPECS) + "}"
            return [res + '"']

        def statement(self):
            if self.chance(0.08):
                return self.theory_definition()
            return super().statement()

        def theory_operators(self):
            ops = [[self.pick(THEORY_OPS)] for _ in range(self.rnd.randint(1, 2))]
            return ["{"] + self.sep(ops, ",") + ["}"]

        def theory_definition(self):
            """A theory definition; neighboring tokens are sometimes glued
            together to check how operators and separators are lexed."""
            defs = []
            for _ in range(self.rnd.randint(0, 3)):
                if self.chance(0.5):
                    ops = []
                    for _ in range(self.rnd.randint(0, 2)):
                        op = [self.pick(THEORY_OPS), ":", self.pick(["0", "1", "2"]), ","]
                        op += self.pick([["unary"], ["binary", ",", "left"], ["binary", ",", "right"]])
                        ops.append(op)
                    defs.append([self.pick(IDS), "{"] + self.sep(ops, ";") + ["}"])
                else:
                    atom = ["&", self.pick(IDS), "/", self.pick(["0", "1"]), ":", self.pick(IDS), ","]
                    if self.chance(0.3):
                        atom += self.theory_operators() + [",", self.pick(IDS), ","]
                    defs.append(atom + [self.pick(["head", "body", "directive", "any"])])
            res = ["#theory", self.pick(IDS), "{"] + self.sep(defs, ";") + ["}", "."]
            for _ in range(self.rnd.randint(0, 2)):
                i = self.rnd.randrange(len(res) - 1)
                res[i : i + 2] = [res[i] + res[i + 1]]
            return res

        def string(self):
            if self.chance(0.3):
                n = self.rnd.randint(0, 3)
                return ['"' + "".join(self.variant(STRING_PARTS) for _ in range(n)) + '"']
            return super().string()

    return Gen, mod.mutate


def join(rnd, tokens):
    """Interleave tokens with random separators (spaces, newlines, comments)."""
    res = []
    for tok in tokens:
        res.append(tok)
        r = rnd.random()
        for p, sep in SEPARATORS:
            if r < p:
                res.append(sep)
                break
            r -= p
        else:
            res.append(" ")
    return res


# nodes whose text is copied verbatim when rebuilding a program from the tree
ATOMIC = {"string", "fstring", "number", "identifier", "variable", "doc_comment", "code"}
COMMENTS = {"line_comment", "block_comment"}
# nodes that get explicit parentheses
OPERATIONS = {"binary_operation", "unary_operation"}

# messages of clingo errors that tree-sitter deliberately does not detect
KNOWN = [
    # projections like p(*) are only permitted in body atoms and conditions;
    # tree-sitter accepts them in all terms
    "projection not permitted in this context",
    # semantic check of f-string format specifications like {X:,x}
    "invalid format specification",
    # arities and theory operator priorities must fit into 32 bits
    "expected one of <int32> but got <number>",
]

OK = "ok"
ONLY_CLINGO = "only clingo accepts"
ONLY_TS = "only tree-sitter accepts"
STRUCTURE = "different structure"
TOKENS = "different tokens"
SKIP = "known difference"
TIMEOUT = "clingo timed out"


def parenthesize(node, out, operations=True, show=True):
    """Rebuild the program from the tree with spaces between all tokens.

    With show set, terms of show statements are put in parentheses because
    clingo prints `#show -a/2.` and `#show (-a/2).` differently. With
    operations set, all operations get parentheses, too.
    """
    if node.type in COMMENTS:
        return
    if node.type in ATOMIC or node.child_count == 0:
        out.append(node.text.decode())
        return
    wrap = operations and node.type in OPERATIONS
    term = node.child_by_field_name("term") if show and node.type == "show_term" else None
    if wrap:
        out.append("(")
    for child in node.children:
        if child == term:
            out.append("(")
        parenthesize(child, out, operations, show)
        if child == term:
            out.append(")")
    if wrap:
        out.append(")")

class Checker:
    def __init__(self, clingo):
        import tree_sitter
        import tree_sitter_clingo

        self.clingo = clingo
        self.parser = tree_sitter.Parser(tree_sitter.Language(tree_sitter_clingo.language()))

    def run_clingo(self, text):
        """Return clingo's output or None if it rejects the program."""
        res = subprocess.run(
            [self.clingo, "--mode=parse", "-"], input=text, capture_output=True, text=True, timeout=30
        )
        if res.returncode not in (0, 65):
            raise RuntimeError(f"clingo exited with {res.returncode}:\n{text}\n{res.stderr}")
        if res.returncode != 0:
            return None, res.stderr
        return res.stdout, res.stderr

    def classify(self, pieces):
        text = "".join(pieces)
        out, err = self.run_clingo(text)
        tree = self.parser.parse(text.encode())
        ts_ok = not tree.root_node.has_error
        if out is None:
            if ts_ok and any(msg in err for msg in KNOWN):
                return SKIP
            return ONLY_TS if ts_ok else OK
        if not ts_ok:
            return ONLY_CLINGO
        # tree-sitter must split the program into the same tokens as clingo
        tokens = []
        parenthesize(tree.root_node, tokens, False, False)
        if self.run_clingo(" ".join(tokens))[0] != out:
            return TOKENS
        plain, full = [], []
        parenthesize(tree.root_node, plain, False)
        parenthesize(tree.root_node, full)
        out_plain, _ = self.run_clingo(" ".join(plain))
        out_full, _ = self.run_clingo(" ".join(full))
        if out_plain is None:
            raise RuntimeError(f"clingo rejects rebuilt program:\n{' '.join(plain)}")
        return OK if out_plain == out_full else STRUCTURE

    def shrink(self, pieces, verdict):
        """Remove pieces while the classification stays the same."""
        pieces = list(pieces)
        size = max(1, len(pieces) // 2)
        while True:
            i, changed = 0, False
            while i < len(pieces):
                cand = pieces[:i] + pieces[i + size :]
                if cand and self.classify(cand) == verdict:
                    pieces, changed = cand, True
                else:
                    i += size
            if size == 1 and not changed:
                break
            size = max(1, size // 2)
        # normalize separators where possible
        cand = [p if p.strip() else " " for p in pieces]
        if self.classify(cand) == verdict:
            pieces = cand
        return "".join(pieces).strip()


CHECKER = None


def init_worker(clingo):
    global CHECKER
    CHECKER = Checker(clingo)


def number_value(tok):
    """The value of a valid number token or None."""
    try:
        return int(tok.replace("'", ""), 0)
    except ValueError:
        return None


def small_exponents(toks):
    """Replace large numbers in exponents.

    clingo evaluates powers of numbers while parsing, which takes very long
    for large exponents."""
    toks = list(toks)
    for i, tok in enumerate(toks):
        if tok != "**":
            continue
        depth = 0
        for j in range(i + 1, len(toks)):
            val = number_value(toks[j])
            if val is not None and val > 64:
                toks[j] = "3"
            if toks[j] in ("(", "|", "-", "~"):
                depth += toks[j] == "("
                continue
            depth -= toks[j] == ")"
            if depth <= 0:
                break
    big = r"(\*\*[\s(|~-]*)(?:0[xob])?[0-9a-fA-F']{3,}"
    return [re.sub(big, r"\g<1>3", tok) if tok.startswith("f\"") else tok for tok in toks]


def run_seed(args):
    seed, generator, mutants = args
    Gen, mutate = load_generator(generator)
    rnd = random.Random(seed)
    tokens = Gen(rnd, False).program()
    cases = [tokens] + [mutate(rnd, tokens) for _ in range(mutants)]
    found = []
    for toks in cases:
        pieces = join(rnd, small_exponents(toks))
        try:
            verdict = CHECKER.classify(pieces)
        except subprocess.TimeoutExpired:
            found.append((TIMEOUT, "".join(pieces), seed))
            continue
        if verdict not in (OK, SKIP):
            try:
                prg = CHECKER.shrink(pieces, verdict)
            except subprocess.TimeoutExpired:
                prg = "".join(pieces)
            found.append((verdict, prg, seed))
    return len(cases), found


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("seed0", type=int)
    parser.add_argument("seed1", type=int)
    parser.add_argument("--clingo", default=str(DEFAULT_CLINGO), help="clingo 6 binary")
    parser.add_argument("--generator", default=str(DEFAULT_GENERATOR), help="directory with clingo's fuzz/parse.py")
    parser.add_argument("--mutants", type=int, default=10, help="mutants per program")
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count())
    args = parser.parse_args()

    tasks = [(s, args.generator, args.mutants) for s in range(args.seed0, args.seed1)]
    total, seen = 0, {}
    with multiprocessing.Pool(args.jobs, init_worker, (args.clingo,)) as pool:
        for n, found in pool.imap_unordered(run_seed, tasks):
            total += n
            for verdict, prg, seed in found:
                if prg not in seen:
                    seen[prg] = (verdict, seed)
                    print(f"--- {verdict} (seed {seed})\n{prg}\n", flush=True)
    print(f"checked {total} programs, {len(seen)} distinct differences")
    sys.exit(1 if seen else 0)


if __name__ == "__main__":
    main()
