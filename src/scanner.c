#include <string.h>

#include "tree_sitter/parser.h"

enum TokenType {
  EMPTY_POOL_ITEM_FIRST,
  EMPTY_POOL_ITEM,
  COLON,
  BLOCK_COMMENT,
  DOC_DESC,
  DOC_ARGS,
  DOC_LPAREN,
  DOC_MINUS,
  NEVER,
  DOC_START,
  DOC_WS,
  THEORY_COLON,
};

static bool is_space(int32_t c) {
  return c == ' ' || ('\t' <= c && c <= '\r');
}

static bool is_alnum(int32_t c) {
  return ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') ||
         ('0' <= c && c <= '9') || c == '_' || c == '\'';
}

static void skip_whitespace(TSLexer *lexer, bool skip) {
  while (is_space(lexer->lookahead)) {
    lexer->advance(lexer, skip);
  }
}

static bool match_string(TSLexer *lexer, const char *literal) {
  const char *p = literal;
  for (; *p; ++p) {
    if (lexer->lookahead != *p) {
      return false;
    }
    lexer->advance(lexer, false);
  }
  return true;
}

// Match `[_']*[a-z][A-Za-z0-9_']*` if upper is false and
// `[_']*[A-Z][A-Za-z0-9_']*` otherwise.
static bool match_name(TSLexer *lexer, bool upper) {
  while (lexer->lookahead == '_' || lexer->lookahead == '\'') {
    lexer->advance(lexer, false);
  }
  int32_t c = lexer->lookahead;
  if (upper ? !('A' <= c && c <= 'Z') : !('a' <= c && c <= 'z')) {
    return false;
  }
  while (is_alnum(lexer->lookahead)) {
    lexer->advance(lexer, false);
  }
  return true;
}

// Match the rest of an argument item `- X:` after the minus.
static bool match_doc_arg(TSLexer *lexer) {
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') {
    lexer->advance(lexer, false);
  }
  if (!match_name(lexer, true)) {
    return false;
  }
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') {
    lexer->advance(lexer, false);
  }
  return lexer->lookahead == ':';
}

/**
 * Lex the tokens of documentation comments.
 *
 * Doc comments have the form
 *
 *   %*! pred(X, Y)
 *   Description.
 *
 *   Args:
 *   - X: description of X
 *   - Y: description of Y
 *   *%
 *
 * The tokens are
 * - DOC_LPAREN: `(` after the predicate name,
 * - DOC_ARGS: `Args:` at the start of a line,
 * - DOC_MINUS: `-` at the start of a line followed by `X:`, and
 * - DOC_DESC: free text up to the closing `*%` or one of the tokens above.
 *
 * Here "start of a line" also includes the start of the token, which always
 * follows whitespace or the predicate. Like in clingo, nested block comments
 * are part of the text and `Args:` or `- X:` inside them are ignored.
 */
static bool doc_comment(TSLexer *lexer, const bool *valid_symbols) {
  if (valid_symbols[DOC_LPAREN] && lexer->lookahead == '(') {
    lexer->advance(lexer, false);
    lexer->result_symbol = DOC_LPAREN;
    return true;
  }
  bool empty = true;
  bool line_start = true;
  int depth = 0;
  lexer->result_symbol = DOC_DESC;
  while (true) {
    int32_t c = lexer->lookahead;
    if (lexer->eof(lexer)) {
      return false;
    }
    if (line_start && depth == 0 && c == '-' && valid_symbols[DOC_MINUS]) {
      lexer->advance(lexer, false);
      if (empty) {
        lexer->mark_end(lexer);
        if (match_doc_arg(lexer)) {
          lexer->result_symbol = DOC_MINUS;
          return true;
        }
      } else if (match_doc_arg(lexer)) {
        return true;
      }
    } else if (line_start && depth == 0 && c == 'A' &&
               valid_symbols[DOC_ARGS]) {
      if (match_string(lexer, "Args:")) {
        if (empty) {
          lexer->mark_end(lexer);
          lexer->result_symbol = DOC_ARGS;
        }
        return true;
      }
    } else if (c == '*') {
      lexer->advance(lexer, false);
      if (lexer->lookahead == '%') {
        if (depth == 0) {
          return !empty;
        }
        lexer->advance(lexer, false);
        --depth;
      }
    } else if (c == '%') {
      lexer->advance(lexer, false);
      if (lexer->lookahead == '*') {
        lexer->advance(lexer, false);
        ++depth;
      }
    } else {
      lexer->advance(lexer, false);
    }
    // everything consumed so far belongs to the description
    if (!valid_symbols[DOC_DESC]) {
      return false;
    }
    empty = false;
    lexer->mark_end(lexer);
    if (c == '\n') {
      line_start = true;
    } else if (!is_space(c)) {
      line_start = false;
    }
  }
}

static bool consume_blockcomment(TSLexer *lexer) {
  // Consume all characters while counting `%*` and `*%` occurrences.
  // Stop when the count hits zero.
  int open = 1;
  while (open > 0) {
    if (lexer->lookahead == 0) {
      return false;
    }
    if (lexer->lookahead == '%') {
      lexer->advance(lexer, false);
      if (lexer->lookahead == 0) {
        return false;
      }
      if (lexer->lookahead == '*') {
        lexer->advance(lexer, false);
        ++open;
      }
      continue;
    }
    if (lexer->lookahead == '*') {
      lexer->advance(lexer, false);
      if (lexer->lookahead == 0) {
        return false;
      }
      if (lexer->lookahead == '%') {
        lexer->advance(lexer, false);
        --open;
      }
      continue;
    }
    lexer->advance(lexer, false);
  }
  lexer->result_symbol = BLOCK_COMMENT;
  lexer->mark_end(lexer);
  return true;
}

bool tree_sitter_clingo_external_scanner_scan(void *payload, TSLexer *lexer,
                                              const bool *valid_symbols) {
  (void)payload;
  // all symbols are valid during error recovery
  bool recovery = valid_symbols[NEVER] && valid_symbols[DOC_DESC];

  // inside doc comments, whitespace is a token and nested block comments
  // are part of the description
  if (!recovery && valid_symbols[DOC_WS] && is_space(lexer->lookahead)) {
    skip_whitespace(lexer, false);
    lexer->result_symbol = DOC_WS;
    return true;
  }
  if (!recovery && (valid_symbols[DOC_ARGS] || valid_symbols[DOC_LPAREN] ||
                    valid_symbols[DOC_MINUS] || valid_symbols[DOC_DESC])) {
    return doc_comment(lexer, valid_symbols);
  }

  skip_whitespace(lexer, true);

  if (valid_symbols[BLOCK_COMMENT] && lexer->lookahead == '%') {
    lexer->advance(lexer, false);
    if (lexer->lookahead != '*') {
      return false;
    }
    lexer->advance(lexer, false);
    // `%*!` followed by a predicate name starts a doc comment; everything
    // else is a block comment
    if (lexer->lookahead == '!' && valid_symbols[DOC_START]) {
      lexer->advance(lexer, false);
      lexer->mark_end(lexer);
      skip_whitespace(lexer, false);
      if (match_name(lexer, false)) {
        lexer->result_symbol = DOC_START;
        return true;
      }
    }
    return consume_blockcomment(lexer);
  }

  // like clingo's lexer, a colon followed by `-` or `~` is read as `:-` or
  // `:~`, and in theory atoms, a colon followed by operator characters is
  // read as a theory operator
  if ((valid_symbols[COLON] || valid_symbols[THEORY_COLON]) &&
      lexer->lookahead == ':') {
    lexer->advance(lexer, false);
    int32_t c = lexer->lookahead;
    if (valid_symbols[THEORY_COLON]) {
      if (c != 0 && strchr("/!<=>+-*\\?&@|:;~^.", c) != NULL) {
        return false;
      }
      lexer->result_symbol = THEORY_COLON;
      return true;
    }
    if (c == '-' || c == '~') {
      return false;
    }
    lexer->result_symbol = COLON;
    return true;
  }

  if (valid_symbols[EMPTY_POOL_ITEM_FIRST]) {
    if (lexer->lookahead == ';') {
      lexer->result_symbol = EMPTY_POOL_ITEM_FIRST;
      return true;
    }
    return false;
  }

  if (valid_symbols[EMPTY_POOL_ITEM]) {
    if (lexer->lookahead == ';' || lexer->lookahead == ')') {
      lexer->result_symbol = EMPTY_POOL_ITEM;
      return true;
    }
    return false;
  }

  return false;
}

// the scanner is stateless

void *tree_sitter_clingo_external_scanner_create(void) { return NULL; }

void tree_sitter_clingo_external_scanner_destroy(void *payload) {
  (void)payload;
}

unsigned tree_sitter_clingo_external_scanner_serialize(void *payload,
                                                       char *buffer) {
  (void)payload;
  (void)buffer;
  return 0;
}

void tree_sitter_clingo_external_scanner_deserialize(void *payload,
                                                     char const *buffer,
                                                     unsigned length) {
  (void)payload;
  (void)buffer;
  (void)length;
}
