
#ifdef HANDLE_SIGNALS
#include <signal.h>

void signal_callback_handler(int signum) {
  if (signum == SIGINT) {
    putstr("Caught SIGINT (Ctrl+C), exiting gracefully...\n");
    putstr("Tokenizer at ");
    putstr(fd_filepath);
#ifdef INCLUDE_LINE_NUMBER_ON_ERROR
    putstr(":");
    putint(line_number);
    putstr(":");
    putint(column_number);
#endif
    putstr("\n");
    exit(1);
  }
}
#endif

void print_string_char(int c) {
  if (c == 7)       putstr("\\a");
  else if (c == 8)  putstr("\\b");
  else if (c == 12) putstr("\\f");
  else if (c == 10) putstr("\\n");
  else if (c == 13) putstr("\\r");
  else if (c == 9)  putstr("\\t");
  else if (c == 11) putstr("\\v");
  else if (c == '\\' || c == '\'' || c == '"') { putchar('\\'); putchar(c); }
  else if (c < 32 || c > 126) { putchar('\\'); putint(c >> 6); putint((c >> 3) & 7); putint(c & 7); }
  else putchar(c);
}

void print_tok_string(int symbol) {
  char *string_start = symbol_buf(symbol);
  char *string_end = string_start + symbol_len(symbol);

  while (string_start < string_end) {
    print_string_char(*string_start);
    ++string_start;
  }
}

int print_tok_indent_level = 0;
int print_tok_preceding_nl_count = 0;
void print_tok_indent() {
  int i = 0;
  while (i < print_tok_indent_level) {
    putchar(' '); putchar(' ');
    ++i;
  }
}

void print_tok(int tok, int val) {
  // print_tok treats '{', '}' and '\n' specially:
  // - '{' increases the indent level by 2
  // - '}' decreases the indent level by 2
  // - '\n' prints a newline and increments print_tok_preceding_nl_count

  // When print_tok_preceding_nl_count is not 0, print_tok_indent is called
  // before printing the token This ensures that tokens are properly indented
  // after a newline.

  if (tok == '\n') {
    if (print_tok_preceding_nl_count >= 2) return; // Skip consecutive newlines
    ++print_tok_preceding_nl_count;
    putchar('\n');
    return;
  } else if (tok == '{') {
    print_tok_indent();
    putchar(tok);
    ++print_tok_indent_level;
    return;
  } else if (tok == '}') {
    --print_tok_indent_level;
    print_tok_indent();
    putchar(tok);
    return;
  }

  if (print_tok_preceding_nl_count != 0) {
    print_tok_indent();
    print_tok_preceding_nl_count = 0;
  }


  if      (tok == BREAK_KW)     putstr("break");
#ifdef SUPPORT_SWITCH
  else if (tok == CASE_KW)      putstr("case");
#endif
  else if (tok == CONTINUE_KW)  putstr("continue");
#ifdef SUPPORT_SWITCH
  else if (tok == DEFAULT_KW)   putstr("default");
#endif
#ifdef SUPPORT_DO_WHILE
  else if (tok == DO_KW)        putstr("do");
#endif
  else if (tok == ELSE_KW)      putstr("else");
#ifdef SUPPORT_FOR
  else if (tok == FOR_KW)       putstr("for");
#endif
  else if (tok == IF_KW)        putstr("if");
  else if (tok == RETURN_KW)    putstr("return");
#ifdef SUPPORT_SIZEOF
  else if (tok == SIZEOF_KW)    putstr("sizeof");
#endif
#ifdef SUPPORT_SWITCH
  else if (tok == SWITCH_KW)    putstr("switch");
#endif
#ifdef SUPPORT_TYPE_SPECIFIERS
  else if (tok == TYPEDEF_KW)   putstr("typedef");
#endif
  else if (tok == WHILE_KW)     putstr("while");
  else if (tok == CHAR_KW)      putstr("char");
  else if (tok == DOUBLE_KW)    putstr("double");
  else if (tok == ENUM_KW)      putstr("enum");
  else if (tok == FLOAT_KW)     putstr("float");
  else if (tok == INT_KW)       putstr("int");
  else if (tok == LONG_KW)      putstr("long");
  else if (tok == SHORT_KW)     putstr("short");
  else if (tok == SIGNED_KW)    putstr("signed");
  else if (tok == UNSIGNED_KW)  putstr("unsigned");
  else if (tok == VOID_KW)      putstr("void");

// Type qualifiers and storage class specifiers
  else if (tok == CONST_KW)     putstr("const");
#ifdef SUPPORT_TYPE_SPECIFIERS
  else if (tok == AUTO_KW)      putstr("auto");
  else if (tok == EXTERN_KW)    putstr("extern");
  else if (tok == REGISTER_KW)  putstr("register");
  else if (tok == STATIC_KW)    putstr("static");
  else if (tok == VOLATILE_KW)  putstr("volatile");
  else if (tok == INLINE_KW)    putstr("inline");
#endif

#ifdef SUPPORT_GOTO
  else if (tok == GOTO_KW)      putstr("goto");
#endif
#ifdef SUPPORT_STRUCT_UNION
  else if (tok == STRUCT_KW)    putstr("struct");
  else if (tok == UNION_KW)     putstr("union");
#endif

  else if (tok == AMP_AMP)      putstr("&&");
  else if (tok == AMP_EQ)       putstr("&=");
#ifdef SUPPORT_STRUCT_UNION
  else if (tok == ARROW)        putstr("->");
#endif
  else if (tok == BAR_BAR)      putstr("||");
#ifdef GAMBIT_MODE
  else if (tok == BAR_EQ)       putstr("||=");
#else
  else if (tok == BAR_EQ)       putstr("|=");
#endif
  else if (tok == CARET_EQ)     putstr("^=");
  else if (tok == EQ_EQ)        putstr("==");
  else if (tok == GT_EQ)        putstr(">=");
  else if (tok == LSHIFT_EQ)    putstr("<<=");
  else if (tok == LSHIFT)       putstr("<<");
  else if (tok == LT_EQ)        putstr("<=");
  else if (tok == MINUS_EQ)     putstr("-=");
  else if (tok == MINUS_MINUS)  putstr("--");
  else if (tok == EXCL_EQ)      putstr("!=");
  else if (tok == PERCENT_EQ)   putstr("%=");
  else if (tok == PLUS_EQ)      putstr("+=");
  else if (tok == RSHIFT_EQ)    putstr(">>=");
  else if (tok == RSHIFT)       putstr(">>");
  else if (tok == SLASH_EQ)     putstr("/=");
  else if (tok == STAR_EQ)      putstr("*=");
#ifdef FULL_PREPROCESSOR_SUPPORT
  else if (tok == HASH_HASH)    putstr("##");
#endif
  else if (tok == PLUS_PLUS_PRE)    putstr("++");
  else if (tok == MINUS_MINUS_PRE)  putstr("--");
  else if (tok == PLUS_PLUS_POST)   putstr("++");
  else if (tok == MINUS_MINUS_POST) putstr("--");
#ifdef SUPPORT_VARIADIC_FUNCTIONS
  else if (tok == ELLIPSIS)         putstr("...");
#endif

  else if (tok == FUN_DECL)         putstr("fun_decl");
  else if (tok == CAST)             putstr("cast");
#ifdef SUPPORT_COMPLEX_INITIALIZER
  else if (tok == INITIALIZER_LIST) putstr("initializer_list");
#endif
  else if (tok == DECL)             putstr("decl");
  else if (tok == DECLS)            putstr("decls");
  else if (tok == LIST)             putstr("list");

  else if (tok == IDENTIFIER) {
    putstr(symbol_buf(val));
  } else if (tok == MACRO) {
    putchar('[');
    putstr(symbol_buf(val));
    putchar(']');
  }
  else if (tok == INTEGER) {
    putint(val);
  }
#ifdef PARSE_NUMERIC_LITERAL_WITH_BASE
  else if (tok == INTEGER_HEX || tok == INTEGER_OCT) {
    putint(val);
  }
#endif
#ifdef PARSE_NUMERIC_LITERAL_SUFFIX
  else if (tok == INTEGER_L || tok == INTEGER_LL) {
    putint(-val);
  } else if (tok == INTEGER_U || tok == INTEGER_UL || tok == INTEGER_ULL) {
    putint(-val);
    putchar('U');
  }
#endif
  else if (tok == CHARACTER) {
    putchar('\'');
    print_string_char(val);
    putchar('\'');
  } else if (tok == STRING) {
    putchar('"');
    print_tok_string(val);
    putchar('"');
  } else if (tok == MACRO_ARG) {
    putstr("ARG["); putint(val); putstr("]");
  } else {
#ifdef GAMBIT_MODE
    if (tok == '|') putstr("bar");
    else
#endif
    putchar(tok);
  }

  if (tok != '\n') putchar(' ');
}

// Show the type of a token.
// This is used for showing more helpful error messages.
void print_tok_type(int tok) {

  if      (tok == BREAK_KW)     putstr("break");
#ifdef SUPPORT_SWITCH
  else if (tok == CASE_KW)      putstr("case");
#endif
  else if (tok == CONTINUE_KW)  putstr("continue");
#ifdef SUPPORT_SWITCH
  else if (tok == DEFAULT_KW)   putstr("default");
#endif
#ifdef SUPPORT_DO_WHILE
  else if (tok == DO_KW)        putstr("do");
#endif
  else if (tok == ELSE_KW)      putstr("else");
#ifdef SUPPORT_FOR
  else if (tok == FOR_KW)       putstr("for");
#endif
  else if (tok == IF_KW)        putstr("if");
  else if (tok == RETURN_KW)    putstr("return");
#ifdef SUPPORT_SIZEOF
  else if (tok == SIZEOF_KW)    putstr("sizeof");
#endif
#ifdef SUPPORT_SWITCH
  else if (tok == SWITCH_KW)    putstr("switch");
#endif
#ifdef SUPPORT_TYPE_SPECIFIERS
  else if (tok == TYPEDEF_KW)   putstr("typedef");
#endif
  else if (tok == WHILE_KW)     putstr("while");
  else if (tok == CHAR_KW)      putstr("char");
  else if (tok == DOUBLE_KW)    putstr("double");
  else if (tok == ENUM_KW)      putstr("enum");
  else if (tok == FLOAT_KW)     putstr("float");
  else if (tok == INT_KW)       putstr("int");
  else if (tok == LONG_KW)      putstr("long");
  else if (tok == SHORT_KW)     putstr("short");
  else if (tok == SIGNED_KW)    putstr("signed");
  else if (tok == UNSIGNED_KW)  putstr("unsigned");
  else if (tok == VOID_KW)      putstr("void");

// Type qualifiers and storage class specifiers
  else if (tok == CONST_KW)     putstr("const");
#ifdef SUPPORT_TYPE_SPECIFIERS
  else if (tok == AUTO_KW)      putstr("auto");
  else if (tok == EXTERN_KW)    putstr("extern");
  else if (tok == REGISTER_KW)  putstr("register");
  else if (tok == STATIC_KW)    putstr("static");
  else if (tok == VOLATILE_KW)  putstr("volatile");
  else if (tok == INLINE_KW)    putstr("inline");
#endif

#ifdef SUPPORT_GOTO
  else if (tok == GOTO_KW)      putstr("goto");
#endif
#ifdef SUPPORT_STRUCT_UNION
  else if (tok == STRUCT_KW)    putstr("struct");
  else if (tok == UNION_KW)     putstr("union");
#endif

  else if (tok == AMP_AMP)      putstr("&&");
  else if (tok == AMP_EQ)       putstr("&=");
#ifdef SUPPORT_STRUCT_UNION
  else if (tok == ARROW)        putstr("->");
#endif
  else if (tok == BAR_BAR)      putstr("||");
#ifdef GAMBIT_MODE
  else if (tok == BAR_EQ)       putstr("||=");
#else
  else if (tok == BAR_EQ)       putstr("|=");
#endif
  else if (tok == CARET_EQ)     putstr("^=");
  else if (tok == EQ_EQ)        putstr("==");
  else if (tok == GT_EQ)        putstr(">=");
  else if (tok == LSHIFT_EQ)    putstr("<<=");
  else if (tok == LSHIFT)       putstr("<<");
  else if (tok == LT_EQ)        putstr("<=");
  else if (tok == MINUS_EQ)     putstr("-=");
  else if (tok == MINUS_MINUS)  putstr("--");
  else if (tok == EXCL_EQ)      putstr("!=");
  else if (tok == PERCENT_EQ)   putstr("%=");
  else if (tok == PLUS_EQ)      putstr("+=");
  else if (tok == RSHIFT_EQ)    putstr(">>=");
  else if (tok == RSHIFT)       putstr(">>");
  else if (tok == SLASH_EQ)     putstr("/=");
  else if (tok == STAR_EQ)      putstr("*=");
#ifdef FULL_PREPROCESSOR_SUPPORT
  else if (tok == HASH_HASH)    putstr("##");
#endif
  else if (tok == PLUS_PLUS_PRE)    putstr("++");
  else if (tok == MINUS_MINUS_PRE)  putstr("--");
  else if (tok == PLUS_PLUS_POST)   putstr("++");
  else if (tok == MINUS_MINUS_POST) putstr("--");
#ifdef SUPPORT_VARIADIC_FUNCTIONS
  else if (tok == ELLIPSIS)         putstr("...");
#endif

  else if (tok == FUN_DECL)         putstr("fun_decl");
  else if (tok == CAST)             putstr("cast");
#ifdef SUPPORT_COMPLEX_INITIALIZER
  else if (tok == INITIALIZER_LIST) putstr("initializer_list");
#endif
  else if (tok == DECL)             putstr("decl");
  else if (tok == DECLS)            putstr("decls");
  else if (tok == LIST)             putstr("list");

  else if (tok == IDENTIFIER)       putstr("identifier");
  else if (tok == INTEGER)          putstr("integer");
#ifdef PARSE_NUMERIC_LITERAL_WITH_BASE
  else if (tok == INTEGER_HEX)      putstr("integer_hex");
  else if (tok == INTEGER_OCT)      putstr("integer_oct");
#endif
#ifdef PARSE_NUMERIC_LITERAL_SUFFIX
  else if (tok == INTEGER_L)        putstr("integer_l");
  else if (tok == INTEGER_LL)       putstr("integer_ll");
  else if (tok == INTEGER_U)        putstr("integer_u");
  else if (tok == INTEGER_UL)       putstr("integer_ul");
  else if (tok == INTEGER_ULL)      putstr("integer_ull");
#endif
  else if (tok == CHARACTER)        putstr("character");
  else if (tok == STRING)           putstr("string");
  else if (tok == MACRO)            putstr("macro");
  else if (tok == MACRO_ARG)        putstr("macro argument");
  else if (tok == EOF)              putstr("end of file");
  else if (tok == '\n')             putstr("newline");
  else if (' ' < tok && tok < 127) {
#ifdef GAMBIT_MODE
    if (tok == '|') {
      putstr("bar");
    } else
#endif
    putchar(tok);
  }
  else {
    putstr("tok="); putint(tok); putstr("\n");
    fatal_error("print_tok_type: unknown token");
  }
}

#ifdef DEBUG_PARSER

void ast_to_sexp(ast obj);

void ast_list_to_sexp(ast obj) {
  while (obj != 0) {
    ast_to_sexp(car(obj));
    obj = tail(obj);
    if (obj != 0) putchar(' '); // Separate elements with a space
  }
}

void type_ast_to_sexp(ast type) {
  int op = get_op(type);
  if (op == '*') {
    putstr("(* ");
    type_ast_to_sexp(get_child_('*', type, 1));
    putstr(")");
  }
  else if (op == '[') {
    putstr("[");
    type_ast_to_sexp(get_child_('[', type, 0));
    putstr(" ");
    putint(get_child_('[', type, 1));
    putstr("]");
  }
  else if (op == '(') {
    putstr("(-> (");
    ast_list_to_sexp(get_child_opt_('(', LIST, type, 1)); // Function args
    if (get_child_('(', type, 2)) putstr(" ..."); // Varargs
    putstr(") ");
    type_ast_to_sexp(get_child_('(', type, 0));
    putstr(")");
  }

  else if (op == CHAR_KW || op == INT_KW || op == VOID_KW || op == SHORT_KW || op == SIGNED_KW || op == UNSIGNED_KW || op == LONG_KW || op == FLOAT_KW || op == DOUBLE_KW) {
    print_tok_type(get_op(type));
  }

  else if (op == ENUM_KW)
#ifdef SUPPORT_STRUCT_UNION
        || op == STRUCT_KW
        || op == UNION_KW
#endif
          ) {
    putstr("(");
    print_tok_type(get_op(type));
    putstr(" ");
    ast_to_sexp(get_child(type, 0)); // Struct/union name
    putstr(" ");
    ast_list_to_sexp(get_child(type, 2)); // Struct/union members
    putstr(")");
  }
  else {
    putstr("<Unknown type ");
    putint(get_op(type));
    putstr(">");
    exit(1);
  }
}

void ast_to_sexp(ast obj) {
  int i = 0;
  int op = get_op(obj);

  if (obj == 0) {
    putstr("#f");
    return;
  }

  if (op == IDENTIFIER) {
    putstr(symbol_buf(get_val_(IDENTIFIER, obj)));
  }
  else if (op == STRING) {
    putchar('"');
    print_tok_string(get_val_(STRING, obj));
    putchar('"');
  }
  else if (op == INTEGER
#ifdef PARSE_NUMERIC_LITERAL_WITH_BASE
    || op == INTEGER_HEX || op == INTEGER_OCT
#endif
    ) {
    putint(-get_val(obj));
  }

  else if (op == CHARACTER) {
    // Removed so gambit scheme can read the output
    // If printable ASCII: print as character, otherwise print as octal
    // if (get_val_(CHARACTER, obj) >= 32 && get_val_(CHARACTER, obj) < 127) {
    //   putchar('\'');
    //   print_string_char(get_val_(CHARACTER, obj));
    //   putchar('\'');
    // }
    putstr("(char ");
    putint(get_val_(CHARACTER, obj));
    putchar(')');
  }
  else if (op == DECLS) {
    // For clarity, we print the declarations without a parent `DECLS` node
    ast_list_to_sexp(get_child_opt_(DECLS, LIST, obj, 0));
  }

#ifdef SUPPORT_TYPE_SPECIFIERS
  else if (op == TYPEDEF_KW) {
    putstr("(typedef ");
    ast_list_to_sexp(get_child_opt_(TYPEDEF_KW, LIST, obj, 0));
    putstr(")");
  }
#endif

  else if (op == ENUM_KW
#ifdef SUPPORT_STRUCT_UNION
    || op == STRUCT_KW
    || op == UNION_KW
#endif
  ) {
    type_ast_to_sexp(obj);
  }

  else if (op == DECL) {
    // Nodes of type DECL are a bit special because they contain a type, and types have their own structure
    putstr("(decl ");
    ast_to_sexp(get_child_opt_(DECL, IDENTIFIER, obj, 0));
    putchar(' ');
    type_ast_to_sexp(get_child_(DECL, obj, 1));
    if (get_child_(DECL, obj, 2)) { // Initializer, if present
      putchar(' ');
      ast_to_sexp(get_child_(DECL, obj, 2));
    }
    putstr(")");
  }

  else if (op == FUN_DECL) {
    putstr("(define-fun ");
    putstr(symbol_buf(get_val_(IDENTIFIER, get_child__(DECL, IDENTIFIER, get_child__(FUN_DECL, DECL, obj, 0), 0))));
    putchar(' ');
    type_ast_to_sexp(get_child_(DECL, get_child__(FUN_DECL, DECL, obj, 0), 1)); // Get type out of decl
    putchar(' ');
    ast_to_sexp(get_child_(FUN_DECL, obj, 1)); // Body
    putstr(")");
  }
  else if (op == CAST) {
    putstr("(cast ");
    type_ast_to_sexp(get_child_(DECL, get_child__(CAST, DECL, obj, 0), 1)); // Get type out of decl
    putstr(" ");
    ast_to_sexp(get_child_(CAST, obj, 1));
    putstr(")");
  }

#ifdef SUPPORT_SIZEOF
  else if (op == SIZEOF_KW) {
    putstr("(sizeof ");
    if (get_op(get_child_(SIZEOF_KW, obj, 0)) == DECL) {
      type_ast_to_sexp(get_child_(DECL, get_child_(SIZEOF_KW, obj, 0), 1));
    } else {
      ast_to_sexp(get_child_(SIZEOF_KW, obj, 0));
    }
    putstr(")");
  }
#endif

  else if (op == '[') {
    putstr("(array_at ");
    ast_to_sexp(get_child_('[', obj, 0));
    putstr(" ");
    ast_to_sexp(get_child_('[', obj, 1));
    putstr(")");
  }

  else if (op == '(') { // Function calls, we print the function and its arguments
    putstr("(");
    ast_to_sexp(get_child_('(', obj, 0));
    if (get_child_('(', obj, 1) != 0) {
      putstr(" ");
      ast_to_sexp(get_child_('(', obj, 1));
    }
    putstr(")");
  }

  else if (op == LIST) {
    putstr("(list ");
    ast_list_to_sexp(obj);
    putstr(")");
  }

  else if (op == '{') {
    while (obj != 0) {
      ast_to_sexp(get_child_('{', obj, 0));
      obj = get_child_opt_('{', '{', obj, 1);
      if (obj != 0) putchar(' ');
    }
  }
  else {
    putchar('(');
    print_tok_type(get_op(obj));
    putchar(' ');
    while (i < get_nb_children(obj)) {
      ast_to_sexp(get_child(obj, i));
      if (get_child(obj, i) != 0 && i < get_nb_children(obj) - 1) putchar(' ');
      ++i;
    }
    putchar(')');
  }
}

#endif

#if DEBUG_CPP

void print_tokens(int tokens) {
  while (tokens != 0) {
    print_tok(car(car(tokens)), cdr(car(tokens)));
    tokens = cdr(tokens);
  }
}

void print_macro_args(int args) {
  if (args != 0) {
    print_macro_args(cdr(args));
    print_tokens(car(args));
    if (cdr(args) != 0) putchar(',');
  }
}

void print_macro_ctx(int ix, int ident, int tokens, int args) {
  if (ident == 0) {
    putstr("# ");
    putint(ix);
    putstr(": <unnamed>");
  } else {
    putstr("# ");
    putint(ix);
    putstr(": ");
    putstr(symbol_buf(ident));
  }
  if (args) {
    putchar('(');
    print_macro_args(args);
    putchar(')');
  }
  if (tokens != 0) {
    putstr(" -> ");
    print_tokens(tokens);
  }
}

void print_macro_stack() {
  int i = 0;
  putstr("\n######### macro_stack: #########\n");
  while (3 * i < macro_stack_ix) {
    print_macro_ctx(i, macro_stack[i * 3 + 2], macro_stack[i * 3], macro_stack[i * 3 + 1]);
    putchar('\n');
    ++i;
  }
  print_macro_ctx(i, macro_ident, macro_tok_lst, macro_args);
  putstr("\n################################\n");
}

#endif // DEBUG_CPP
