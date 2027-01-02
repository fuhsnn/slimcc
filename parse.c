#include "slimcc.h"

typedef struct {
  Obj *var;
  Type *type_def;
  EnumVal *enum_val;
} VarScope;

typedef enum {
  PCD_MUL,
  PCD_ADD,
  PCD_SHFT,
  PCD_CMP,
  PCD_EQ,
  PCD_BITAND,
  PCD_XOR,
  PCD_BITOR,
  PCD_LOGAND,
  PCD_LOGOR,
} Preced;

typedef enum {
  SC_NONE = 0,
  SC_AUTO = 1,
  SC_CONSTEXPR = 1 << 1,
  SC_EXTERN = 1 << 2,
  SC_REGISTER = 1 << 3,
  SC_STATIC = 1 << 4,
  SC_THREAD = 1 << 5,
  SC_TYPEDEF = 1 << 6,
  SC_ALL = (1 << 7) - 1,
  SC_INLINE = 1 << 7,
} StorageClass;

typedef struct {
  Node *typeof_vm_expr;
  StorageClass strg : 16;
  bool is_weak;
  bool is_packed;
  bool is_common;
  bool is_nocommon;
  bool is_gnu_inline;
  bool is_always_inline;
  bool is_naked;
  bool is_noreturn;
  bool is_returns_twice;
  bool is_used;
  bool is_ctor;
  bool is_dtor;
  uint16_t ctor_prior;
  uint16_t dtor_prior;
  Obj *cleanup_fn;
  char *alias;
  char *section;
  char *visibility;
  int align;
} VarAttr;

typedef struct Initializer Initializer;
struct Initializer {
  Type *ty;

  enum {
    INIT_NONE = 0,
    INIT_FLEX,
    INIT_FLEX_NESTED,
    INIT_COPY,
    INIT_LIST,
    INIT_OVERLAP,
    INIT_STR_ARRAY,
    INIT_EXPR,
    INIT_TOK,
    INIT_NUM_SEQ
  } kind;

  bool is_root;
  bool has_brace;
  bool has_copy;

  ANON_UNION_START
  Token *tok;
  Node *expr;

  struct {
    Initializer *data;
    int32_t cnt;
    int32_t union_idx;
  } list;

  struct {
    Initializer *expr;
    Initializer *list;
  } ovl;

  struct {
    Obj *var;
    Initializer *init;
  } cpy;

  struct {
    Token *start;
    int32_t len;
  } numseq;
  ANON_UNION_END
};

// For local variable initializer.
typedef struct InitDesg InitDesg;
struct InitDesg {
  InitDesg *parent;
  int idx;
  Member *member;
  Obj *var;
};

typedef struct {
  Initializer *init;
  Obj *var;
  Token *end;
  int lvl;
  int init_lvl;
} DesgContext;

struct LocalLabel {
  LocalLabel *next;
  Token *name;
  Node *label;
};

typedef enum {
  EV_CONST,     // constant expression
  EV_LABEL,     // relocation label
  EV_AGGREGATE, // struct/union/array
} EvalKind;

typedef enum {
  EV_ARRAY = 1,
  EV_VOLATILE = 1 << 1,
  EV_ATOMIC = 1 << 2,
  EV_CONSTEXPR = 1 << 3,
} EvalVarSpec;

typedef struct {
  EvalKind kind;
  Node *label;
  Obj *var;
  int deref_cnt;
  EvalVarSpec vspec;
} EvalContext;

typedef struct JumpContext JumpContext;
struct JumpContext {
  JumpContext *next;
  DeferStmt *dfr_lvl;
  Token *dfr_ctx;
  Token *labels;
  Node *node;
} *jump_ctx;

struct {
  int32_t *data;
  int32_t capacity;
  int32_t cnt;
} pack_stk;

typedef struct FuncContext FuncContext;
struct FuncContext {
  Obj *fn;
  Obj *fnname;
  Node *gotos;
  Node *labels;
  DeferStmt *defr;
  bool use_vla;
  bool dont_dealloc_vla;
  Token *defr_ctx;
  Obj *str_cache;
};

typedef enum {
  EVCTX_SINIT = 0,
  EVCTX_CONST,
  EVCTX_LOCAL,
} EvalScope;

typedef enum {
  ESM_NONE = 0,
  ESM_ICE,
  ESM_EXT,
} EvalStrictMode;

static Obj *globals = &(Obj){0};
static Scope *scope = &(Scope){0};
static HashMap symbols;
static FuncContext *fnctx;
static bool *eval_recover;

static EvalStrictMode eval_strict;
static EvalStrictMode eval_strictmode;

static EvalScope eval_scope;
static bool init_is_overlap;

static bool is_type_kw(TokenKind kind);
static bool is_typename(Token *tok);
static bool comma_list(Token **rest, Token **tok_rest, TokenKind end, bool skip_comma);
static bool braced_list(Token **rest, Token **tok_rest, bool skip_comma);
static Token *skip_bracket(Token *tok);
static Type *typename(Token **rest, Token *tok);
static Type *typename2(Token **rest, Token *tok, VarAttr *attr);
static Type *enum_specifier(Token **rest, Token *tok);
static Type *typeof_specifier(Token **rest, Token *tok, VarAttr *attr);
static Type *declarator(Token **rest, Token *tok, Type *ty, Token **name_tok);
static Type *declarator2(Token **rest, Token *tok, Type *ty, Token **name_tok);
static void declarator3(Type *basety, Type *ty, bool let_star, bool is_fndef);
static QualMask pointer_qualifiers(Token **rest, Token *tok);
static void list_initializer(Token **rest, Token *tok, Initializer *init, int i);
static void initializer2(Token **rest, Token *tok, Initializer *init);
static void initializer3(Token **rest, Token *tok, Initializer *init, Node *expr);
static Node *lvar_initializer(Token **rest, Token *tok, Obj *var, bool try_promote);
static void gvar_initializer(Token **rest, Token *tok, Obj *var);
static void gvar_initializer2(Initializer *init, Obj *var);
static void constexpr_initializer(Token **rest, Token *tok, Obj *init_var, Obj *var);
static Node *constexpr_lvar_init(Obj *init_var, Obj *var, Token *tok);
static Node *compound_stmt(Token **rest, Token *tok, NodeKind kind);
static Node *stmt(Token **rest, Token *tok, Token *label_list);
static Node *expr_stmt(Token **rest, Token *tok);
static Node *expression(Token **rest, Token *tok);
static int64_t align_expr(Token **rest, Token *tok);
static int64_t eval(Node *node);
static int64_t eval2(Node *node, EvalContext *ctx);
static Obj *eval_var(Node *node, int64_t *ofs, bool let_volatile);
static bool is_static_const_var(Obj *var);
static Node *assign(Token **rest, Token *tok);
static int64_t eval_fp_int_cast(Node *node);
static BitBuf *eval_fp_bitint_cast(Node *node);
static long_double_t eval_double(Node *node);
static long_double_t eval_double2(Node *node);
static bool eval_double_cmp(Node *node);
static BitBuf *eval_bitint(Node *node);
static void clean_bitint(BitBuf *val, Type *ty);
static bool is_const_expr_strict(Node *node, int64_t *val);
static bool is_const_bitint_strict(Node *node, BitBuf **result);
static Node *conditional(Token **rest, Token *tok);
static bool addsub_overload(Node **lhs, Node **rhs);
static Node *new_add(Node *lhs, Node *rhs, Token *tok);
static Node *new_sub(Node *lhs, Node *rhs, Token *tok);
static Node *binary(Token **rest, Token *tok, Preced stop);
static Member *get_struct_member(Type *ty, Token *tok);
static Type *struct_union_decl(Token **rest, Token *tok, TypeKind kind);
static Type *struct_decl(Type *ty, int alt_align, int pack_align);
static Type *union_decl(Type *ty, int alt_align, int pack_align);
static Node *postfix(Node *node, Token **rest, Token *tok);
static Node *funcall(Token **rest, Token *tok, Node *node);
static Node *unary(Token **rest, Token *tok);
static Node *primary(Token **rest, Token *tok);
static Node *compound_literal(Token **rest, Token *tok);
static Node *parse_typedef(Token **rest, Token *tok, Type *basety, VarAttr *attr);
static Obj *func_prototype_implicit(Token *name);
static Obj *func_prototype(Token *tok, Token *name, Type *ty, VarAttr *attr, bool is_def);
static void global_declaration(Token **rest, Token *tok, Type *basety, VarAttr *attr);
static Node *calc_vla(Type *ty, Token *tok);
static Node *calc_vla2(Type *ty, Token *tok, VarAttr *attr);
static int64_t const_expr2(Token **rest, Token *tok, Type **ty);
static bool is_const_bitint(Node *node, BitBuf **result);
static bool int_or_trunc_bitint(Node **node, bool chk_narrow);
static Node *resolve_local_gotos(void);
static void push_goto(Node *node);

static void enter_scope(void) {
  Scope *sc = arena_calloc(&ast_arena, sizeof(Scope));
  sc->parent = scope;
  sc->sibling_next = scope->children;
  scope = scope->children = sc;
}

static void enter_isolated_scope(void) {
  Scope *sc = arena_calloc(&ast_arena, sizeof(Scope));
  sc->parent = scope;
  scope = sc;
}

static void enter_fn_scope(Type *fn_ty) {
  enter_isolated_scope();
  scope->is_fn_base = true;
  fn_ty->scopes = scope;
}

static void enter_tmp_scope(void) {
  enter_scope();
  scope->is_temporary = true;
}

static bool leave_scope(void) {
  if (fnctx) {
    free(scope->vars.buckets);
    free(scope->tags.buckets);
  }
  bool has_label = scope->has_label;
  bool has_alloca = scope->has_alloca;
  scope = scope->parent;
  scope->has_label |= has_label;
  scope->has_alloca |= has_alloca;
  return !has_label;
}

static DeferStmt *enter_stmt_scope(void) {
  enter_scope();
  scope->is_stmt = true;
  return fnctx->defr;
}

static Node *leave_stmt_scope(DeferStmt *defr, Node *stmt_node) {
  bool no_label = leave_scope();

  if (stmt_node->kind == ND_RETURN || stmt_node->kind == ND_GOTO)
    fnctx->defr = defr;

  if (defr == fnctx->defr && !stmt_node->next) {
    stmt_node->no_label = no_label;
    return stmt_node;
  }
  Node *blk = new_node(ND_BLOCK, stmt_node->tok);
  blk->dfr_from = fnctx->defr;
  blk->dfr_dest = fnctx->defr = defr;
  blk->blk.body = stmt_node;
  blk->no_label = no_label;
  return blk;
}

static Scope *base_scope(void) {
  Scope *sc = scope;
  while (sc->parent && !sc->is_fn_base)
    sc = sc->parent;
  if (!sc->is_fn_base)
    internal_error();
  return sc;
}

static Scope *decl_scope(void) {
  Scope *sc = scope;
  while (sc->is_temporary || (sc->is_stmt && opt_std < STD_C99))
    sc = sc->parent;
  return sc;
}

static VarScope *find_var(Token *tok) {
  for (Scope *sc = scope; sc; sc = sc->parent) {
    VarScope *sc2 = hashmap_get2(&sc->vars, tok->loc, tok->len);
    if (sc2)
      return sc2;
  }
  return NULL;
}

static Type *find_tag(Token *tok) {
  for (Scope *sc = scope; sc; sc = sc->parent) {
    Type *ty = hashmap_get2(&sc->tags, tok->loc, tok->len);
    if (ty)
      return ty;
  }
  return NULL;
}

static Type *find_tag_in_scope(Token *tok) {
  return hashmap_get2(&decl_scope()->tags, tok->loc, tok->len);
}

static void push_tag_scope(Token *tag, Type *ty) {
  tag->is_live = true;
  ty->tag = tag;
  hashmap_put2(&decl_scope()->tags, tag->loc, tag->len, ty);
}

Obj *get_symbol_var(const char *name) {
  return hashmap_get(&symbols, name);
}

static bool less_eq(Type *ty, int64_t lhs, int64_t rhs) {
  if (ty->is_unsigned && ty->size == 8)
    return (uint64_t)lhs <= rhs;
  return lhs <= rhs;
}

static bool is_vm_ty(Type *ty) {
  do {
    if (ty->kind == TY_VLA)
      return true;
  } while (vmty_iter(&ty));

  return false;
}

bool equal_tok(Token *a, Token *b) {
  return a->len == b->len && !memcmp(a->loc, b->loc, b->len);
}

static bool equal_substr(const char *loc, size_t len, const char *op) {
  return strlen(op) == len && !memcmp(loc, op, len);
}

Node *new_node(NodeKind kind, Token *tok) {
  Node *node = arena_calloc(&ast_arena, sizeof(Node));
  node->kind = kind;
  node->tok = tok;
  return node;
}

static Node *new_binary(NodeKind kind, Node *lhs, Node *rhs, Token *tok) {
  Node *node = new_node(kind, tok);
  node->m.lhs = lhs;
  node->m.rhs = rhs;
  return node;
}

static Node *new_unary(NodeKind kind, Node *expr, Token *tok) {
  Node *node = new_node(kind, tok);
  node->m.lhs = expr;
  return node;
}

static Node *new_num(int64_t val, Token *tok) {
  Node *node = new_node(ND_NUM, tok);
  node->num.val = val;
  return node;
}

static Node *new_size_t(int64_t val, Token *tok) {
  Node *node = new_node(ND_NUM, tok);
  node->num.val = val;
  node->ty = ty_size_t;
  return node;
}

static Node *new_boolean(bool val, Token *tok) {
  Node *node = new_node(ND_NUM, tok);
  node->num.val = val;
  node->ty = ty_bool;
  return node;
}

Node *new_var_node(Obj *var, Token *tok) {
  Node *node = new_node(ND_VAR, tok);
  node->m.var = var;
  return node;
}

static Node *new_label(NodeKind kind, Token *tok) {
  Node *node = new_node(kind, tok);
  node->dfr_from = fnctx->defr;
  scope->has_label = true;
  return node;
}

static Node *new_unknown(Type *ty, Token *tok) {
  Node *node = new_node(ND_UNKNOWN, tok);
  node->ty = ty;
  return node;
}

static bool invalid_cast(Node *node, Type *to) {
  if (is_decay_ty(to))
    return true;
  if (node->ty->size < 0 && node->ty->kind != TY_ARRAY)
    return true;

  if (to->kind == TY_NULLPTR)
    return !is_null_ptr_constant(node);

  if (node->ty->kind == TY_NULLPTR) {
    switch (to->kind) {
    case TY_VOID:
    case TY_BOOL:
    case TY_PTR:  return false;
    }
    return true;
  }

  if (to->kind != TY_VOID) {
    if (node->ty->kind == TY_VOID)
      return true;
    if (node->ty->kind == TY_STRUCT || node->ty->kind == TY_UNION)
      return !is_compatible(node->ty, to);
    if (to->kind == TY_STRUCT || to->kind == TY_UNION)
      return true;
  }
  if ((node->ty->base && is_flonum(to)) || (is_flonum(node->ty) && to->base))
    return true;

  return false;
}

static bool fold_int_cast(Node *expr, Type *ty) {
  Type *ty3;
  if (is_integer(ty3 = expr->cast.op->ty)) {
    Type *ty2 = expr->ty;
    int sz = ty->size;
    int sz2 = ty2->size;
    int sz3 = ty3->size;

    if (ty3->kind == TY_BOOL)
      return true;
    if (ty2->kind == TY_BOOL)
      return false;
    if (ty->kind == TY_BOOL)
      return sz2 >= sz3;

    if (sz <= sz3)
      return sz <= sz2;
    if (sz <= sz2)
      return true;
    if (sz2 == sz3)
      return ty3->is_unsigned == ty2->is_unsigned;
    if (sz2 > sz3)
      return ty3->is_unsigned || !ty2->is_unsigned;
  }
  return false;
}

Node *new_cast(Node *expr, Type *ty) {
  add_type(expr);
  ty = unqual(ty);

  if (is_integer(ty) && is_integer(expr->ty)) {
    if (opt_optimize) {
      if (expr->kind == ND_NUM) {
        if (ty->kind == TY_BOOL)
          expr->num.val = !!expr->num.val;
        else
          expr->num.val = eval_sign_extend(ty, expr->num.val);
        expr->ty = ty;
        return expr;
      }
      if (expr->kind == ND_CAST && fold_int_cast(expr, ty)) {
        expr->ty = ty;
        return expr;
      }
    }
  } else if (invalid_cast(expr, ty)) {
    error_tok(expr->tok, "invalid cast");
  }

  Node *node = new_node(ND_CAST, expr->tok);
  node->cast.op = expr;
  node->ty = ty;
  return node;
}

static Node *cond_cast(Node *expr) {
  switch (expr->kind) {
  case ND_EQ:
  case ND_NE:
  case ND_LT:
  case ND_LE:
  case ND_GT:
  case ND_GE:
  case ND_LOGAND:
  case ND_LOGOR:
  case ND_NOT:    return expr;
  }
  ptr_convert(&expr);

  if (is_flonum(expr->ty)) {
    Node *n = new_node(ND_CAST, expr->tok);
    n->ty = ty_bool;
    n->cast.op = expr;
    n->cast.is_fpcond = true;
    return n;
  }

  return new_cast(expr, ty_bool);
}

static void free_initializers(Initializer *init) {
  if (init->kind == INIT_OVERLAP) {
    if (init->ovl.list) {
      free_initializers(init->ovl.list);
      free(init->ovl.expr);
      return;
    }
  }
  if (init->kind == INIT_LIST && init->list.cnt) {
    for (int i = 0; i < init->list.cnt; i++)
      free_initializers(&init->list.data[i]);
    free(init->list.data);
  }
}

static void set_init(Initializer *init, int kind) {
  if (init->kind == kind)
    return;
  free_initializers(init);
  init->kind = kind;
}

static void prepare_array_init(Initializer *init, Type *ty) {
  if (init->kind == INIT_LIST)
    return;

  if (init->kind == INIT_NUM_SEQ) {
    Token *t = init->numseq.start;

    init->kind = INIT_LIST;
    init->list.cnt = ty->array_len;
    init->list.data = calloc(init->list.cnt, sizeof(Initializer));

    int32_t i = 0;
    for (; braced_list(&t, &t, i); i++) {
      if (i >= init->list.cnt)
        break;
      init->list.data[i].kind = INIT_TOK;
      init->list.data[i].tok = t;
      init->list.data[i].ty = ty->base;
      t = t->next;
    }
    for (; i < init->list.cnt; i++)
      init->list.data[i].ty = ty->base;
    return;
  }

  if (init->kind == INIT_STR_ARRAY) {
    Token *tok = init->tok;

    init->kind = INIT_LIST;
    init->list.cnt = ty->array_len;
    init->list.data = calloc(init->list.cnt, sizeof(Initializer));

    int32_t len = MIN(init->ty->array_len, tok->ty->array_len);
    int32_t i = 0;
    for (; i < len; i++) {
      int64_t val;
      switch (init->ty->base->size) {
      case 1:  val = ((uint8_t *)tok->str)[i]; break;
      case 2:  val = ((uint16_t *)tok->str)[i]; break;
      case 4:  val = ((uint32_t *)tok->str)[i]; break;
      default: internal_error();
      }
      init->list.data[i].kind = INIT_EXPR;
      init->list.data[i].expr = new_num(val, tok);
      init->list.data[i].ty = ty->base;
    }
    for (; i < init->list.cnt; i++)
      init->list.data[i].ty = ty->base;
    return;
  }

  init->kind = INIT_LIST;
  if (!(init->list.cnt = ty->array_len))
    return;
  init->list.data = calloc(init->list.cnt, sizeof(Initializer));

  for (int i = 0; i < init->list.cnt; i++)
    init->list.data[i].ty = ty->base;
}

static Initializer *prepare_struct_init(Initializer *init, Type *ty) {
  if (init->kind == INIT_LIST)
    return init;

  if (init->kind == INIT_OVERLAP)
    return init->ovl.list;

  if (init->kind == INIT_EXPR) {
    Initializer expr = *init;

    init->kind = INIT_OVERLAP;
    init->ovl.expr = calloc(2, sizeof(Initializer));
    init->ovl.expr[0] = expr;

    init->ovl.list = &init->ovl.expr[1];
    init->ovl.list->ty = init->ty;
    init = init->ovl.list;
  }

  int len = 0;
  for (Member *mem = ty->members; mem_iter(&mem); mem = mem->next)
    mem->idx = len++;

  init->kind = INIT_LIST;
  if (!(init->list.cnt = len))
    return init;
  init->list.data = calloc(init->list.cnt, sizeof(Initializer));

  for (Member *mem = ty->members; mem_iter(&mem); mem = mem->next) {
    Initializer *child = &init->list.data[mem->idx];

    if (!mem->next && ty->is_flexible) {
      child->ty = mem->ty;
      child->kind = init->is_root ? INIT_FLEX : INIT_FLEX_NESTED;
      break;
    }
    child->ty = mem->ty;
  }
  return init;
}

static VarScope *push_var_scope(const char *key, int keylen, Obj *var) {
  HashEntry *ent = hashmap_get_or_insert(&decl_scope()->vars, key, keylen);
  VarScope *vsc = ent->val;
  if (vsc)
    return vsc;
  vsc = ent->val = arena_calloc(fnctx ? &ast_arena : &cc1_arena, sizeof(VarScope));
  vsc->var = var;
  return NULL;
}

static void push_var_name2(const char *key, int keylen, Token *tok, Obj *var) {
  VarScope *vsc = push_var_scope(key, keylen, var);
  if (vsc)
    error_tok(tok, "redeclaration of '%.*s'", keylen, key);
}

static void push_var_name(Token *name, Obj *var) {
  push_var_name2(name->loc, name->len, name, var);
}

static void push_gvar_name(Token *name, Obj *var) {
  VarScope *vsc = push_var_scope(name->loc, name->len, var);
  if (vsc && var != vsc->var)
    error_tok(name, "invalid redefinition of '%.*s'", name->len, name->loc);
}

static Obj *alloc_ast_var(Type *ty) {
  Obj *var = arena_calloc(&ast_arena, sizeof(Obj));
  var->ty = ty;
  return var;
}

static Obj *new_lvar2(Type *ty, Scope *sc) {
  Obj *var = alloc_ast_var(ty);
  var->kind = OBJ_LOCAL;
  var->next = sc->locals;
  sc->locals = var;
  return var;
}

Obj *new_lvar(Type *ty) {
  return new_lvar2(ty, scope);
}

static Obj *alloc_var(char *name, Type *ty) {
  Obj *var = calloc(1, sizeof(Obj));
  var->ty = ty;
  var->name = name;
  return var;
}

static Obj *new_param(char *name, Type *ty) {
  Obj *var = alloc_var(name, ty);
  var->kind = OBJ_LOCAL;
  var->next = scope->locals;
  scope->locals = var;
  return var;
}

static Obj *new_gvar(char *name, Type *ty) {
  return globals = globals->next = alloc_var(name, ty);
}

static Obj *new_static_lvar(Type *ty) {
  static int64_t id = 0;
  char *name = arena_format(&ast_arena, ".L.pv.%" PRIi64, id++);

  Obj *var = alloc_ast_var(ty);
  var->name = name;
  var->is_definition = true;
  var->is_static = true;
  var->is_static_lvar = true;
  var->next = fnctx->fn->static_lvars;
  fnctx->fn->static_lvars = var;
  return var;
}

static Obj *new_anon_gvar(Type *ty) {
  if (fnctx)
    return new_static_lvar(ty);

  static int64_t id = 0;
  char *name = arena_format(&cc1_arena, ".L.gv.%" PRIi64, id++);

  Obj *var = new_gvar(name, ty);
  var->is_definition = true;
  var->is_static = true;
  return var;
}

static DeferStmt *new_defr(DeferKind kind) {
  DeferStmt *defr = arena_calloc(&ast_arena, sizeof(DeferStmt));
  defr->kind = kind;
  if (fnctx->defr) {
    defr->vla = fnctx->defr->vla;
    defr->next = fnctx->defr;
  }
  fnctx->defr = defr;
  return defr;
}

static char *get_ident(Arena *arena, Token *tok) {
  if (tok->kind != TK_IDENT)
    error_tok(tok, "expected an identifier");
  return arena_copy_string(arena, tok->loc, tok->len);
}

static Type *find_typedef(Token *tok) {
  if (tok->kind == TK_IDENT) {
    VarScope *sc = find_var(tok);
    if (sc)
      return sc->type_def;
  }
  return NULL;
}

Token *ident_tok(Token **rest, Token *tok) {
  if (tok->kind != TK_IDENT)
    error_tok(tok, "expected an identifier");
  *rest = tok->next;
  return tok;
}

static Token *str_tok(Token **rest, Token *tok) {
  if (tok->kind != TK_STR)
    error_tok(tok, "expected string literal");
  *rest = tok->next;
  return tok;
}

static void assembler_name(Token **rest, Token *tok, Obj *var) {
  if (tok->kind == TK_asm) {
    char *str = str_tok(&tok, skip_tk(tok->next, TK_LPAREN))->str;
    *rest = skip_tk(tok, TK_RPAREN);
    if (var->asm_name && strcmp(var->asm_name, str))
      error_tok(tok, "conflict of asm name");
    var->asm_name = str;
  }
}

static void chain_expr(Node **lhs, Node *rhs) {
  if (rhs)
    *lhs = !*lhs ? rhs : new_binary(ND_CHAIN, *lhs, rhs, rhs->tok);
}

static bool comma_list(Token **rest, Token **tok_rest, TokenKind end, bool skip_comma) {
  Token *tok = *tok_rest;
  if (consume_tk(rest, tok, end))
    return false;
  if (skip_comma)
    *tok_rest = skip_tk(tok, TK_COMMA);
  return true;
}

static bool braced_list(Token **rest, Token **tok_rest, bool skip_comma) {
  Token *tok = *tok_rest;
  if (consume_tk(rest, tok, TK_RCURLY))
    return false;

  if (skip_comma) {
    tok = skip_tk(tok, TK_COMMA);

    if (consume_tk(rest, tok, TK_RCURLY))
      return false;

    *tok_rest = tok;
  }
  return true;
}

static void pragma_pack_push(void) {
  bool init = !pack_stk.cnt;

  if (pack_stk.cnt == pack_stk.capacity)
    GrowArr(pack_stk.data, &pack_stk.capacity);

  int idx = pack_stk.cnt++;
  pack_stk.data[idx] = idx ? pack_stk.data[idx - 1] : 0;

  if (init)
    pragma_pack_push();
}

static void pragma_pack_pop(Token *tok) {
  if (pack_stk.cnt <= 1) {
    warn_tok(tok, "#pragma pack() stack empty");
    return;
  }
  pack_stk.cnt--;
}

static void pragma_pack_set(int val) {
  if (!pack_stk.cnt) {
    pragma_pack_push();
    pack_stk.cnt = 1;
  }
  pack_stk.data[pack_stk.cnt - 1] = val;
}

static void pragma_pack(Token **rest, Token *tok) {
  if (consume(rest, tok, "pack")) {
    tok = tok->attr_next;
    tok = skip_tk(tok, TK_LPAREN);
    if (equal(tok, "pop")) {
      pragma_pack_pop(tok);
      skip_tk(tok->next, TK_RPAREN);
      return;
    }
    if (equal(tok, "push")) {
      pragma_pack_push();
      if (consume_tk(&tok, tok->next, TK_RPAREN))
        return;

      tok = skip_tk(tok->next, TK_COMMA);
    }
    pragma_pack_set(tok->kind == TK_RPAREN ? 0 : align_expr(&tok, tok));
    skip_tk(tok, TK_RPAREN);
    return;
  }
  internal_error();
}

static bool get_attr_val(Token *tok, int64_t *val) {
  if (tok->kind == TK_LPAREN) {
    *val = const_expr(&tok, tok);
    return true;
  }
  return false;
}

static void attr_aligned(Token *loc, TokenKind kind, int *align) {
  for (Token *tok = loc->attr_next; tok; tok = tok->attr_next) {
    if (tok->kind != kind)
      continue;
    if (equal_ext(tok, "aligned")) {
      Token *tok2;
      if (consume_tk(&tok2, tok->next, TK_LPAREN)) {
        int align2 = align_expr(&tok2, tok2);
        *align = MAX(*align, align2);
        continue;
      }
      *align = MAX(*align, 16);
    }
  }
}

static void attr_cleanup(Token *loc, TokenKind kind, Obj **fn) {
  if (*fn)
    return;
  for (Token *tok = loc->attr_next; tok; tok = tok->attr_next) {
    if (tok->kind != kind)
      continue;
    if (equal_ext(tok, "cleanup")) {
      VarScope *sc = find_var(skip_tk(tok->next, TK_LPAREN));
      if (!(sc && sc->var && sc->var->ty->kind == TY_FUNC))
        error_tok(tok, "cleanup function not found");
      *fn = sc->var;
      return;
    }
  }
}

static void apply_cdtor_attr(const char *attr_name, Token *tok, bool *is_cdtor,
                             uint16_t *priority, uint16_t pri, bool apply) {
  if (apply) {
    if (*is_cdtor && *priority != pri)
      error_tok(tok, "%s priority conflict", attr_name);
    *is_cdtor = true;
    *priority = pri;
  }
}

static void cdtor_attr(Token *loc, TokenKind kind, const char *name, bool *is_cdtor,
                       uint16_t *priority) {
  for (Token *tok = loc->attr_next; tok; tok = tok->attr_next) {
    if (tok->kind != kind)
      continue;
    if (equal_ext(tok, name)) {
      uint16_t pri = 0;
      int64_t val;
      if (get_attr_val(tok->next, &val))
        pri = MIN(val, 65535L) + 1;
      apply_cdtor_attr(name, tok, is_cdtor, priority, pri, true);
    }
  }
}

static void bool_attr(Token *loc, TokenKind kind, const char *name, bool *b) {
  for (Token *tok = loc->attr_next; tok; tok = tok->attr_next) {
    if (tok->kind == kind && equal_ext(tok, name)) {
      *b = true;
      return;
    }
  }
}

static void apply_str_attr(const char *attr_name, Token *tok, char **var_str,
                           char *attr_str) {
  if (!*var_str) {
    *var_str = attr_str;
    return;
  }
  if (attr_str && strcmp(*var_str, attr_str))
    error_tok(tok, "conflict of attribute \'%s\'", attr_name);
}

static void str_attr(Token *loc, TokenKind kind, const char *name, char **str) {
  for (Token *tok = loc->attr_next; tok; tok = tok->attr_next) {
    if (tok->kind == kind && equal_ext(tok, name)) {
      Token *t;
      apply_str_attr(name, tok, str, str_tok(&t, skip_tk(tok->next, TK_LPAREN))->str);
      skip_tk(t, TK_RPAREN);
      return;
    }
  }
}

static void tyspec_attr(Token *tok, VarAttr *attr, TokenKind kind) {
  attr_aligned(tok, kind, &attr->align);
  attr_cleanup(tok, kind, &attr->cleanup_fn);
  bool_attr(tok, kind, "weak", &attr->is_weak);
  bool_attr(tok, kind, "packed", &attr->is_packed);
  bool_attr(tok, kind, "common", &attr->is_common);
  bool_attr(tok, kind, "nocommon", &attr->is_nocommon);
  bool_attr(tok, kind, "gnu_inline", &attr->is_gnu_inline);
  bool_attr(tok, kind, "always_inline", &attr->is_always_inline);
  bool_attr(tok, kind, "naked", &attr->is_naked);
  bool_attr(tok, kind, "noreturn", &attr->is_noreturn);
  bool_attr(tok, kind, "_Noreturn", &attr->is_noreturn);
  bool_attr(tok, kind, "returns_twice", &attr->is_returns_twice);
  bool_attr(tok, kind, "used", &attr->is_used);
  cdtor_attr(tok, kind, "constructor", &attr->is_ctor, &attr->ctor_prior);
  cdtor_attr(tok, kind, "destructor", &attr->is_dtor, &attr->dtor_prior);
  str_attr(tok, kind, "alias", &attr->alias);
  str_attr(tok, kind, "section", &attr->section);
  str_attr(tok, kind, "visibility", &attr->visibility);
}

#define DeclAttr(Fn, ...)                    \
  do {                                       \
    if (name) {                              \
      Fn(name, TK_ATTR, __VA_ARGS__);        \
      Fn(name->next, TK_BATTR, __VA_ARGS__); \
    }                                        \
    Fn(tok, TK_ATTR, __VA_ARGS__);           \
  } while (0)

static void symbol_attr(Token *name, Token *tok, VarAttr *attr, Obj *var) {
  if (var->asm_name && (attr->strg & SC_REGISTER))
    error_tok(tok, "global register variables not supported");

  apply_str_attr("alias", name, &var->alias_name, attr->alias);
  DeclAttr(str_attr, "alias", &var->alias_name);

  apply_str_attr("section", name, &var->section_name, attr->section);
  DeclAttr(str_attr, "section", &var->section_name);

  apply_str_attr("visibility", name, &var->visibility, attr->visibility);
  DeclAttr(str_attr, "visibility", &var->visibility);

  var->is_used |= attr->is_used;
  DeclAttr(bool_attr, "used", &var->is_used);

  var->is_weak |= attr->is_weak;
  DeclAttr(bool_attr, "weak", &var->is_weak);

  if (var->is_weak && var->is_static)
    error_tok(name, "weak declaration cannot be `static`");

  var->is_common |= attr->is_common;
  DeclAttr(bool_attr, "common", &var->is_common);

  var->is_nocommon |= attr->is_nocommon;
  DeclAttr(bool_attr, "nocommon", &var->is_nocommon);

  if (var->is_common && var->is_nocommon)
    error_tok(name, "conflict of attribute common/nocommon");
}

static void func_attr(Token *name, Token *tok, VarAttr *attr, Obj *fn) {
  apply_cdtor_attr("constructor", name, &fn->is_ctor, &fn->ctor_prior, attr->ctor_prior,
                   attr->is_ctor);
  DeclAttr(cdtor_attr, "constructor", &fn->is_ctor, &fn->ctor_prior);

  apply_cdtor_attr("destructor", name, &fn->is_dtor, &fn->dtor_prior, attr->dtor_prior,
                   attr->is_dtor);
  DeclAttr(cdtor_attr, "destructor", &fn->is_dtor, &fn->dtor_prior);

  if (fn->is_ctor || fn->is_dtor)
    fn->is_used = true;

  fn->is_naked |= attr->is_naked;
  DeclAttr(bool_attr, "naked", &fn->is_naked);

  fn->is_noreturn |= attr->is_noreturn;
  DeclAttr(bool_attr, "noreturn", &fn->is_noreturn);
  DeclAttr(bool_attr, "_Noreturn", &fn->is_noreturn);

  fn->returns_twice |= attr->is_returns_twice;
  DeclAttr(bool_attr, "returns_twice", &fn->returns_twice);

  fn->is_always_inline |= attr->is_always_inline;
  DeclAttr(bool_attr, "always_inline", &fn->is_always_inline);
}

static void mem_attr(Token *name, Token *tok, VarAttr *attr, Member *mem) {
  mem->is_packed |= attr->is_packed;
  DeclAttr(bool_attr, "packed", &mem->is_packed);
}

static void aligned_attr(Token *name, Token *tok, VarAttr *attr, int *align) {
  DeclAttr(attr_aligned, align);
  *align = MAX(*align, attr->align);
}

static void cleanup_attr(Token *name, Token *tok, VarAttr *attr, Obj *var) {
  Obj *fn = attr->cleanup_fn;
  DeclAttr(attr_cleanup, &fn);

  if (fn) {
    Node *n = new_node(ND_FUNCALL, tok);
    n->call.expr = new_var_node(fn, tok);
    n->call.expr->ty = fn->ty;
    n->ty = ty_void;

    Node *arg = new_unary(ND_ADDR, new_var_node(var, tok), tok);
    add_type(arg);

    n->call.args = alloc_ast_var(arg->ty);
    n->call.args->arg_expr = arg;
    prepare_funcall(n, scope);

    DeferStmt *defr2 = new_defr(DF_CLEANUP_FN);
    defr2->cleanup_fn = n;
  }
}

static void chk_vardecl(Type *ty, Token *name, Token *tok) {
  if (!name)
    error_tok(tok, "variable name omitted");
  if (ty->kind == TY_VOID)
    error_tok(tok, "variable declared void");
}

static void chk_inline(VarAttr *attr, Token *tok) {
  if (attr->strg & SC_INLINE)
    error_tok(tok, "only function declarations can be 'inline'");
}

static void chk_local_tls(VarAttr *attr, Token *tok) {
  if (attr->strg & SC_THREAD)
    error_tok(tok, "thread local cannot be local");
}

static bool chk_storage_class(StorageClass msk, StorageClass allow) {
  if (msk == SC_NONE)
    return false;
  if (msk & ~allow)
    return true;
  if (msk & SC_AUTO)
    return msk & SC_TYPEDEF;
  if (msk & SC_CONSTEXPR)
    return msk & ~(SC_CONSTEXPR | SC_AUTO | SC_REGISTER | SC_STATIC);
  if (msk & SC_THREAD)
    return msk & ~(SC_THREAD | SC_STATIC | SC_EXTERN);
  return 1 < Pop64(msk & (SC_EXTERN | SC_REGISTER | SC_STATIC | SC_TYPEDEF));
}

static Type *declspec(Token **rest, Token *tok, VarAttr *attr, StorageClass ctx) {
  enum {
    VOID = 1 << 0,
    BOOL = 1 << 2,
    CHAR = 1 << 4,
    SHORT = 1 << 6,
    INT = 1 << 8,
    LONG = 1 << 10,
    FLOAT = 1 << 12,
    DOUBLE = 1 << 14,
    SIGNED = 1 << 16,
    UNSIGNED = 1 << 18,
    OTHER = 1 << 20,
    BITINT = 1 << 21,
  };

  Type *ty = NULL;
  int32_t counter = 0;
  QualMask qual = 0;

  if (tok->attr_next)
    tyspec_attr(tok, attr, TK_BATTR);

  for (;;) {
    if (tok->attr_next)
      tyspec_attr(tok, attr, TK_ATTR);

    TokenKind tk_kind = tok->kind;
    if (!is_type_kw(tk_kind)) {
      if (!ty && (ty = find_typedef(tok))) {
        tok = tok->next;
        counter |= OTHER;
        continue;
      }
      break;
    }
    tok = tok->next;

    switch (tk_kind) {
    case TK_auto:         attr->strg |= SC_AUTO; continue;
    case TK_extern:       attr->strg |= SC_EXTERN; continue;
    case TK_register:     attr->strg |= SC_REGISTER; continue;
    case TK_static:       attr->strg |= SC_STATIC; continue;
    case TK_typedef:      attr->strg |= SC_TYPEDEF; continue;
    case TK_thread_local: attr->strg |= SC_THREAD; continue;
    case TK_inline:       attr->strg |= SC_INLINE; continue;
    case TK_constexpr:    attr->strg |= SC_CONSTEXPR; continue;
    case TK_Noreturn:     attr->is_noreturn = true; continue;
    case TK_alignas: {
      tok = skip_tk(tok, TK_LPAREN);
      int align;
      if (is_typename(tok)) {
        VarAttr attr2 = {0};
        Type *ty2 = typename2(&tok, tok, &attr2);
        align = attr2.align ? attr2.align : ty2->align;
      } else {
        align = align_expr(&tok, tok);
      }
      attr->align = MAX(attr->align, align);
      tok = skip_tk(tok, TK_RPAREN);
      continue;
    }
    }

    switch (tk_kind) {
    case TK_const:    qual |= Q_CONST; continue;
    case TK_restrict: qual |= Q_RESTRICT; continue;
    case TK_volatile: qual |= Q_VOLATILE; continue;
    case TK_Atomic:
      qual |= Q_ATOMIC;
      if (consume_tk(&tok, tok, TK_LPAREN)) {
        if (ty)
          error_tok(tok, "invalid type");
        ty = typename(&tok, tok);
        tok = skip_tk(tok, TK_RPAREN);
        counter |= OTHER;
      }
      continue;
    }

    if (!ty) {
      switch (tk_kind) {
      case TK_struct:        ty = struct_union_decl(&tok, tok, TY_STRUCT); break;
      case TK_union:         ty = struct_union_decl(&tok, tok, TY_UNION); break;
      case TK_enum:          ty = enum_specifier(&tok, tok); break;
      case TK_typeof:        ty = typeof_specifier(&tok, tok, attr); break;
      case TK_typeof_unqual: ty = tyof_unqual(typeof_specifier(&tok, tok, attr)); break;
      case TK_auto_type:     ty = new_type(TY_AUTO, -1, 0); break;
      }
      if (ty) {
        counter |= OTHER;
        continue;
      }
    }

    switch (tk_kind) {
    case TK_void:     counter += VOID; break;
    case TK_bool:     counter += BOOL; break;
    case TK_char:     counter += CHAR; break;
    case TK_short:    counter += SHORT; break;
    case TK_int:      counter += INT; break;
    case TK_long:     counter += LONG; break;
    case TK_float:    counter += FLOAT; break;
    case TK_double:   counter += DOUBLE; break;
    case TK_signed:   counter += SIGNED; break;
    case TK_unsigned: counter += UNSIGNED; break;
    case TK_BitInt:
      counter += BITINT;
      ty = new_bitint(const_expr(&tok, skip_tk(tok, TK_LPAREN)), tok);
      tok = skip_tk(tok, TK_RPAREN);
      break;
    default: error_tok(tok, "invalid type");
    }

    switch (counter) {
    case VOID:                         ty = ty_void; break;
    case BOOL:                         ty = ty_bool; break;
    case CHAR:                         ty = ty_pchar; break;
    case SIGNED + CHAR:                ty = ty_char; break;
    case UNSIGNED + CHAR:              ty = ty_uchar; break;
    case SHORT:
    case SHORT + INT:
    case SIGNED + SHORT:
    case SIGNED + SHORT + INT:         ty = ty_short; break;
    case UNSIGNED + SHORT:
    case UNSIGNED + SHORT + INT:       ty = ty_ushort; break;
    case INT:
    case SIGNED:
    case SIGNED + INT:                 ty = ty_int; break;
    case UNSIGNED:
    case UNSIGNED + INT:               ty = ty_uint; break;
    case LONG:
    case LONG + INT:
    case SIGNED + LONG:
    case SIGNED + LONG + INT:          ty = ty_long; break;
    case LONG + LONG:
    case LONG + LONG + INT:
    case SIGNED + LONG + LONG:
    case SIGNED + LONG + LONG + INT:   ty = ty_llong; break;
    case UNSIGNED + LONG:
    case UNSIGNED + LONG + INT:        ty = ty_ulong; break;
    case UNSIGNED + LONG + LONG:
    case UNSIGNED + LONG + LONG + INT: ty = ty_ullong; break;
    case FLOAT:                        ty = ty_float; break;
    case DOUBLE:                       ty = ty_double; break;
    case LONG + DOUBLE:                ty = ty_ldouble; break;
    case BITINT:
    case BITINT + SIGNED:              break;
    case BITINT + UNSIGNED:            ty->is_unsigned = true; break;
    default:                           error_tok(tok, "invalid type");
    }
  }
  *rest = tok;

  if (chk_storage_class(attr->strg, ctx)) {
    if ((attr->strg & SC_INLINE) > (ctx & SC_INLINE))
      error_tok(tok, "'inline' not allowed here");
    error_tok(tok, "invalid storage class");
  }

  if (!ty) {
    if (opt_std < STD_C99)
      ty = ty_int;
    else if (opt_std >= STD_C23 && (attr->strg & SC_AUTO))
      ty = new_type(TY_AUTO, -1, 0);
    else
      error_tok(tok, "expected a type");
  }

  if (ty->kind == TY_AUTO)
    if (tok->kind != TK_IDENT || tok->next->kind != TK_EQ)
      error_tok(tok, "unsupported form for type inference");

  return add_qual(qual, ty, tok);
}

static Type *qual_constexpr(Type *ty, VarAttr *attr, Token *tok) {
  if (attr->strg & SC_CONSTEXPR) {
    if (ty->qual & (Q_VOLATILE | Q_ATOMIC | Q_RESTRICT))
      error_tok(tok, "invalid qualifier for 'constexpr'");
    return add_qual(Q_CONST, ty, tok);
  }
  return ty;
}

static Type *param_declarator(Type *basety, Type *ty, Token *tok, bool is_fndef) {
  QualMask arr_qual = 0;
  bool has_static = false;
  if (ty->kind == TY_ARRAY_INCMP) {
    Token *t = ty->tag;

    has_static = consume_tk(&t, t, TK_static);
    if (is_type_kw(t->kind)) {
      arr_qual = pointer_qualifiers(&t, t);
      if (!has_static)
        has_static = consume_tk(&t, t, TK_static);
    }
    ty->tag = t;
  }

  declarator3(basety, ty, !is_fndef, false);

  if (has_static)
    if ((ty->kind == TY_ARRAY && ty->array_len < 0) ||
        (ty->kind == TY_VLA && ty->vla_len_expr && ty->vla_len_expr->kind == ND_UNKNOWN))
      error_tok(tok, "'static' requires an array size");

  ty = add_qual(arr_qual, ptr_decay(ty), tok);

  if (ty->kind == TY_VOID || (ty->size < 0 && is_fndef))
    error_tok(tok, "invalid parameter type");

  return ty;
}

static void func_params(Token *tok, Type *fn_ty, bool is_def) {
  fn_ty->kind = TY_FUNC;

  if (tok->kind == TK_DOT3 && tok->next->kind == TK_RPAREN) {
    fn_ty->is_variadic = true;
    return;
  }
  if (tok->kind == TK_void && tok->next->kind == TK_RPAREN)
    return;

  if (tok->kind == TK_RPAREN) {
    if (opt_std < STD_C23)
      fn_ty->is_oldstyle = true;
    return;
  }

  if (is_typename(tok)) {
    EvalScope prv_evsc = eval_scope;
    eval_scope = EVCTX_LOCAL;

    enter_fn_scope(fn_ty);

    Obj head = {0};
    Obj *cur = &head;
    Node *expr = NULL;

    while (comma_list(&tok, &tok, TK_RPAREN, cur != &head)) {
      if (tok->kind == TK_DOT3) {
        fn_ty->is_variadic = true;
        skip_tk(tok->next, TK_RPAREN);
        break;
      }
      VarAttr attr = {0};
      Type *basety = declspec(&tok, tok, &attr, SC_REGISTER);

      if (is_def)
        chain_expr(&expr, calc_vla2(basety, tok, &attr));

      Token *name = NULL;
      Type *raw_ty = declarator2(&tok, tok, basety, &name);
      Type *param_ty = param_declarator(basety, raw_ty, tok, is_def);

      if (is_def)
        chain_expr(&expr, calc_vla(raw_ty, tok));

      cur = cur->param_next = new_param(NULL, param_ty);
      if (name)
        push_var_name(name, cur);
    }
    fn_ty->pre_calc = expr;
    fn_ty->param_list = head.param_next;

    leave_scope();
    eval_scope = prv_evsc;
    return;
  }

  if (tok->kind == TK_IDENT) {
    fn_ty->is_oldstyle = true;

    Token *start = tok;
    if (!is_def) {
      while (comma_list(&tok, &tok, TK_RPAREN, tok != start))
        ident_tok(&tok, tok);
      return;
    }
    enter_fn_scope(fn_ty);

    Obj head = {0};
    Obj *cur = &head;
    while (comma_list(&tok, &tok, TK_RPAREN, tok != start)) {
      Token *name = ident_tok(&tok, tok);
      cur = cur->param_next = new_param(get_ident(&ast_arena, name), NULL);
    }
    fn_ty->param_list = head.param_next;
    leave_scope();
    return;
  }

  error_tok(tok, "expected function parameter");
}

static Node *array_dimension(Token *tok, bool let_star) {
  if (consume_tk(&tok, tok, TK_RBRACK))
    return NULL;

  if (tok->kind == TK_MUL && tok->next->kind == TK_RBRACK) {
    if (!let_star)
      error_tok(tok, "`[*]` not allowed here");
    return new_unknown(ty_size_t, tok);
  }
  Node *expr = assign(&tok, tok);
  skip_tk(tok, TK_RBRACK);
  return expr;
}

static void array_dimension2(Type *ty, Token *tok, Node *expr) {
  Type *basety = ty->base;
  if (basety->kind == TY_VOID ||
      basety->kind == TY_FUNC ||
      basety->size < 0 ||
      (basety->align > 1 && basety->size % basety->align != 0))
    error_tok(tok, "invalid array element type");

  if (!expr) {
    array_setty(ty, basety, -1);
    return;
  }

  if (!int_or_trunc_bitint(&expr, true))
    error_tok(expr->tok, "size of array not integer");

  int64_t array_len;
  if (is_const_expr_strict(expr, &array_len)) {
    if (array_len < 0)
      error_tok(expr->tok, "size of array is negative");
    if (basety->kind == TY_VLA) {
      vla_setty(ty, NULL, array_len);
      return;
    }
    array_setty(ty, basety, array_len);
    return;
  }
  vla_setty(ty, expr, 0);
  return;
}

static QualMask pointer_qualifiers(Token **rest, Token *tok) {
  QualMask qual = 0;
  for (;; tok = tok->next) {
    switch (tok->kind) {
    case TK_Atomic:   qual |= Q_ATOMIC; continue;
    case TK_const:    qual |= Q_CONST; continue;
    case TK_restrict: qual |= Q_RESTRICT; continue;
    case TK_volatile: qual |= Q_VOLATILE; continue;
    }
    break;
  }
  *rest = tok;
  return qual;
}

static Token *skip_bracket(Token *tok) {
  int level = 0;
  Token *start = tok;
  for (;;) {
    if (level == 0 && tok->kind == TK_RBRACK)
      break;

    if (tok->kind == TK_EOF)
      error_tok(start, "unterminated list");

    if (tok->kind == TK_LBRACK)
      level++;
    else if (tok->kind == TK_RBRACK)
      level--;

    tok = tok->next;
  }
  return tok->next;
}

Token *skip_paren(Token *tok) {
  int level = 0;
  Token *start = tok;
  for (;;) {
    if (level == 0 && tok->kind == TK_RPAREN)
      break;

    if (tok->kind == TK_EOF)
      error_tok(start, "unterminated list");

    if (tok->kind == TK_LPAREN)
      level++;
    else if (tok->kind == TK_RPAREN)
      level--;

    tok = tok->next;
  }
  return tok->next;
}

static Type *array_suffix(Token **rest, Token *tok, Type *ty) {
  Token *end = skip_bracket(tok);

  if (end->kind == TK_LBRACK)
    ty = array_suffix(&end, end->next, ty);
  *rest = end;

  Type *arr_ty = array_type(ty);
  arr_ty->kind = TY_ARRAY_INCMP;
  arr_ty->tag = tok;
  return arr_ty;
}

static Type *func_suffix(Token **rest, Token *tok, Type *ty) {
  *rest = skip_paren(tok);

  Type *fn_ty = func_type(TY_FUNC_INCMP, ty);
  fn_ty->tag = tok;
  return fn_ty;
}

static Type *type_suffix(Token **rest, Token *tok, Type *ty) {
  if (consume_tk(&tok, tok, TK_LBRACK))
    return array_suffix(rest, tok, ty);

  if (tok->kind == TK_LPAREN)
    return func_suffix(rest, tok->next, ty);

  *rest = tok;
  return ty;
}

static Type *declarator2(Token **rest, Token *tok, Type *ty, Token **name_tok) {
  while (consume_tk(&tok, tok, TK_MUL)) {
    QualMask q = pointer_qualifiers(&tok, tok);
    ty = add_qual(q, pointer_to(ty), tok);
  }

  if (consume_tk(&tok, tok, TK_LPAREN)) {
    if (is_typename(tok) || tok->kind == TK_DOT3 || tok->kind == TK_RPAREN)
      return func_suffix(rest, tok, ty);

    ty = type_suffix(rest, skip_paren(tok), ty);
    return declarator2(&(Token *){0}, tok, ty, name_tok);
  }

  if (name_tok && tok->kind == TK_IDENT) {
    *name_tok = tok;
    tok = tok->next;
  }
  return type_suffix(rest, tok, ty);
}

static void declarator3(Type *basety, Type *ty, bool let_star, bool is_fndef) {
  for (;;) {
    if (ty == basety)
      return;

    if (ty->kind == TY_PTR) {
      ty = ty->base;
      continue;
    }
    if (ty->kind == TY_FUNC_INCMP) {
      Token *tok = ty->tag;
      ty->tag = NULL;
      func_params(tok, ty, is_fndef);

      declarator3(basety, ty->return_ty, let_star, false);

      if (is_decay_ty(ty->return_ty))
        error_tok(tok, "invalid function return type");

      ty->return_ty = aligned_type(ty->return_ty->align, unqual(ty->return_ty));
      return;
    }
    if (ty->kind == TY_ARRAY_INCMP) {
      Token *tok = ty->tag;
      ty->tag = NULL;
      Node *expr = array_dimension(tok, let_star);

      declarator3(basety, ty->base, let_star, false);

      array_dimension2(ty, tok, expr);
      return;
    }
    internal_error();
  }
}

static Type *declarator(Token **rest, Token *tok, Type *basety, Token **name_tok) {
  Type *ty = declarator2(rest, tok, basety, name_tok);
  declarator3(basety, ty, false, false);
  return ty;
}

static Type *typename2(Token **rest, Token *tok, VarAttr *attr) {
  Type *ty = declspec(&tok, tok, attr, SC_NONE);
  return declarator(rest, tok, ty, NULL);
}

static Type *typename(Token **rest, Token *tok) {
  return typename2(rest, tok, &(VarAttr){0});
}

static uint64_t enum_ovf_val(Type *ty) {
  int64_t shft = bit_size(ty) - !ty->is_unsigned;
  return shft < 64 ? ((uint64_t)1 << shft) : 0;
}

static bool chk_enum_fixed_range(bool is_neg, Type *ty, uint64_t val, uint64_t ovf_val) {
  if (is_neg) {
    if (ty->is_unsigned)
      return true;

    // ovf_val == 2^(n-1), valid negative range of val is [-2^(n-1), -1]
    return (int64_t)(ovf_val + val) < 0;
  }
  return val > (ovf_val - 1);
}

static Type *enum_ty_tag(Token *tag, Type *tag_ty) {
  if (tag_ty) {
    if (!tag_ty->is_enum)
      error_tok(tag, "mismatched tag type");
    return tag_ty;
  }

  Type *ty = new_type(TY_ENUM_INCMP, -1, 0);
  ty->is_enum = true;

  if (tag)
    push_tag_scope(tag, ty);
  return ty;
}

static Type *enum_specifier(Token **rest, Token *tok) {
  bool is_packed = false;
  bool_attr(tok, TK_ATTR, "packed", &is_packed);
  bool_attr(tok, TK_BATTR, "packed", &is_packed);

  Token *tag = NULL;
  if (tok->kind == TK_IDENT) {
    tag = tok;
    tok = tok->next;
  }

  bool is_fixed = tok->kind == TK_COLON && is_typename(tok->next);

  Type *tag_ty = NULL;
  if (tag) {
    if (tok->kind != TK_LCURLY && !is_fixed) {
      *rest = tok;
      return enum_ty_tag(tag, find_tag(tag));
    }

    if ((tag_ty = find_tag_in_scope(tag)))
      if (tag_ty->is_fixed_enum != is_fixed)
        error_tok(tag, "enum redeclared with%s fixed underlying type",
                  is_fixed ? "" : "out");
  }

  Type *ty = enum_ty_tag(tag, tag_ty);

  if (is_fixed) {
    Type *fixed_ty = unqual(typename(&tok, tok->next));

    if (fixed_ty->is_enum || !is_int_class(fixed_ty))
      error_tok(tok, "invalid enum underlying type");
    if (fixed_ty->kind == TY_BITINT && fixed_ty->bit_cnt > 64)
      error_tok(tok, "large _BitInt unsupported here");

    if (tag_ty) {
      if (fixed_ty->kind != tag_ty->kind ||
          fixed_ty->is_unsigned != tag_ty->is_unsigned ||
          (fixed_ty->kind == TY_BITINT && fixed_ty->bit_cnt != tag_ty->bit_cnt))
        error_tok(tag, "enum redeclared with mismatched fixed underlying type");
    } else {
      *ty = *fixed_ty;
      ty->is_enum = ty->is_fixed_enum = true;
      ty->tag = tag;
    }

    if (tag && tok->kind == TK_SEMI) {
      *rest = tok;
      return ty;
    }
  }

  tok = skip_tk(tok, TK_LCURLY);

  bool is_redecl = false;
  if (tag_ty && tag_ty->kind != TY_ENUM_INCMP) {
    if (opt_std < STD_C23)
      error_tok(tag, "redefinition of '%.*s'", tag->len, tag->loc);
    else if (tag_ty->enums)
      is_redecl = true;
  }

  int64_t min_val = 0;
  uint64_t max_val = 0;
  HashMap redecl_map = {0};
  EnumVal head = {0};
  EnumVal *cur = &head;

  Type *dyn_ty;
  uint64_t ovf_val;
  if (ty->is_fixed_enum) {
    dyn_ty = NULL;
    ovf_val = enum_ovf_val(ty);
  } else {
    // assume 32-bit int
    dyn_ty = ty_int;
    ovf_val = (uint64_t)INT32_MAX + 1;
  }

  uint64_t val = 0;
  bool is_neg = false;
  bool first = true;
  for (; braced_list(&tok, &tok, !first); first = false, val++) {
    Token *name = ident_tok(&tok, tok);

    if (consume_tk(&tok, tok, TK_EQ)) {
      Type *val_ty;
      val = const_expr2(&tok, tok, &val_ty);

      is_neg = (!val_ty->is_unsigned && (int64_t)val < 0);

      if (dyn_ty) {
        // assume 32-bit int
        if (is_neg ? (int64_t)val >= INT32_MIN : val <= INT32_MAX) {
          dyn_ty = ty_int;
          ovf_val = (uint64_t)INT32_MAX + 1;
        } else {
          dyn_ty = unqual(val_ty);
          ovf_val = enum_ovf_val(dyn_ty);
        }
      } else {
        if (chk_enum_fixed_range(is_neg, ty, val, ovf_val))
          error_tok(name, "enum value out of underlying type range");
      }
    } else {
      if (val == 0)
        is_neg = false;

      if (val == ovf_val) {
        if (dyn_ty) {
          // assume 32-bit int
          if (!dyn_ty->is_unsigned && (ovf_val - 1 < INT64_MAX))
            dyn_ty = enum_ty[ETY_I64], ovf_val = (uint64_t)INT64_MAX + 1;
          else if (dyn_ty->is_unsigned && (ovf_val - 1 < UINT64_MAX))
            dyn_ty = enum_ty[ETY_U64], ovf_val = (uint64_t)UINT64_MAX + 1;
          else
            error_tok(name, "enum value overflowed");
        } else {
          if (!first)
            error_tok(name, "enum value overflowed");
        }
      }
    }

    HashEntry *ent = hashmap_get_or_insert(&decl_scope()->vars, name->loc, name->len);
    VarScope *vsc = ent->val;
    if (vsc) {
      if (is_redecl && vsc->enum_val && vsc->enum_val->ty == ty && vsc->enum_val->val == val) {
        HashEntry *re_ent = hashmap_get_or_insert(&redecl_map, name->loc, name->len);
        if (!re_ent->val) {
          re_ent->val = (void *)1;
          continue;
        }
      }
      error_tok(name, "redefinition of '%.*s'", name->len, name->loc);
    } else {
      cur = cur->next = arena_malloc(&cc1_arena, sizeof(EnumVal));
      cur->val = val;
      cur->ty = dyn_ty ? dyn_ty : ty;
      cur->name = name;
      name->is_live = true;

      vsc = ent->val = arena_calloc(fnctx ? &ast_arena : &cc1_arena, sizeof(VarScope));
      vsc->enum_val = cur;

      if (is_neg)
        min_val = MIN(min_val, (int64_t)val);
      else
        max_val = MAX(max_val, val);
    }
  }
  cur->next = NULL;

  bool_attr(tok, TK_ATTR, "packed", &is_packed);
  *rest = tok;

  if (is_redecl) {
    free(redecl_map.buckets);

    int64_t cnt = 0;
    for (EnumVal *ev = ty->enums; ev; ev = ev->next)
      cnt++;
    if (cnt != redecl_map.used || head.next)
      error_tok(tag, "enum redeclaration mismatch");
    return ty;
  }

  if (!(ty->enums = head.next))
    error_tok(tok, "empty enum specifier");

  if (ty->is_fixed_enum)
    return ty;

  for (EnumVal *ev = ty->enums; ev; ev = ev->next)
    ev->ty = ty;

  EnumType ety = ETY_I8;
  if (min_val < INT8_MIN) {
    if (min_val >= INT16_MIN)
      ety = MAX(ety, ETY_I16);
    else if (min_val >= INT32_MIN)
      ety = MAX(ety, ETY_I32);
    else
      ety = MAX(ety, ETY_I64);
  }

  if (max_val > INT8_MAX) {
    if (max_val <= UINT8_MAX)
      ety = MAX(ety, ETY_U8);
    else if (max_val <= INT16_MAX)
      ety = MAX(ety, ETY_I16);
    else if (max_val <= UINT16_MAX)
      ety = MAX(ety, ETY_U16);
    else if (max_val <= INT32_MAX)
      ety = MAX(ety, ETY_I32);
    else if (max_val <= UINT32_MAX)
      ety = MAX(ety, ETY_U32);
    else if (max_val <= INT64_MAX)
      ety = MAX(ety, ETY_I64);
    else
      ety = ETY_U64;
  }

  if (!(is_packed || opt_short_enums))
    ety = MAX(ety, ety_of_int);

  bool is_int = ety <= ety_of_int;
  if ((min_val && (ety & 1)) || (!min_val && !(ety & 1))) {
    ety++;
    if (ety > ETY_U64)
      error_tok(tok, "unsupported enum value range");
  }

  Type *base_ty = enum_ty[ety];

  for (Type *t = ty; t; t = t->decl_next) {
    t->kind = base_ty->kind;
    t->is_unsigned = base_ty->is_unsigned;
    t->size = base_ty->size;
    t->align = MAX(t->align, base_ty->align);
    t->is_int_enum = is_int;
  }
  return ty;
}

static Type *typeof_specifier(Token **rest, Token *tok, VarAttr *attr) {
  tok = skip_tk(tok, TK_LPAREN);

  Type *ty;
  if (is_typename(tok)) {
    ty = declspec(&tok, tok, attr, SC_ALL | SC_INLINE);
    ty = declarator(&tok, tok, ty, NULL);
  } else {
    Node *node = expression(&tok, tok);
    add_type(node);
    ty = node->ty;

    if (is_vm_ty(ty))
      attr->typeof_vm_expr = node;
  }
  *rest = skip_tk(tok, TK_RPAREN);
  return ty;
}

static Node *vla_count(Type *ty, Token *tok) {
  if (!ty->vla_len_expr)
    return new_size_t(ty->array_len, tok);
  if (ty->vla_len_val)
    return new_var_node(ty->vla_len_val, tok);
  return ty->vla_len_expr;
}

static Node *vla_size(Type *ty, Token *tok) {
  Node *base_sz;
  if (ty->base->kind == TY_VLA)
    base_sz = vla_size(ty->base, tok);
  else
    base_sz = new_size_t(ty->base->size, tok);

  return new_binary(ND_MUL, vla_count(ty, tok), base_sz, tok);
}

static Node *ptr_base_size(Type *ty, Token *tok) {
  Type *basety = ty->base;

  if (basety->kind == TY_VLA)
    return vla_size(basety, tok);
  if (basety->size < 0)
    error_tok(tok, "pointer has incomplete type");
  return new_size_t(basety->size, tok);
}

static Node *calc_vla(Type *ty, Token *tok) {
  Node *n = NULL;
  do {
    if (ty->kind == TY_VLA && ty->vla_len_expr && !ty->vla_len_val) {
      if (eval_scope != EVCTX_LOCAL) {
        chain_expr(&n, new_unknown(ty_size_t, ty->vla_len_expr->tok));
        continue;
      }
      ty->vla_len_val = new_lvar2(ty_size_t, base_scope());
      chain_expr(&n, new_binary(ND_ASSIGN, new_var_node(ty->vla_len_val, tok),
                                ty->vla_len_expr, tok));
    }
  } while (vmty_iter(&ty));
  return n;
}

static Node *calc_vla2(Type *ty, Token *tok, VarAttr *attr) {
  Node *n = attr->typeof_vm_expr;
  chain_expr(&n, calc_vla(ty, tok));
  return n;
}

static void chk_incomplete(Type *ty, Token *tok) {
  if (ty->size < 0)
    error_tok(tok, "variable has incomplete type");
}

static Node *declaration2(Token **rest, Token *tok, Type *basety, VarAttr *attr,
                          Obj **cond_var) {
  Token *name = NULL;
  Type *ty = declarator(&tok, tok, basety, &name);

  if (ty->kind == TY_FUNC) {
    if (attr->strg & SC_STATIC)
      error_tok(tok, "static function not in file scope");
    Obj *fn = func_prototype(tok, name, ty, attr, false);
    assembler_name(&tok, tok, fn);
    *rest = tok;
    return NULL;
  }

  chk_vardecl(ty, name, tok);
  chk_inline(attr, tok);
  ty = qual_constexpr(ty, attr, tok);

  Node *expr = calc_vla(ty, tok);

  if (attr->strg & SC_STATIC) {
    if (ty->kind == TY_VLA)
      error_tok(tok, "variable length arrays cannot be 'static'");

    Obj *var = new_static_lvar(ty);
    push_var_name(name, var);

    if (attr->strg & SC_THREAD)
      var->kind = OBJ_TLS;
    assembler_name(&tok, tok, var);
    aligned_attr(name, tok, attr, &var->alt_align);
    symbol_attr(name, tok, attr, var);

    if (attr->strg & SC_CONSTEXPR) {
      constexpr_initializer(&tok, skip_tk(tok, TK_EQ), var, var);
      *cond_var = var;
    } else if (tok->kind == TK_EQ) {
      gvar_initializer(&tok, tok->next, var);
      *cond_var = var;
    } else {
      chk_incomplete(var->ty, name);
    }
    *rest = tok;
    return expr;
  }

  chk_local_tls(attr, tok);

  if (ty->kind == TY_VLA) {
    fnctx->use_vla = true;

    Obj *var = alloc_ast_var(ty);
    var->vptr = new_lvar2(ty_ptrdiff_t, decl_scope());
    var->kind = OBJ_INDIR;
    push_var_name(name, var);

    Node *node = vla_size(ty, name);
    node = new_unary(ND_ALLOCA, node, name);
    node->m.var = var;

    new_defr(DF_VLA_DEALLOC)->vla = var->vptr;

    aligned_attr(name, tok, attr, &var->alt_align);
    cleanup_attr(name, tok, attr, var);

    if (tok->kind == TK_EQ) {
      tok = skip_tk(tok->next, TK_LCURLY);
      tok = skip_tk(tok, TK_RCURLY);
      node->kind = ND_ALLOCA_ZINIT;
      *cond_var = var;
    }
    *rest = tok;
    chain_expr(&expr, node);
    return expr;
  }

  Obj *var = new_lvar2(ty, decl_scope());
  push_var_name(name, var);
  assembler_name(&tok, tok, var);
  aligned_attr(name, tok, attr, &var->alt_align);
  cleanup_attr(name, tok, attr, var);

  if (attr->strg & SC_CONSTEXPR) {
    Obj *init_var = new_static_lvar(ty);
    constexpr_initializer(&tok, skip_tk(tok, TK_EQ), init_var, var);
    chain_expr(&expr, constexpr_lvar_init(init_var, var, tok));
    *cond_var = var;
  } else if (tok->kind == TK_EQ) {
    chain_expr(&expr, lvar_initializer(&tok, tok->next, var, true));
    *cond_var = var;
  } else {
    chk_incomplete(var->ty, name);
  }

  *rest = tok;
  return expr;
}

static Node *cond_declaration(Token **rest, Token *tok, TokenKind stopper, int clause) {
  Node *n = NULL;

  for (;; clause++) {
    if (!is_typename(tok)) {
      chain_expr(&n, expression(&tok, tok));
      *rest = skip_tk(tok, stopper);
      return n;
    }

    VarAttr attr = {0};
    StorageClass msk = (clause == 0) ? SC_ALL : (SC_AUTO | SC_CONSTEXPR | SC_REGISTER);
    Type *basety = declspec(&tok, tok, &attr, msk);

    if (attr.strg & SC_EXTERN) {
      global_declaration(&tok, tok, basety, &attr);
      continue;
    }

    chain_expr(&n, calc_vla2(basety, tok, &attr));

    if (attr.strg & SC_TYPEDEF) {
      chain_expr(&n, parse_typedef(&tok, tok, basety, &attr));
      continue;
    }

    Obj *var = NULL;
    chain_expr(&n, declaration2(&tok, tok, basety, &attr, &var));

    while (consume_tk(&tok, tok, TK_COMMA)) {
      chain_expr(&n, declaration2(&tok, tok, basety, &attr, &var));
      var = NULL;
    }

    if (clause == 0 && consume_tk(&tok, tok, TK_SEMI))
      continue;

    if (!var)
      error_tok(tok, "invalid condition");

    chain_expr(&n, new_var_node(var, tok));
    *rest = skip_tk(tok, stopper);
    return n;
  }
}

static Node *declaration(Token **rest, Token *tok) {
  VarAttr attr = {0};
  Type *basety = declspec(&tok, tok, &attr, SC_ALL | SC_INLINE);

  if (attr.strg & SC_EXTERN) {
    global_declaration(rest, tok, basety, &attr);
    return NULL;
  }

  Node *expr = calc_vla2(basety, tok, &attr);

  if (tok->kind == TK_SEMI) {
    chk_inline(&attr, tok);
    *rest = tok->next;
    return expr;
  }

  if (attr.strg & SC_TYPEDEF) {
    chk_inline(&attr, tok);
    chain_expr(&expr, parse_typedef(rest, tok, basety, &attr));
    return expr;
  }

  do {
    chain_expr(&expr, declaration2(&tok, tok, basety, &attr, &(Obj *){0}));
  } while (comma_list(rest, &tok, TK_SEMI, true));

  return expr;
}

static Token *skip_excess_element(Token *tok) {
  if (tok->kind == TK_LCURLY) {
    tok = tok->next;

    bool first = true;
    for (; braced_list(&tok, &tok, !first); first = false)
      tok = skip_excess_element(tok);

    return tok;
  }

  assign(&tok, tok);
  return tok;
}

static Token *skip_excess_scalar(Token *tok) {
  while (consume_tk(&tok, tok, TK_COMMA)) {
    if (tok->kind != TK_RCURLY)
      tok = skip_excess_element(tok);
  }
  return skip_tk(tok, TK_RCURLY);
}

static void string_initializer(Token *tok, Initializer *init) {
  if (tok->ty->base->size != init->ty->base->size)
    error_tok(tok, "array initialization with string of incompatible size");

  if (init->kind == INIT_FLEX)
    init->ty = array_of(init->ty->base, tok->ty->array_len);

  set_init(init, INIT_STR_ARRAY);
  init->tok = tok;
}

static void array_designator(Token **rest, Token *tok, Type *ty, int *begin, int *end) {
  *begin = const_expr(&tok, tok->next);

  if (*begin >= ty->array_len)
    error_tok(tok, "array designator index exceeds array bounds");

  if (tok->kind == TK_DOT3) {
    *end = const_expr(&tok, tok->next);
    if (*end >= ty->array_len)
      error_tok(tok, "array designator index exceeds array bounds");
    if (*end < *begin)
      error_tok(tok, "array designator range [%d, %d] is empty", *begin, *end);
  } else {
    *end = *begin;
  }

  *rest = skip_tk(tok, TK_RBRACK);
}

static Member *struct_designator(Token **rest, Token *tok, Type *ty) {
  if (tok->kind != TK_IDENT)
    error_tok(tok, "expected a field designator");

  Member *mem = get_struct_member(ty, tok);
  if (!mem)
    error_tok(tok, "struct has no such member");
  if (mem->name)
    *rest = tok->next;
  return mem;
}

static void designation(Token **rest, Token *tok, Initializer *init, bool post_bracket,
                        DesgContext *ctx) {
  if (tok->kind == TK_LBRACK) {
    if (init->ty->kind != TY_ARRAY)
      error_tok(tok, "array index not in array initializer");

    int begin, end;
    array_designator(&tok, tok, init->ty, &begin, &end);
    prepare_array_init(init, init->ty);

    Token *start = tok;
    if (begin == end || eval_scope != EVCTX_LOCAL) {
      for (int i = begin; i <= end; i++)
        designation(&tok, start, &init->list.data[i], true, ctx);
    } else {
      ctx = ctx ? ctx : &(DesgContext){0};
      ctx->lvl++;

      for (int i = begin; i <= end; i++) {
        if (ctx->init_lvl != ctx->lvl) {
          designation(&tok, start, &init->list.data[i], true, ctx);

          if (ctx->init)
            continue;
          ctx->init = arena_malloc(&ast_arena, sizeof(Initializer));
          *ctx->init = init->list.data[i];

          ctx->var = new_lvar(init->list.data[i].ty);
          ctx->end = tok;
          ctx->init_lvl = ctx->lvl;
        }
        init->list.data[i].kind = INIT_COPY;
        init->list.data[i].cpy.init = ctx->init;
        init->list.data[i].cpy.var = ctx->var;
      }
      ctx->lvl--;
      tok = ctx->end;
    }

    list_initializer(rest, tok, init, end + 1);
    return;
  }

  if (tok->kind == TK_DOT) {
    if (!(init->ty->kind == TY_STRUCT || init->ty->kind == TY_UNION))
      error_tok(tok, "field designator not in struct or union initializer");

    Member *mem = struct_designator(&tok, tok->next, init->ty);
    init = prepare_struct_init(init, init->ty);

    if (init->ty->kind == TY_UNION) {
      init->list.union_idx = mem->idx;
      designation(rest, tok, &init->list.data[mem->idx], false, ctx);
    } else {
      designation(&tok, tok, &init->list.data[mem->idx], false, ctx);
      list_initializer(rest, tok, init, mem->idx + 1);
    }
    return;
  }

  if (post_bracket)
    consume_tk(&tok, tok, TK_EQ);
  else
    tok = skip_tk(tok, TK_EQ);

  initializer2(rest, tok, init);
}

static int count_array_init_elements(Token *tok, Type *ty, int i) {
  enter_isolated_scope();

  Initializer dummy = {.ty = ty->base};
  int max = i;

  while (braced_list(&tok, &tok, i)) {
    if (tok->kind == TK_LBRACK) {
      i = const_expr(&tok, tok->next);
      if (tok->kind == TK_DOT3)
        i = const_expr(&tok, tok->next);
      tok = skip_tk(tok, TK_RBRACK);
      designation(&tok, tok, &dummy, true, NULL);
    } else {
      initializer2(&tok, tok, &dummy);
    }

    i++;
    max = MAX(max, i);
  }
  free_initializers(&dummy);
  leave_scope();
  return max;
}

static void aggregate_initializer(Token **rest, Token *tok, Initializer *init, Node *expr,
                                  bool has_brace) {
  if (!has_brace && init->is_root)
    error_tok(tok, "expected initializer list");

  Token *start;
  if (!expr) {
    start = tok;
    list_initializer(&tok, tok, init, 0);
  } else {
    start = NULL;
    initializer3(&tok, tok, &init->list.data[0], expr);

    if (init->ty->kind == TY_UNION)
      init->list.union_idx = 0;
    else
      list_initializer(&tok, tok, init, 1);
  }

  if (has_brace) {
    while (braced_list(&tok, &tok, start != tok)) {
      if (tok->kind == TK_DOT || tok->kind == TK_LBRACK) {
        designation(&tok, tok, init, false, NULL);
        continue;
      }
      tok = skip_excess_element(tok);
    }
  }
  *rest = tok;
}

static void list_initializer(Token **rest, Token *tok, Initializer *init, int idx) {
  for (; idx < init->list.cnt && tok->kind != TK_RCURLY; idx++) {
    Token *tok2 = (idx == 0) ? tok : skip_tk(tok, TK_COMMA);

    if (tok2->kind == TK_RCURLY || tok2->kind == TK_LBRACK || tok2->kind == TK_DOT)
      break;

    initializer2(&tok, tok2, &init->list.data[idx]);

    if (init->ty->kind == TY_UNION) {
      init->list.union_idx = idx;
      break;
    }
  }
  *rest = tok;
}

static bool is_num_seq(Token **rest, Token *tok, int32_t *val) {
  int32_t cnt = 0;
  for (;;) {
    if (tok->kind == TK_PP_NUM || tok->kind == TK_CHAR_LIT) {
      cnt++;
      tok = tok->next;

      if (consume_tk(rest, tok, TK_RCURLY) ||
          (tok->kind == TK_COMMA && consume_tk(rest, tok->next, TK_RCURLY))) {
        *val = cnt;
        return true;
      }

      if (consume_tk(&tok, tok, TK_COMMA))
        continue;
    }
    return false;
  }
}

static void initializer3(Token **rest, Token *tok, Initializer *init, Node *expr) {
  bool has_brace = !expr && consume_tk(&tok, tok, TK_LCURLY);
  init->has_brace |= has_brace;

  if (has_brace && consume_tk(rest, tok, TK_RCURLY)) {
    if (init->kind == INIT_FLEX)
      init->ty = array_of(init->ty->base, 0);
    set_init(init, INIT_NONE);
    return;
  }

  if (init->ty->kind == TY_ARRAY) {
    if (init->kind == INIT_FLEX_NESTED)
      error_tok(tok, "nested initialization of flexible array member");

    if (has_brace && init->kind != INIT_FLEX)
      set_init(init, INIT_NONE);

    if (has_brace && is_numeric(init->ty->base)) {
      int32_t len;
      if (is_num_seq(rest, tok, &len)) {
        if (init->kind == INIT_FLEX)
          init->ty = array_of(init->ty->base, len);

        init->kind = INIT_NUM_SEQ;
        init->numseq.start = tok;
        init->numseq.len = len;
        return;
      }
    }

    if (is_integer(init->ty->base) && init->ty->base->kind != TY_BOOL) {
      if (!expr &&
          !(tok->kind == TK_LBRACK || tok->kind == TK_DOT || tok->kind == TK_LCURLY))
        expr = assign(&tok, tok);

      if (expr && expr->kind == ND_VAR && expr->m.var->is_string_lit) {
        string_initializer(expr->tok, init);
        if (has_brace) {
          consume_tk(&tok, tok, TK_COMMA);
          tok = skip_tk(tok, TK_RCURLY);
        }
        *rest = tok;
        return;
      }
    }
    if (init->kind == INIT_FLEX) {
      int len = count_array_init_elements(tok, init->ty, !!expr);
      init->ty = array_of(init->ty->base, len);
    }
    prepare_array_init(init, init->ty);
    aggregate_initializer(rest, tok, init, expr, has_brace);
    return;
  }

  if (init->ty->kind == TY_STRUCT || init->ty->kind == TY_UNION) {
    if (has_brace) {
      set_init(init, INIT_NONE);
    } else {
      if (!expr)
        expr = assign(&tok, tok);

      add_type(expr);
      if (is_compatible(expr->ty, init->ty)) {
        set_init(init, INIT_EXPR);
        init->expr = expr;
        *rest = tok;
        return;
      } else if (init->is_root) {
        error_tok(tok, "incompatible types");
      }
    }
    init = prepare_struct_init(init, init->ty);
    aggregate_initializer(rest, tok, init, expr, has_brace);
    return;
  }

  if (!expr &&
      (tok->kind == TK_PP_NUM || tok->kind == TK_CHAR_LIT) &&
      (tok->next->kind == TK_COMMA ||
       tok->next->kind == TK_RCURLY ||
       tok->next->kind == TK_SEMI)) {
    init->kind = INIT_TOK;
    init->tok = tok;
    tok = tok->next;
  } else {
    int64_t cnt = 0;
    while (consume_tk(&tok, tok, TK_LCURLY))
      cnt++;

    init->kind = INIT_EXPR;
    init->expr = expr ? expr : assign(&tok, tok);

    while (cnt--)
      tok = skip_excess_scalar(tok);
  }
  if (has_brace)
    tok = skip_excess_scalar(tok);

  *rest = tok;
}

static void initializer2(Token **rest, Token *tok, Initializer *init) {
  initializer3(rest, tok, init, NULL);
}

static void initializer(Token **rest, Token *tok, Initializer *init, Obj *var) {
  Token *start = tok;
  Type *ty = var->ty;

  if (ty->kind == TY_AUTO) {
    init->kind = INIT_EXPR;
    init->expr = assign(&tok, tok);
    if (tok->kind == TK_COMMA)
      error_tok(tok, "multiple declarators unsupported for type inference");
    *rest = tok;
    ptr_convert(&init->expr);

    if (chk_qual_type(ty->qual, init->expr->ty))
      error_tok(tok, "invalid qualifier for type");
    new_derived_type(ty, ty->qual, init->expr->ty);
    init->ty = ty;
    return;
  }

  init->ty = ty;
  init->is_root = true;
  if (ty->kind == TY_ARRAY && ty->size < 0)
    init->kind = INIT_FLEX;

  initializer2(rest, tok, init);

  chk_incomplete(init->ty, start);
  var->ty = init->ty;

  if (ty->is_flexible && init->kind == INIT_LIST) {
    ty = new_derived_type(NULL, ty->qual, ty);

    Initializer *i = &init->list.data[init->list.cnt - 1];
    if (i->ty->size > 0)
      ty->size += i->ty->size;
    var->ty = ty;
  }
}

static Node *init_desg_expr(InitDesg *desg, Token *tok) {
  if (desg->var)
    return new_var_node(desg->var, tok);

  if (desg->member) {
    Node *node = new_unary(ND_MEMBER, init_desg_expr(desg->parent, tok), tok);
    node->m.member = desg->member;
    return node;
  }

  Node *lhs = init_desg_expr(desg->parent, tok);
  Node *rhs = new_num(desg->idx, tok);
  return new_unary(ND_DEREF, new_add(lhs, rhs, tok), tok);
}

static Node *init_num_tok(Initializer *init, Node *node) {
  if (init->kind == INIT_TOK) {
    if (init->tok->kind == TK_PP_NUM)
      convert_pp_number(init->tok, node);
    else
      convert_char_lit(init->tok, node);
    return node;
  }
  add_type(init->expr);
  return init->expr;
}

static bool init_wipe_overlap(Initializer *init) {
  if (init->ty->size <= 0)
    return false;

  switch (init->kind) {
  case INIT_NONE:
  case INIT_FLEX:
  case INIT_FLEX_NESTED: return init->has_brace;
  case INIT_LIST:        return init->has_brace || init->ty->kind == TY_UNION;
  }
  return true;
}

static void create_lvar_init(Node **cur, Initializer *init, InitDesg *desg, Token *tok) {
  if (init_is_overlap && init_wipe_overlap(init)) {
    Node *n = new_unary(ND_MEMZERO, init_desg_expr(desg, tok), tok);
    add_type(n->m.lhs);
    n->ty = ty_void;
    (*cur) = (*cur)->next = n;
  }

  switch (init->kind) {
  case INIT_NONE:
  case INIT_FLEX:
  case INIT_FLEX_NESTED: {
    return;
  }
  case INIT_OVERLAP: {
    create_lvar_init(cur, init->ovl.expr, desg, tok);

    bool prv = init_is_overlap;
    init_is_overlap = true;
    create_lvar_init(cur, init->ovl.list, desg, tok);
    init_is_overlap = prv;
    return;
  }
  case INIT_TOK:
  case INIT_EXPR: {
    Node *node = init_num_tok(init, new_node(ND_NUM, init->tok));

    Node *n = new_binary(ND_ASSIGN, init_desg_expr(desg, tok), node, tok);
    add_type(n);
    (*cur) = (*cur)->next = n;
    return;
  }
  case INIT_STR_ARRAY: {
    Token *str = init->tok;
    Obj *var = new_anon_gvar(init->ty);
    var->is_string_lit = true;
    var->init_data = malloc(init->ty->size);

    if (init->ty->size <= str->ty->size) {
      memcpy(var->init_data, str->str, init->ty->size);
    } else {
      memcpy(var->init_data, str->str, str->ty->size);
      memset(var->init_data + str->ty->size, 0, init->ty->size - str->ty->size);
    }

    Node *n = new_binary(ND_ASSIGN, init_desg_expr(desg, tok), new_var_node(var, tok), tok);
    add_type(n->m.lhs);

    // non-static struct with flexible array member, supported as extension
    if (n->m.lhs->ty->size < 0)
      n->m.lhs->ty = init->ty;

    add_type(n);
    (*cur) = (*cur)->next = n;
    return;
  }
  case INIT_NUM_SEQ: {
    Initializer tmp = {.kind = INIT_TOK, .ty = init->ty->base};

    int64_t idx = 0;
    for (Token *t = init->numseq.start; braced_list(&t, &t, idx); t = t->next) {
      if (idx >= init->ty->array_len)
        break;
      tmp.tok = t;
      InitDesg desg2 = {.parent = desg, .idx = idx};
      create_lvar_init(cur, &tmp, &desg2, tok);
      idx++;
    }
    return;
  }
  case INIT_LIST: {
    if (init->ty->kind == TY_ARRAY) {
      for (int i = 0; i < init->list.cnt; i++) {
        InitDesg desg2 = {.parent = desg, .idx = i};
        create_lvar_init(cur, &init->list.data[i], &desg2, tok);
      }
      return;
    }
    if (init->ty->kind == TY_STRUCT || init->ty->kind == TY_UNION) {
      for (Member *mem = init->ty->members; mem_iter(&mem); mem = mem->next) {
        if (init->ty->kind == TY_UNION && init->list.union_idx != mem->idx)
          continue;

        InitDesg desg2 = {.parent = desg, .member = mem};
        create_lvar_init(cur, &init->list.data[mem->idx], &desg2, tok);
      }
      return;
    }
    break;
  }
  case INIT_COPY: {
    Node *n;
    if (!init->cpy.init->has_copy) {
      init->cpy.init->has_copy = true;
      create_lvar_init(cur, init->cpy.init, desg, tok);

      n = new_binary(ND_ASSIGN, new_var_node(init->cpy.var, tok),
                     init_desg_expr(desg, tok), tok);
    } else {
      n = new_binary(ND_ASSIGN, init_desg_expr(desg, tok),
                     new_var_node(init->cpy.var, tok), tok);
    }
    add_type(n);
    (*cur) = (*cur)->next = n;
    return;
  }
  }
  internal_error();
}

static bool promote_int_constexpr(Initializer *init, Type *ty) {
  if (opt_std <= STD_C23 ||
      !(ty->qual & Q_CONST) ||
      (ty->qual & Q_VOLATILE) ||
      !is_int_class(ty))
    return false;

  switch (init->kind) {
  case INIT_NONE: // C23 "={}"
    return true;
  case INIT_TOK:
    if (init->tok->kind == TK_PP_NUM)
      return is_pp_token_int(init->tok);
    if (init->tok->kind == TK_CHAR_LIT)
      return true;
    break;
  case INIT_EXPR: {
    Node *exp = init->expr;
    add_type(exp);

    if (is_integer(exp->ty))
      return is_const_expr_strict(exp, NULL);
    if (exp->ty->kind == TY_BITINT)
      return is_const_bitint_strict(exp, NULL);
  }
  }
  return false;
}

static Node *lvar_initializer(Token **rest, Token *tok, Obj *var, bool try_promote) {
  Initializer init = {0};
  initializer(rest, tok, &init, var);

  if (try_promote && promote_int_constexpr(&init, var->ty)) {
    Obj *init_var = new_static_lvar(var->ty);

    gvar_initializer2(&init, init_var);
    var->constexpr_data = init_var->init_data;

    free_initializers(&init);
    return constexpr_lvar_init(init_var, var, tok);
  }

  Node head = {0};
  InitDesg desg = {.var = var};

  create_lvar_init(&(Node *){&head}, &init, &desg, tok);

  free_initializers(&init);

  if (opt_optimize && (init.kind == INIT_EXPR || init.kind == INIT_TOK))
    return head.next;

  Node *node = new_node(ND_INIT_SEQ, tok);
  node->m.var = var;
  node->m.lhs = head.next;
  node->ty = ty_void;
  return node;
}

static uint64_t read_buf(char *buf, int sz) {
  if (sz == 1)
    return BUFF_CAST(uint8_t, buf);
  if (sz == 2)
    return BUFF_CAST(uint16_t, buf);
  if (sz == 4)
    return BUFF_CAST(uint32_t, buf);
  if (sz == 8)
    return BUFF_CAST(uint64_t, buf);
  internal_error();
}

static long_double_t read_double_buf(char *buf, Type *ty) {
  if (ty->kind == TY_FLOAT)
    return BUFF_CAST(float, buf);
  if (ty->kind == TY_DOUBLE)
    return BUFF_CAST(double, buf);
  if (ty->kind == TY_LDOUBLE)
    return BUFF_CAST(long_double_t, buf);
  internal_error();
}

static void write_gvar_btfld(Initializer *init2, char *buf, Member *mem) {
  Node *node = init_num_tok(init2, &(Node){.kind = ND_NUM, .tok = init2->tok});
  node = assign_cast(mem->ty, node);

  if (mem->ty->kind == TY_BITINT) {
    BitBuf *val = eval_bitint(node);
    eval_bitint_bitfield_save(mem->ty->bit_cnt, val, (void *)buf, mem->bit_width,
                              mem->bit_offset);
    free(val);
    return;
  }
  uint64_t val = eval(node);

  if (mem->is_aligned_bitfield) {
    val <<= 64 - mem->bit_width;
    val >>= 64 - mem->bit_width - mem->bit_offset;

    uint64_t tmp = 0;
    int sz = btfld_footprint_p2(mem) / 8;

    memcpy(&tmp, buf, sz);
    tmp |= val;
    memcpy(buf, &tmp, sz);
    return;
  }

  int rem = mem->bit_offset + mem->bit_width;
  if (mem->bit_offset) {
    int shft = 8 - mem->bit_offset;
    *buf = ((uint8_t)(*buf << shft) >> shft) | (val << mem->bit_offset);
    val >>= shft;
    rem -= 8;
    buf++;
  }
  for (int start = rem; rem > 0; rem -= 8, buf++) {
    if (rem != start)
      val >>= 8;
    if (rem >= 8) {
      *buf = val;
      continue;
    }
    val &= (1 << rem) - 1;
    *buf = (*buf >> rem) << rem | val;
    break;
  }
}

static void write_gvar_data(Relocation **cur, Initializer *init, char *buf, int64_t ofs) {
  if (init_is_overlap && init_wipe_overlap(init)) {
    memset(buf + ofs, 0, init->ty->size);

    for (Relocation *r = *cur; r->prev; r = r->prev) {
      if (ofs >= r->offset + 8)
        break;
      if (ofs + init->ty->size <= r->offset)
        continue;

      if (*cur == r)
        *cur = r->prev;
      else
        r->next->prev = r->prev;
      r->prev->next = r->next;
    }
  }

  switch (init->kind) {
  case INIT_NONE:
  case INIT_FLEX:
  case INIT_FLEX_NESTED: {
    return;
  }
  case INIT_OVERLAP: {
    write_gvar_data(cur, init->ovl.expr, buf, ofs);

    bool prv = init_is_overlap;
    init_is_overlap = true;
    write_gvar_data(cur, init->ovl.list, buf, ofs);
    init_is_overlap = prv;
    return;
  }
  case INIT_TOK:
  case INIT_EXPR: {
    Node *node = init_num_tok(init, &(Node){.kind = ND_NUM, .tok = init->tok});
    node = assign_cast(init->ty, node);

    if (init->ty->kind == TY_ARRAY)
      error_tok(node->tok, "array initializer must be an initializer list");

    // Direct initialization with a const variable
    if (init->kind == INIT_EXPR) {
      int64_t sofs;
      Obj *var = NULL;
      if (is_compatible(init->ty, init->expr->ty))
        var = eval_var(init->expr, &sofs, false);

      if (var && (var->is_compound_lit || is_static_const_var(var))) {
        Relocation *srel = var->rel;
        while (srel && srel->offset < sofs)
          srel = srel->next;

        int end = MIN(init->ty->size, var->ty->size - sofs);
        char *data = var->init_data ? var->init_data : var->constexpr_data;
        for (int pos = 0; pos < end;) {
          if (srel && srel->offset == pos + sofs) {
            Relocation *rel = arena_malloc(fnctx ? &ast_arena : &cc1_arena,
                                           sizeof(Relocation));
            rel->next = NULL;
            rel->prev = *cur;
            rel->offset = pos + ofs;
            rel->label = srel->label;
            rel->var = srel->var;
            rel->addend = srel->addend;
            (*cur) = (*cur)->next = rel;
            srel = srel->next;
            pos += 8;
          } else {
            buf[pos + ofs] = data[pos + sofs];
            pos++;
          }
        }
        return;
      }
    }

    if (is_integer(init->ty) || init->ty->kind == TY_PTR || init->ty->kind == TY_NULLPTR) {
      EvalContext ctx = {.kind = (init->ty->size != ty_nullptr->size) ? EV_CONST
                                                                      : EV_LABEL};
      int64_t val = eval2(node, &ctx);
      if (ctx.label || ctx.var) {
        Relocation *rel = arena_malloc(fnctx ? &ast_arena : &cc1_arena, sizeof(Relocation));
        rel->next = NULL;
        rel->prev = *cur;
        rel->offset = ofs;
        rel->label = ctx.label;
        rel->var = ctx.var;
        rel->addend = val;
        (*cur) = (*cur)->next = rel;
        return;
      }
      memcpy(buf + ofs, &val, init->ty->size);
      return;
    }

    if (is_flonum(init->ty)) {
      FPVal fval = {0};
      eval_fp(node, &fval);
      memcpy(buf + ofs, &fval, init->ty->size);
      return;
    }

    if (init->ty->kind == TY_BITINT) {
      BitBuf *val = eval_bitint(node);
      clean_bitint(val, node->ty);
      memcpy(buf + ofs, val, init->ty->size);
      free(val);
      return;
    }

    error_tok(node->tok, "invalid initializer");
  }
  case INIT_STR_ARRAY: {
    size_t len = MIN(init->ty->array_len, init->tok->ty->array_len);
    memcpy(buf + ofs, init->tok->str, init->ty->base->size * len);
    return;
  }
  case INIT_NUM_SEQ: {
    Initializer tmp = {.kind = INIT_TOK, .ty = init->ty->base};
    int64_t sz = init->ty->base->size;
    int64_t idx = 0;
    for (Token *t = init->numseq.start; braced_list(&t, &t, idx); t = t->next) {
      if (idx >= init->ty->array_len)
        break;
      tmp.tok = t;
      write_gvar_data(cur, &tmp, buf, ofs + sz * idx);
      idx++;
    }
    return;
  }
  case INIT_LIST:
    if (init->ty->kind == TY_ARRAY) {
      int64_t sz = init->ty->base->size;
      for (int64_t i = 0; i < init->list.cnt; i++)
        write_gvar_data(cur, &init->list.data[i], buf, ofs + sz * i);
      return;
    }

    if (init->ty->kind == TY_STRUCT || init->ty->kind == TY_UNION) {
      for (Member *mem = init->ty->members; mem_iter(&mem); mem = mem->next) {
        if (init->ty->kind == TY_UNION && init->list.union_idx != mem->idx)
          continue;

        Initializer *init2 = &init->list.data[mem->idx];
        if (mem->is_bitfield && (init2->kind == INIT_EXPR || init2->kind == INIT_TOK)) {
          write_gvar_btfld(init2, buf + ofs + mem->offset, mem);
          continue;
        }

        write_gvar_data(cur, init2, buf, ofs + mem->offset);
      }
      return;
    }
  }
  internal_error();
}

static void gvar_initializer2(Initializer *init, Obj *var) {
  Relocation head = {0};
  char *buf = calloc(1, var->ty->size);

  write_gvar_data(&(Relocation *){&head}, init, buf, 0);

  var->rel = head.next;
  var->init_data = buf;
}

static void gvar_initializer(Token **rest, Token *tok, Obj *var) {
  EvalScope prv = eval_scope;
  eval_scope = EVCTX_SINIT;

  Initializer init = {0};
  initializer(rest, tok, &init, var);

  gvar_initializer2(&init, var);

  free_initializers(&init);

  eval_scope = prv;
}

static void constexpr_initializer(Token **rest, Token *tok, Obj *init_var, Obj *var) {
  gvar_initializer(rest, tok, init_var);

  var->constexpr_data = init_var->init_data;
  var->ty = init_var->ty;
}

static Node *constexpr_lvar_init(Obj *init_var, Obj *var, Token *tok) {
  return new_binary(ND_ASSIGN, new_var_node(var, tok), new_var_node(init_var, tok), tok);
}

static bool is_type_kw(TokenKind kind) {
  return kind >= TK_TYPEKW && kind < TK_TYPEKW_END;
}

static bool is_typename(Token *tok) {
  return is_type_kw(tok->kind) || find_typedef(tok);
}

static bool is_typename_paren2(Token **rest, Token *tok, Type **ty, VarAttr *attr) {
  if (skip_paren(tok->next)->kind != TK_LCURLY) {
    *ty = typename2(&tok, tok, attr);
    *rest = skip_tk(tok, TK_RPAREN);
    return true;
  }
  return false;
}

static bool is_typename_paren(Token **rest, Token *tok, Type **ty, VarAttr *attr) {
  if (tok->kind == TK_LPAREN && is_typename(tok->next))
    return is_typename_paren2(rest, tok->next, ty, attr);
  return false;
}

static AsmParam *asm_params(Token **rest, Token *tok) {
  AsmParam head = {0};
  AsmParam *cur = &head;

  while (tok->kind != TK_COLON && tok->kind != TK_COLON2 && tok->kind != TK_RPAREN) {
    if (cur != &head)
      tok = skip_tk(tok, TK_COMMA);

    cur = cur->next = arena_calloc(&ast_arena, sizeof(AsmParam));

    if (consume_tk(&tok, tok, TK_LBRACK)) {
      cur->name = tok;
      tok = skip_tk(tok->next, TK_RBRACK);
    }
    cur->constraint = str_tok(&tok, tok);
    cur->arg = expression(&tok, skip_tk(tok, TK_LPAREN));
    add_type(cur->arg);
    tok = skip_tk(tok, TK_RPAREN);
  }
  *rest = tok;
  return head.next;
}

static Token *asm_clobbers(Token **rest, Token *tok) {
  Token *first = NULL;

  while (tok->kind != TK_COLON && tok->kind != TK_COLON2 && tok->kind != TK_RPAREN) {
    if (!first) {
      first = str_tok(&tok, tok);
      continue;
    }
    tok = skip_tk(tok, TK_COMMA);
    str_tok(&tok, tok);
  }
  *rest = tok;
  return first;
}

static AsmParam *asm_labels(Token **rest, Token *tok) {
  AsmParam head = {0};
  AsmParam *cur = &head;

  while (tok->kind != TK_RPAREN) {
    if (cur != &head)
      tok = skip_tk(tok, TK_COMMA);

    Node *node = new_node(ND_ASM_GOTO, ident_tok(&tok, tok));
    push_goto(node);

    cur = cur->next = arena_calloc(&ast_arena, sizeof(AsmParam));
    cur->arg = node;
  }
  *rest = tok;
  return head.next;
}

static Node *asm_stmt(Token **rest, Token *tok) {
  Node *node = new_node(ND_ASM, tok);
  tok = tok->next;
  bool is_asm_goto = false;

  for (;; tok = tok->next) {
    if (tok->kind == TK_inline || tok->kind == TK_volatile)
      continue;

    if (tok->kind == TK_goto) {
      is_asm_goto = true;
      continue;
    }
    break;
  }
  node->gasm.str_tok = str_tok(&tok, skip_tk(tok, TK_LPAREN));

  for (int colons = 0;;) {
    if (tok->kind == TK_COLON)
      colons += 1;
    else if (tok->kind == TK_COLON2)
      colons += 2;
    else
      break;

    switch (colons) {
    case 1: node->gasm.outputs = asm_params(&tok, tok->next); continue;
    case 2: node->gasm.inputs = asm_params(&tok, tok->next); continue;
    case 3: node->gasm.clobbers = asm_clobbers(&tok, tok->next); continue;
    case 4:
      if (is_asm_goto) {
        node->gasm.labels = asm_labels(&tok, tok->next);
        continue;
      }
    }
    break;
  }
  *rest = skip_tk(tok, TK_RPAREN);
  return node;
}

static LocalLabel *find_local_label(Scope *sc, Token *tok) {
  for (LocalLabel *ll = sc->labels; ll; ll = ll->next)
    if (equal_tok(ll->name, tok))
      return ll;
  return NULL;
}

static void push_goto(Node *node) {
  for (Scope *sc = scope; sc; sc = sc->parent) {
    if (find_local_label(sc, node->tok)) {
      node->lbl.next = sc->gotos;
      sc->gotos = node;
      return;
    }
  }
  node->lbl.next = fnctx->gotos;
  fnctx->gotos = node;

  node->dfr_from = fnctx->defr;
}

static void case_range(Token **rest, Token *tok, Node *sw, Node *case_node) {
  int64_t lo = const_expr(&tok, tok);
  int64_t hi;
  if (consume_tk(&tok, tok, TK_DOT3))
    hi = const_expr(&tok, tok);
  else
    hi = lo;

  Type *ty = sw->ctrl.cond->ty;
  if (ty->size <= 4) {
    if (!ty->is_unsigned)
      lo = (int32_t)lo, hi = (int32_t)hi;
    else
      lo = (uint32_t)lo, hi = (uint32_t)hi;
  }
  if (hi != lo && less_eq(ty, hi, lo))
    error_tok(tok, "empty case range specified");

  for (CaseRange *cr = sw->ctrl.sw_cases; cr; cr = cr->next)
    if ((less_eq(ty, cr->lo, lo) && less_eq(ty, lo, cr->hi)) ||
        (less_eq(ty, lo, cr->lo) && less_eq(ty, cr->lo, hi)))
      error_tok(tok, "duplicated case");

  *rest = skip_tk(tok, TK_COLON);

  // Merge adjacent ranges
  if (opt_optimize) {
    CaseRange *lo_adj = NULL;
    CaseRange *hi_adj = NULL;
    for (CaseRange *cr = sw->ctrl.sw_cases; cr; cr = cr->next) {
      if (cr->label != case_node)
        break;
      if (less_eq(ty, cr->hi, lo) && (uint64_t)cr->hi + 1 == lo)
        lo_adj = cr;
      else if (less_eq(ty, hi, cr->lo) && (uint64_t)hi + 1 == cr->lo)
        hi_adj = cr;
    }

    if (lo_adj && hi_adj) {
      if (lo_adj->next)
        hi_adj->lo = lo_adj->lo, *lo_adj = *lo_adj->next;
      else
        lo_adj->hi = hi_adj->hi, *hi_adj = *hi_adj->next;
      return;
    }
    if (lo_adj) {
      lo_adj->hi = hi;
      return;
    }
    if (hi_adj) {
      hi_adj->lo = lo;
      return;
    }
  }

  CaseRange *cr = arena_malloc(&ast_arena, sizeof(CaseRange));
  cr->label = case_node;
  cr->lo = lo;
  cr->hi = hi;
  cr->next = sw->ctrl.sw_cases;
  sw->ctrl.sw_cases = cr;
}

static Token *label_stmt(Token **rest, Token *tok, Node **stmt) {
  Node *case_node = NULL;

  Token head = {0};
  Token *cur = &head;

  for (;;) {
    if (tok->kind == TK_IDENT && tok->next->kind == TK_COLON) {
      Token *start = tok;
      cur = cur->label_next = tok;
      tok = tok->next->next;

      LocalLabel *ll = NULL;
      for (Scope *sc = scope; sc; sc = sc->parent)
        if ((ll = find_local_label(sc, start)))
          break;

      if (ll) {
        if (ll->label)
          error_tok(start, "duplicated label");
        (*stmt) = (*stmt)->next = ll->label = new_label(ND_LABEL, start);
        continue;
      }

      if (!fnctx->defr_ctx) {
        Node *node = new_label(ND_LABEL, start);
        node->lbl.next = fnctx->labels;
        (*stmt) = (*stmt)->next = fnctx->labels = node;
      }
      continue;
    }

    if (tok->kind == TK_case || tok->kind == TK_default) {
      if (!case_node) {
        (*stmt) = (*stmt)->next = case_node = new_label(ND_CASE, tok);

        JumpContext *ctx = jump_ctx;
        for (; ctx; ctx = ctx->next)
          if (ctx->node->kind == ND_SWITCH)
            break;
        if (!ctx)
          error_tok(tok, "stray case");
        if (jump_ctx->dfr_lvl != fnctx->defr || jump_ctx->dfr_ctx != fnctx->defr_ctx)
          error_tok(tok, "illegal jump");
        case_node->cases.parent_sw = ctx->node;
      }

      if (tok->kind == TK_default) {
        if (case_node->cases.parent_sw->ctrl.sw_default)
          error_tok(tok, "duplicated default");
        case_node->cases.parent_sw->ctrl.sw_default = case_node;

        case_node->kind = ND_DEFAULT;
        tok = skip_tk(tok->next, TK_COLON);
        continue;
      }

      case_range(&tok, tok->next, case_node->cases.parent_sw, case_node);
      continue;
    }
    break;
  }

  *rest = tok;

  cur->label_next = NULL;
  return head.label_next;
}

static Node *secondary_block(Token **rest, Token *tok) {
  if (tok->kind == TK_LCURLY)
    return compound_stmt(rest, tok->next, ND_BLOCK);

  DeferStmt *dfr = enter_stmt_scope();

  Node head = {0};
  Node *cur = &head;

  Token *label_list = label_stmt(&tok, tok, &cur);
  cur->next = stmt(rest, tok, label_list);

  return leave_stmt_scope(dfr, head.next);
}

static void loop_body(Token **rest, Token *tok, Node *node, Token *label_list) {
  JumpContext ctx = {.next = jump_ctx};
  jump_ctx = &ctx;

  ctx.labels = label_list;
  ctx.node = node;
  ctx.dfr_lvl = fnctx->defr;
  ctx.dfr_ctx = fnctx->defr_ctx;

  node->ctrl.then = secondary_block(rest, tok);

  jump_ctx = ctx.next;
}

static JumpContext *resolve_labeled_jump(Token **rest, Token *tok) {
  bool is_cont = tok->kind == TK_continue;

  Token *name = NULL;
  if (tok->next->kind == TK_IDENT)
    name = tok = tok->next;
  *rest = skip_tk(tok->next, TK_SEMI);

  for (JumpContext *ctx = jump_ctx; ctx; ctx = ctx->next) {
    if (is_cont && ctx->node->kind == ND_SWITCH)
      continue;
    if (!name)
      return ctx;
    for (Token *t = ctx->labels; t; t = t->label_next)
      if (equal_tok(t, name))
        return ctx;
  }
  error_tok(tok, "cannot resolve jump");
}

static Node *stmt(Token **rest, Token *tok, Token *label_list) {
  if (tok->kind == TK_return) {
    if (fnctx->defr_ctx)
      error_tok(tok, "return in defer block");

    Node *node = new_node(ND_RETURN, tok);
    node->dfr_from = fnctx->defr;
    if (consume_tk(rest, tok->next, TK_SEMI))
      return node;

    Node *n = expression(&tok, tok->next);
    add_type(n);

    if (fnctx->fn->ty->return_ty->kind != TY_VOID)
      n = assign_cast(fnctx->fn->ty->return_ty, n);

    node->m.lhs = n;
    *rest = skip_tk(tok, TK_SEMI);
    return node;
  }

  if (tok->kind == TK_if) {
    DeferStmt *dfr = enter_stmt_scope();

    Node *node = new_node(ND_IF, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->ctrl.cond = cond_cast(cond_declaration(&tok, tok, TK_RPAREN, 0));
    node->ctrl.then = secondary_block(&tok, tok);
    if (tok->kind == TK_else)
      node->ctrl.els = secondary_block(&tok, tok->next);

    *rest = tok;
    return leave_stmt_scope(dfr, node);
  }

  if (tok->kind == TK_switch) {
    DeferStmt *dfr = enter_stmt_scope();

    Node *node = new_node(ND_SWITCH, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->ctrl.cond = cond_declaration(&tok, tok, TK_RPAREN, 0);

    if (!int_or_trunc_bitint(&node->ctrl.cond, true))
      error_tok(tok, "controlling expression not integer");

    JumpContext ctx = {.next = jump_ctx, .node = node};
    jump_ctx = &ctx;

    ctx.labels = label_list;
    ctx.dfr_lvl = fnctx->defr;
    ctx.dfr_ctx = fnctx->defr_ctx;

    node->ctrl.then = secondary_block(rest, tok);

    jump_ctx = ctx.next;
    return leave_stmt_scope(dfr, node);
  }

  if (tok->kind == TK_for) {
    DeferStmt *dfr = enter_stmt_scope();

    Node *node = new_node(ND_FOR, tok);
    tok = skip_tk(tok->next, TK_LPAREN);

    if (is_typename(tok)) {
      Node *expr = declaration(&tok, tok);
      if (expr)
        node->ctrl.for_init = new_unary(ND_EXPR_STMT, expr, tok);
    } else {
      node->ctrl.for_init = expr_stmt(&tok, tok);
    }

    if (!consume_tk(&tok, tok, TK_SEMI)) {
      node->dfr_dest = fnctx->defr;
      node->ctrl.cond = cond_cast(cond_declaration(&tok, tok, TK_SEMI, 1));
      node->dfr_from = fnctx->defr;
    }

    if (tok->kind != TK_RPAREN)
      node->ctrl.for_inc = expression(&tok, tok);
    tok = skip_tk(tok, TK_RPAREN);

    loop_body(rest, tok, node, label_list);

    return leave_stmt_scope(dfr, node);
  }

  if (tok->kind == TK_while) {
    DeferStmt *dfr = enter_stmt_scope();

    Node *node = new_node(ND_FOR, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->dfr_dest = fnctx->defr;
    node->ctrl.cond = cond_cast(cond_declaration(&tok, tok, TK_RPAREN, 1));
    node->dfr_from = fnctx->defr;

    loop_body(rest, tok, node, label_list);

    return leave_stmt_scope(dfr, node);
  }

  if (tok->kind == TK_do) {
    DeferStmt *dfr = enter_stmt_scope();

    Node *node = new_node(ND_DO, tok);

    loop_body(&tok, tok->next, node, label_list);

    tok = skip_tk(tok, TK_while);
    tok = skip_tk(tok, TK_LPAREN);
    node->ctrl.cond = cond_cast(expression(&tok, tok));
    tok = skip_tk(tok, TK_RPAREN);
    *rest = skip_tk(tok, TK_SEMI);
    return leave_stmt_scope(dfr, node);
  }

  if (tok->kind == TK_asm) {
    Node *node = asm_stmt(&tok, tok);

    enter_tmp_scope();
    prepare_inline_asm(node);
    leave_scope();

    *rest = skip_tk(tok, TK_SEMI);
    return node;
  }

  if (tok->kind == TK_goto) {
    if (tok->next->kind == TK_MUL) {
      // [GNU] `goto *ptr` jumps to the address specified by `ptr`.
      Node *node = new_node(ND_GOTO_EXPR, tok);
      Node *expr = expression(&tok, tok->next->next);
      add_type(expr);
      if (expr->ty->kind != TY_PTR)
        error_tok(node->tok, "expected pointer");
      node->m.lhs = expr;
      *rest = skip_tk(tok, TK_SEMI);
      return node;
    }
    Node *node = new_node(ND_GOTO, ident_tok(&tok, tok->next));
    push_goto(node);

    *rest = skip_tk(tok, TK_SEMI);
    return node;
  }

  if (tok->kind == TK_break || tok->kind == TK_continue) {
    JumpContext *ctx = resolve_labeled_jump(rest, tok);
    if (ctx->dfr_ctx != fnctx->defr_ctx)
      error_tok(tok, "illegal jump");

    Node *node = new_node(tok->kind == TK_continue ? ND_CONT : ND_BREAK, tok);
    node->jmp.parent_loop = ctx->node;
    node->dfr_dest = ctx->dfr_lvl;
    node->dfr_from = fnctx->defr;
    return node;
  }

  if (tok->kind == TK_defer) {
    Token *prev = fnctx->defr_ctx;
    fnctx->defr_ctx = tok;
    Node *node = secondary_block(rest, tok->next);
    add_type(node);
    fnctx->defr_ctx = prev;
    new_defr(DF_DEFER_STMT)->stmt = node;
    return new_node(ND_NULL_STMT, tok);
  }

  if (tok->kind == TK_LCURLY)
    return compound_stmt(rest, tok->next, ND_BLOCK);

  return expr_stmt(rest, tok);
}

static Node *compound_stmt2(Token **rest, Token *tok, NodeKind kind) {
  Node *node = new_node(kind, tok);
  node->dfr_dest = fnctx->defr;

  while (consume_tk(&tok, tok, TK_GNU_label)) {
    bool first = true;
    for (; comma_list(&tok, &tok, TK_SEMI, !first); first = false) {
      LocalLabel *ll = arena_calloc(&ast_arena, sizeof(LocalLabel));
      ll->name = ident_tok(&tok, tok);
      ll->next = scope->labels;
      scope->labels = ll;
    }
  }

  Node head = {0};
  Node *cur = &head;
  Node *result = NULL;
  for (;;) {
    Token *label_list = label_stmt(&tok, tok, &cur);

    if (tok->kind == TK_RCURLY)
      break;
    if (consume_tk(&tok, tok, TK_SEMI))
      continue;
    if (tok->kind == TK_PRAGMA) {
      pragma_pack(&tok, tok);
      continue;
    }

    Node *node;
    if (is_typename(tok)) {
      Node *expr = declaration(&tok, tok);
      if (!expr)
        continue;
      node = new_unary(ND_EXPR_STMT, expr, tok);
    } else {
      node = result = stmt(&tok, tok, label_list);
    }
    cur = cur->next = node;
  }

  if (cur->kind == ND_RETURN || cur->kind == ND_GOTO)
    fnctx->defr = node->dfr_dest;

  node->dfr_from = fnctx->defr;
  fnctx->defr = node->dfr_dest;
  node->blk.local_labels = resolve_local_gotos();
  node->no_label = leave_scope();

  if (kind == ND_STMT_EXPR && result == cur && result->kind == ND_EXPR_STMT) {
    node->blk.result = result;
    add_type(result);
    Type *ty = result->m.lhs->ty;
    if (ty->kind == TY_STRUCT || ty->kind == TY_UNION) {
      Obj *var = new_lvar(ty);
      Node *n = new_binary(ND_ASSIGN, new_var_node(var, tok), result->m.lhs, tok);
      result->m.lhs = new_binary(ND_COMMA, n, new_var_node(var, tok), tok);
    }
  }

  node->blk.body = head.next;
  *rest = tok->next;
  return node;
}

static Node *compound_stmt(Token **rest, Token *tok, NodeKind kind) {
  enter_scope();
  return compound_stmt2(rest, tok, kind);
}

static Node *expr_stmt(Token **rest, Token *tok) {
  if (consume_tk(rest, tok, TK_SEMI))
    return new_node(ND_NULL_STMT, tok);

  Node *n = expression(&tok, tok);
  add_type(n);
  if (n->ty->size < 0 && n->ty->kind != TY_ARRAY)
    error_tok(n->tok, "expression has incomplete type");

  Node *node = new_node(ND_EXPR_STMT, tok);
  node->m.lhs = n;
  *rest = skip_tk(tok, TK_SEMI);
  return node;
}

static Node *expression(Token **rest, Token *tok) {
  Node *node = assign(&tok, tok);

  if (tok->kind == TK_COMMA) {
    node = new_binary(ND_COMMA, node, expression(&tok, tok->next), tok);
    node->is_nonlval = true;
  }
  *rest = tok;
  return node;
}

static int64_t eval_error2(Node *node, const char *fmt, ...) {
  if (eval_recover) {
    *eval_recover = true;
    return 0;
  }
  va_list ap;
  va_start(ap, fmt);
  verror_at_tok(node->tok, fmt, ap);
  va_end(ap);
  cleanup_exit(1);
}

static int64_t eval_error(Node *node) {
  return eval_error2(node, "not a compile-time constant");
}

static bool eval_ctx(Node *node, EvalContext *ctx, int64_t *val) {
  bool failed = false;
  bool *prev = eval_recover;
  eval_recover = &failed;

  int64_t v = eval2(node, ctx);
  if (val)
    *val = v;
  eval_recover = prev;
  return !failed;
}

static bool eval_non_var_ofs(Node *node, int64_t *ofs) {
  if (node->kind == ND_MEMBER || node->kind == ND_DEREF) {
    EvalContext ctx = {.kind = EV_AGGREGATE, .vspec = EV_ARRAY | EV_ATOMIC | EV_VOLATILE};
    if (eval_ctx(node, &ctx, ofs) && !ctx.var)
      return true;
  }
  return false;
}

static Obj *eval_var_ofs(Node *node, int64_t *ofs, EvalVarSpec vspec) {
  if (node->kind == ND_VAR) {
    if (((vspec & EV_VOLATILE) || !(node->ty->qual & Q_VOLATILE)) &&
        ((vspec & EV_ATOMIC) || !(node->ty->qual & Q_ATOMIC))) {
      *ofs = 0;
      return node->m.var;
    }
    return NULL;
  }
  if (node->kind == ND_MEMBER || node->kind == ND_DEREF) {
    int64_t offset;
    EvalContext ctx = {.kind = EV_AGGREGATE, .vspec = vspec};
    if (eval_ctx(node, &ctx, &offset) && ctx.var) {
      *ofs = offset;
      return ctx.var;
    }
  }
  return NULL;
}

static Obj *eval_var(Node *node, int64_t *ofs, bool let_volatile) {
  EvalVarSpec vkind = EV_ARRAY | EV_ATOMIC;
  if (let_volatile)
    vkind |= EV_VOLATILE;
  return eval_var_ofs(node, ofs, vkind);
}

Obj *eval_var_opt(Node *node, int64_t *ofs, bool let_subarray, bool let_atomic) {
  EvalVarSpec vkind = 0;
  if (let_subarray)
    vkind |= EV_ARRAY;
  if (let_atomic)
    vkind |= EV_ATOMIC;
  return eval_var_ofs(node, ofs, vkind);
}

static bool is_static_const_var(Obj *var) {
  return var->constexpr_data ||
         (var->init_data && !var->is_weak && is_const_var(var) && eval_strict != ESM_ICE);
}

static bool is_constexpr_complit(Node *node, Obj **var) {
  if (node->kind == ND_CHAIN && node->m.rhs->kind == ND_VAR) {
    Obj *v = node->m.rhs->m.var;
    if (v->is_compound_lit && v->constexpr_data) {
      *var = v;
      return true;
    }
  }
  return false;
}

static bool is_non_relo_read(Obj *var, int ofs, int read_sz) {
  for (Relocation *rel = var->rel; rel; rel = rel->next) {
    if ((rel->offset + ty_nullptr->size) <= ofs)
      continue;
    if ((ofs + read_sz) <= rel->offset)
      break;
    return false;
  }
  return true;
}

static char *eval_constexpr_data(Node *node) {
  int64_t ofs = 0;
  Obj *var = NULL;

  if (!is_constexpr_complit(node, &var))
    var = eval_var_ofs(node, &ofs, EV_CONSTEXPR);

  if (var && (var->is_string_lit ||
              (is_static_const_var(var) && is_non_relo_read(var, ofs, node->ty->size)))) {
    int32_t access_sz = !is_bitfield(node) ? node->ty->size
                                           : btfld_footprint(node->m.member);

    if (ofs < 0 || (var->ty->size < (ofs + access_sz)))
      return (char *)eval_error2(node, "constexpr access out of bounds");

    char *data = var->init_data ? var->init_data : var->constexpr_data;
    return data + ofs;
  }
  return (char *)eval_error(node);
}

int64_t eval_sign_extend(Type *ty, int64_t val) {
  switch (ty->size) {
  case 1: return ty->is_unsigned ? (uint8_t)val : (int64_t)(int8_t)val;
  case 2: return ty->is_unsigned ? (uint16_t)val : (int64_t)(int16_t)val;
  case 4: return ty->is_unsigned ? (uint32_t)val : (int64_t)(int32_t)val;
  }
  return val;
}

static int64_t eval_cmp(Node *node) {
  Node *lhs = node->m.lhs;
  Node *rhs = node->m.rhs;

  if (lhs->ty->kind == TY_BITINT) {
    BitBuf *lval = eval_bitint(lhs);
    BitBuf *rval = eval_bitint(rhs);
    if (eval_recover && *eval_recover)
      return free(lval), 0;

    int res = eval_bitint_cmp(lhs->ty->bit_cnt, lval, rval, lhs->ty->is_unsigned);
    free(lval), free(rval);

    switch (node->kind) {
    case ND_EQ: return res == 0;
    case ND_NE: return res != 0;
    case ND_LT: return res == 1;
    case ND_LE: return res != 2;
    case ND_GT: return res == 2;
    case ND_GE: return res != 1;
    }
  } else if (is_flonum(lhs->ty)) {
    return eval_double_cmp(node);

  } else if (lhs->ty->is_unsigned) {
    switch (node->kind) {
    case ND_EQ: return (uint64_t)eval(lhs) == (uint64_t)eval(rhs);
    case ND_NE: return (uint64_t)eval(lhs) != (uint64_t)eval(rhs);
    case ND_LT: return (uint64_t)eval(lhs) < (uint64_t)eval(rhs);
    case ND_LE: return (uint64_t)eval(lhs) <= (uint64_t)eval(rhs);
    case ND_GT: return (uint64_t)eval(lhs) > (uint64_t)eval(rhs);
    case ND_GE: return (uint64_t)eval(lhs) >= (uint64_t)eval(rhs);
    }
  } else {
    switch (node->kind) {
    case ND_EQ: return eval(lhs) == eval(rhs);
    case ND_NE: return eval(lhs) != eval(rhs);
    case ND_LT: return eval(lhs) < eval(rhs);
    case ND_LE: return eval(lhs) <= eval(rhs);
    case ND_GT: return eval(lhs) > eval(rhs);
    case ND_GE: return eval(lhs) >= eval(rhs);
    }
  }
  internal_error();
}

static bool eval_static_adr_pair(Node *node, bool *same, int64_t *lofs, int64_t *rofs) {
  EvalContext lctx = {.kind = EV_LABEL};
  if (!(eval_ctx(node->m.lhs, &lctx, lofs) && lctx.var))
    return false;

  EvalContext rctx = {.kind = EV_LABEL};
  if (!(eval_ctx(node->m.rhs, &rctx, rofs) && rctx.var))
    return false;

  if ((*same = lctx.var == rctx.var))
    return true;

  if (!lctx.var->is_definition || !rctx.var->is_definition)
    return false;
  if (lctx.var->is_weak || rctx.var->is_weak)
    return false;
  return true;
}

static bool is_non_ice_cast(Node *node) {
  if (eval_strict != ESM_ICE)
    return false;
  if (is_int_class(node->cast.op->ty))
    return false;
  return !(node->cast.op->kind == ND_NUM &&
           node->cast.op->tok->kind == TK_PP_NUM &&
           !node->cast.is_fpcond);
}

static bool eval_uneval2(Node *node) {
  if (eval_recover && *eval_recover)
    return 0;

  switch (node->kind) {
  case ND_COMMA:
    if (opt_std < STD_C99)
      return eval_error(node);
  case ND_ADD:
  case ND_SUB:
  case ND_MUL:
  case ND_DIV:
  case ND_REM:
  case ND_BITAND:
  case ND_BITOR:
  case ND_BITXOR:
  case ND_SHL:
  case ND_SAR:
  case ND_SHR:
  case ND_EQ:
  case ND_NE:
  case ND_LT:
  case ND_LE:
  case ND_GT:
  case ND_GE:
  case ND_LOGAND:
  case ND_LOGOR:  return eval_uneval2(node->m.lhs) && eval_uneval2(node->m.rhs);
  case ND_POS:
  case ND_NEG:
  case ND_NOT:
  case ND_BITNOT: return eval_uneval2(node->m.lhs);
  case ND_COND:
    return eval_uneval2(node->ctrl.cond) &&
           eval_uneval2(node->ctrl.then) &&
           eval_uneval2(node->ctrl.els);
  case ND_CAST:
    if (is_non_ice_cast(node))
      return eval_error(node);
    return eval_uneval2(node->cast.op);
  case ND_NUM: {
    return true;
  }
  }
  return eval_error(node);
}

static void eval_uneval(Node *node) {
  if (eval_strict == ESM_ICE)
    eval_uneval2(node);
}

static int64_t eval(Node *node) {
  return eval2(node, &(EvalContext){.kind = EV_CONST});
}

static int64_t eval2(Node *node, EvalContext *ctx) {
  if (eval_recover && *eval_recover)
    return 0;

  Type *ty = node->ty;
  Node *lhs = node->m.lhs;
  Node *rhs = node->m.rhs;

  switch (node->kind) {
  case ND_ADD: return eval_sign_extend(ty, (uint64_t)eval2(lhs, ctx) + eval2(rhs, ctx));
  case ND_SUB: {
    if (eval_strict != ESM_ICE && lhs->ty == ty_ptrdiff_t && rhs->ty == ty_ptrdiff_t) {
      bool same;
      int64_t lofs, rofs;
      if (eval_static_adr_pair(node, &same, &lofs, &rofs))
        return same ? lofs - rofs : eval_error(node);
    }
    return eval_sign_extend(ty, (uint64_t)eval2(lhs, ctx) - eval(rhs));
  }
  case ND_MUL: return eval_sign_extend(ty, (uint64_t)eval(lhs) * eval(rhs));
  case ND_DIV: {
    int64_t lval = eval(lhs);
    int64_t rval = eval(rhs);
    if (!rval)
      return eval_error2(rhs, "division by zero during constant evaluation");
    if (ty->is_unsigned)
      return (uint64_t)lval / rval;
    if (rval == -1 && (lval == INT64_MIN || (lval == INT32_MIN && ty->size == 4)))
      return eval_strict ? eval_error(node) : lval;
    return lval / rval;
  }
  case ND_REM: {
    int64_t lval = eval(lhs);
    int64_t rval = eval(rhs);
    if (!rval)
      return eval_error2(rhs, "remainder by zero during constant evaluation");
    if (ty->is_unsigned)
      return (uint64_t)lval % rval;
    if (rval == -1 && (lval == INT64_MIN || (lval == INT32_MIN && ty->size == 4)))
      return eval_strict ? eval_error(node) : 0;
    return lval % rval;
  }
  case ND_POS:    return eval(lhs);
  case ND_NEG:    return eval_sign_extend(ty, -(uint64_t)eval(lhs));
  case ND_BITAND: return eval(lhs) & eval(rhs);
  case ND_BITOR:  return eval(lhs) | eval(rhs);
  case ND_BITXOR: return eval(lhs) ^ eval(rhs);
  case ND_SHL: {
    int64_t lval = eval(lhs);
    uint64_t rval = eval(rhs);
    if (rval >= ty->size * 8)
      return eval_strict ? eval_error(node) : 0;
    return eval_sign_extend(ty, (uint64_t)lval << rval);
  }
  case ND_SHR: {
    int64_t lval = eval(lhs);
    uint64_t rval = eval(rhs);
    if (rval >= ty->size * 8)
      return eval_strict ? eval_error(node) : 0;
    if (ty->size == 4)
      return (uint32_t)lval >> rval;
    return (uint64_t)lval >> rval;
  }
  case ND_SAR: {
    int64_t lval = eval(lhs);
    uint64_t rval = eval(rhs);
    if (rval >= ty->size * 8)
      return eval_strict ? eval_error(node) : 0;
    if (ty->size == 4)
      return (int32_t)lval >> rval;
    return lval >> rval;
  }
  case ND_EQ:
  case ND_NE:
    if (eval_strict != ESM_ICE && lhs->ty->kind == TY_PTR) {
      bool same;
      int64_t lofs, rofs;
      if (eval_static_adr_pair(node, &same, &lofs, &rofs))
        return (same && lofs == rofs) ^ (node->kind == ND_NE);
    }
  case ND_LT:
  case ND_LE:
  case ND_GT:
  case ND_GE:     return eval_cmp(node);
  case ND_NOT:    return !eval(lhs);
  case ND_BITNOT: return eval_sign_extend(ty, ~eval(lhs));
  case ND_LOGAND: return eval(lhs) ? eval(rhs) : (eval_uneval(rhs), 0);
  case ND_LOGOR:  return eval(lhs) ? (eval_uneval(rhs), 1) : eval(rhs);
  case ND_COND:
    return eval(node->ctrl.cond)
             ? (eval_uneval(node->ctrl.els), eval2(node->ctrl.then, ctx))
             : (eval_uneval(node->ctrl.then), eval2(node->ctrl.els, ctx));
  case ND_CAST: {
    Node *op = node->cast.op;

    if (is_non_ice_cast(node))
      return eval_error(node);

    if (op->ty->kind == TY_BITINT) {
      BitBuf *data = eval_bitint(op);
      if (eval_recover && *eval_recover)
        return 0;

      if (ty->kind == TY_BOOL) {
        bool res = eval_bitint_to_bool(op->ty->bit_cnt, data);
        free(data);
        return res;
      }
      int64_t ival = data->as64;
      free(data);
      if (op->ty->bit_cnt < ty->size * 8) {
        int shft = 64 - op->ty->bit_cnt;
        if (op->ty->is_unsigned)
          ival = ((uint64_t)ival << shft) >> shft;
        else
          ival = (int64_t)((uint64_t)ival << shft) >> shft;
      }
      return eval_sign_extend(ty, ival);
    }

    if (is_flonum(op->ty))
      return eval_fp_int_cast(node);

    if (ty->kind == TY_BOOL) {
      Node *n = op;
      while (n->kind == ND_CAST &&
             n->ty->size == 8 &&
             (n->ty->kind == TY_PTR || is_integer(n->ty)))
        n = n->cast.op;

      Obj *var = NULL;
      if (n->kind == ND_ADDR && n->m.lhs->kind == ND_VAR)
        var = n->m.lhs->m.var;
      else if (n->kind == ND_VAR && is_decay_ty(n->ty))
        var = n->m.var;

      if (var && !var->is_weak)
        return 1;
    }

    int64_t val = eval2(op, ctx);
    if (ty->kind == TY_BOOL)
      return !!val;
    if (is_integer(ty))
      return eval_sign_extend(ty, val);
    return val;
  }
  case ND_NUM: return node->num.val;
  }

  if (ctx->kind == EV_AGGREGATE) {
    if (((ty->qual & Q_ATOMIC) && !(ctx->vspec & EV_ATOMIC)) ||
        ((ty->qual & Q_VOLATILE) && !(ctx->vspec & EV_VOLATILE)))
      return eval_error(node);

    if (node->kind == ND_DEREF) {
      ctx->deref_cnt++;
      return eval2(lhs, ctx);
    }

    if (node->kind == ND_ADDR && ctx->deref_cnt > 0) {
      ctx->deref_cnt--;
      return eval2(lhs, ctx);
    }

    for (Type *t = ty; t && t->kind == TY_ARRAY; t = t->base)
      ctx->deref_cnt--;

    if (ctx->deref_cnt < 0) {
      if (!(ctx->vspec & EV_ARRAY))
        return eval_error(node);
      ctx->vspec -= EV_ARRAY;
      ctx->deref_cnt = 0;
    }

    bool is_agg = ty->kind == TY_ARRAY || ty->kind == TY_STRUCT || ty->kind == TY_UNION;

    if (node->kind == ND_MEMBER && (!ctx->deref_cnt || is_agg))
      return eval2(lhs, ctx) + node->m.member->offset;

    if (!ctx->var) {
      if (node->kind == ND_VAR && (!ctx->deref_cnt && is_agg)) {
        ctx->var = node->m.var;
        return 0;
      }
      if ((ctx->vspec & EV_CONSTEXPR) && is_constexpr_complit(node, &ctx->var))
        return 0;
    }
  }

  if (ctx->kind == EV_LABEL) {
    if (node->kind == ND_LABEL_VAL) {
      if (!ctx->label && !(fnctx && fnctx->defr_ctx)) {
        ctx->label = node;
        return 0;
      }
      return eval_error(node);
    }
    if (!ctx->var) {
      int64_t ofs;
      Obj *var = NULL;
      if (node->kind == ND_ADDR)
        var = eval_var(lhs, &ofs, true);
      else if (node->ty->kind == TY_ARRAY || node->ty->kind == TY_FUNC)
        var = eval_var(node, &ofs, true);

      if (var && var->kind == OBJ_GLOBAL) {
        ctx->var = var;
        return ofs;
      }
    }
    return eval(node);
  }

  if (ctx->kind == EV_CONST) {
    int64_t ofs;
    if (node->kind == ND_ADDR) {
      if (eval_non_var_ofs(lhs, &ofs))
        return ofs;
    } else if (node->ty->kind == TY_ARRAY) {
      if (eval_non_var_ofs(node, &ofs))
        return ofs;
    }
    if (is_integer(ty) || ty->kind == TY_PTR || ty->kind == TY_NULLPTR) {
      char *data = eval_constexpr_data(node);
      if (data) {
        if (!is_bitfield(node))
          return eval_sign_extend(ty, read_buf(data, ty->size));

        Member *mem = node->m.member;
        uint64_t val = 0;
        if (mem->is_aligned_bitfield) {
          val = read_buf(data, btfld_footprint_p2(mem) / 8);
          val <<= 64 - mem->bit_width - mem->bit_offset;
        } else {
          int pofs = btfld_footprint(mem) - 1;
          for (int start = pofs; pofs >= !!mem->bit_offset; pofs--) {
            if (pofs != start)
              val <<= 8;
            val |= (uint8_t)data[pofs];
          }
          if (mem->bit_offset) {
            val <<= 8 - mem->bit_offset;
            val |= (uint8_t)*data >> mem->bit_offset;
          }
          val <<= 64 - mem->bit_width;
        }
        if (ty->is_unsigned)
          return (uint64_t)val >> (64 - mem->bit_width);
        return (int64_t)val >> (64 - mem->bit_width);
      }
    }
  }
  return eval_error(node);
}

void chk_bitint_within_64bit(BitBuf *data, Type *ty, Token *tok) {
  clean_bitint(data, ty);

  int64_t cnt = bitint_buffer_size(ty) / 8;

  uint64_t chunk;
  if (!ty->is_unsigned && ((int64_t)(&data->as64)[cnt - 1] < 0))
    chunk = -1;
  else
    chunk = 0;

  for (int64_t i = 1; i < cnt; i++)
    if (chunk != (&data->as64)[i])
      error_tok(tok, "_BitInt constant out of range");
}

static bool int_or_trunc_bitint(Node **node, bool chk_narrow) {
  add_type(*node);

  if (is_integer((*node)->ty))
    return true;

  if ((*node)->ty->kind == TY_BITINT) {
    if (chk_narrow && (*node)->ty->bit_cnt > 64) {
      BitBuf *data = NULL;
      if (!is_const_bitint(*node, &data))
        error_tok((*node)->tok, "large _BitInt unsupported here");

      chk_bitint_within_64bit(data, (*node)->ty, (*node)->tok);
      free(data);
    }
    if ((*node)->ty->is_unsigned)
      *node = new_cast(*node, enum_ty[ETY_U64]);
    else
      *node = new_cast(*node, enum_ty[ETY_I64]);
    return true;
  }
  return false;
}

bool is_const_expr(Node *node, int64_t *val) {
  add_type(node);
  bool failed = false;
  bool *prev = eval_recover;
  eval_recover = &failed;

  int64_t v = eval(node);
  if (val)
    *val = v;
  eval_recover = prev;
  return !failed;
}

static bool is_const_expr_strict(Node *node, int64_t *val) {
  bool prv = eval_strict;
  eval_strict = eval_strictmode;

  bool res = is_const_expr(node, val);

  eval_strict = prv;
  return res;
}

bool is_const_fp(Node *node, FPVal *fval) {
  bool failed = false;
  bool *prev = eval_recover;
  eval_recover = &failed;

  eval_fp(node, fval);

  eval_recover = prev;
  return !failed;
}

static bool is_const_bitint(Node *node, BitBuf **result) {
  bool failed = false;
  bool *prev = eval_recover;
  eval_recover = &failed;

  BitBuf *data = eval_bitint(node);

  eval_recover = prev;

  if (result && !failed)
    *result = data;
  else
    free(data);
  return !failed;
}

static bool is_const_bitint_strict(Node *node, BitBuf **result) {
  bool prv = eval_strict;
  eval_strict = eval_strictmode;

  bool res = is_const_bitint(node, result);

  eval_strict = prv;
  return res;
}

bool is_null_ptr_constant(Node *node) {
  if (node->ty->kind == TY_NULLPTR)
    return true;

  if (node->kind == ND_CAST &&
      node->ty->kind == TY_PTR &&
      node->ty->base->kind == TY_VOID &&
      !node->ty->base->qual)
    node = node->cast.op;

  if (node->ty->kind == TY_BITINT) {
    BitBuf *val = NULL;
    if (is_const_bitint_strict(node, &val)) {
      bool res = eval_bitint_to_bool(node->ty->bit_cnt, val);
      free(val);
      return !res;
    }
    return false;
  }

  int64_t val;
  return is_integer(node->ty) && is_const_expr_strict(node, &val) && val == 0;
}

static void eval_static_assert(Token **rest, Token *tok) {
  EvalScope prv_evsc = eval_scope;
  eval_scope = EVCTX_CONST;

  Node *node = conditional(&tok, skip_tk(tok, TK_LPAREN));
  add_type(node);

  bool res;
  if (is_integer(node->ty)) {
    res = eval(node);
  } else if (node->ty->kind == TY_BITINT) {
    BitBuf *val = eval_bitint(node);
    res = eval_bitint_to_bool(node->ty->bit_cnt, val);
    free(val);
  } else {
    error_tok(tok, "static_assert argument not integer");
  }

  eval_scope = prv_evsc;

  if (!res)
    error_tok(tok, "static assertion failed");

  if (tok->kind == TK_COMMA) {
    if (tok->next->kind != TK_STR)
      error_tok(tok, "expected string literal");
    tok = tok->next->next;
  }
  *rest = skip_tk(tok, TK_RPAREN);
}

static int64_t const_expr2(Token **rest, Token *tok, Type **ty) {
  EvalScope prv_evsc = eval_scope;
  eval_scope = EVCTX_CONST;

  Node *node = conditional(rest, tok);
  add_type(node);
  if (ty)
    *ty = node->ty;

  int64_t val;
  if (is_integer(node->ty)) {
    val = eval(node);
  } else if (node->ty->kind == TY_BITINT) {
    BitBuf *data = eval_bitint(node);
    chk_bitint_within_64bit(data, node->ty, node->tok);
    val = data->as64;
    free(data);
  } else {
    error_tok(node->tok, "expression not integer");
  }
  eval_scope = prv_evsc;
  return val;
}

int64_t const_expr(Token **rest, Token *tok) {
  return const_expr2(rest, tok, NULL);
}

static int64_t align_expr(Token **rest, Token *tok) {
  int64_t val = const_expr(rest, tok);
  if (!is_pow_of_two(val))
    error_tok(tok, "alignment not power of two");
  return val;
}

static long_double_t eval_fp_cast(long_double_t fval, Type *ty) {
  switch (ty->kind) {
  case TY_FLOAT:   return (float)fval;
  case TY_DOUBLE:  return (double)fval;
  case TY_LDOUBLE: return fval;
  }
  internal_error();
}

static void build_math_constant(Node *node, FPVal *fval) {
  switch (node->num.constant) {
  case MATH_CONSTANT_NANF:  fval->chunk[0] = 0x7FC00000; return;
  case MATH_CONSTANT_INFF:  fval->chunk[0] = 0x7F800000; return;
  case MATH_CONSTANT_NANSF: fval->chunk[0] = 0x7FA00000; return;
  case MATH_CONSTANT_NANS:  fval->chunk[0] = 0x7FF4000000000000; return;
  case MATH_CONSTANT_NANSL:
    fval->chunk[0] = 0xA000000000000000;
    fval->chunk[1] = 0x7FFF;
    return;
  }
  internal_error();
}

void eval_fp(Node *node, FPVal *fval) {
  while (node->kind == ND_CAST && node->ty->kind == node->cast.op->ty->kind)
    node = node->cast.op;

  if (node->kind == ND_NUM && node->num.constant) {
    if (fval)
      build_math_constant(node, fval);
    return;
  }

  long_double_t v = eval_double(node);
  if (fval) {
    switch (node->ty->kind) {
    case TY_FLOAT:   fval->f = (float)v; return;
    case TY_DOUBLE:  fval->d = (double)v; return;
    case TY_LDOUBLE: fval->ld = v; return;
    }
    internal_error();
  }
}

static void eval_save_fenv(fenv_t *state) {
  if (eval_scope != EVCTX_SINIT)
    feholdexcept(state);
}

static bool eval_restore_fenv(fenv_t *prv) {
  if (eval_scope != EVCTX_SINIT) {
    int fail;
    if (eval_scope == EVCTX_CONST || eval_strict)
      fail = fetestexcept(FE_INVALID | FE_OVERFLOW);
    else
      fail = fetestexcept(FE_ALL_EXCEPT);

    fesetenv(prv);
    return fail;
  }
  return 0;
}

static int64_t eval_fp_int_cast(Node *node) {
  fenv_t prv;
  eval_save_fenv(&prv);

  long_double_t fval = eval_double2(node->cast.op);

  BitBuf val;
  if (node->ty->kind == TY_BOOL)
    val.as64 = !!fval;
  else
    eval_bitint_fromf80(node->ty->size * 8, &val, node->ty->is_unsigned, fval);

  if (eval_restore_fenv(&prv))
    return eval_error(node);
  return val.as64;
}

static BitBuf *eval_fp_bitint_cast(Node *node) {
  fenv_t prv;
  eval_save_fenv(&prv);

  long_double_t fval = eval_double2(node->cast.op);

  BitBuf *val = malloc(bitint_buffer_size(node->ty));
  switch (node->cast.op->ty->kind) {
  case TY_FLOAT:
    eval_bitint_fromf32(node->ty->bit_cnt, val, node->ty->is_unsigned, fval);
    break;
  case TY_DOUBLE:
    eval_bitint_fromf64(node->ty->bit_cnt, val, node->ty->is_unsigned, fval);
    break;
  case TY_LDOUBLE:
    eval_bitint_fromf80(node->ty->bit_cnt, val, node->ty->is_unsigned, fval);
    break;
  default: internal_error();
  }

  if (eval_restore_fenv(&prv))
    return free(val), (void *)eval_error(node);
  return val;
}

static bool eval_double_cmp(Node *node) {
  fenv_t prv;
  eval_save_fenv(&prv);

  long_double_t lval = eval_double2(node->m.lhs);
  long_double_t rval = eval_double2(node->m.rhs);

  bool res;
  switch (node->kind) {
  case ND_EQ: res = lval == rval; break;
  case ND_NE: res = lval != rval; break;
  case ND_LT: res = lval < rval; break;
  case ND_LE: res = lval <= rval; break;
  case ND_GT: res = lval > rval; break;
  case ND_GE: res = lval >= rval; break;
  default:    internal_error();
  }

  if (eval_restore_fenv(&prv))
    return eval_error(node);
  return res;
}

static long_double_t eval_double(Node *node) {
  fenv_t prv;
  eval_save_fenv(&prv);

  long_double_t val = eval_double2(node);

  if (eval_restore_fenv(&prv))
    return eval_error(node);
  return val;
}

static long_double_t eval_double2(Node *node) {
  if (eval_recover && *eval_recover)
    return 0;

  Type *ty = node->ty;
  Node *lhs = node->m.lhs;
  Node *rhs = node->m.rhs;

  switch (node->kind) {
  case ND_ADD: return eval_fp_cast(eval_double2(lhs) + eval_double2(rhs), ty);
  case ND_SUB: return eval_fp_cast(eval_double2(lhs) - eval_double2(rhs), ty);
  case ND_MUL: return eval_fp_cast(eval_double2(lhs) * eval_double2(rhs), ty);
  case ND_DIV: return eval_fp_cast(eval_double2(lhs) / eval_double2(rhs), ty);
  case ND_POS: return eval_double2(lhs);
  case ND_NEG: return -eval_double2(lhs);
  case ND_COND:
    return eval(node->ctrl.cond) ? eval_double2(node->ctrl.then)
                                 : eval_double2(node->ctrl.els);
  case ND_CAST: {
    Node *op = node->cast.op;

    if (is_flonum(op->ty))
      return eval_fp_cast(eval_double2(op), ty);

    if (is_integer(op->ty)) {
      int64_t val = eval(op);
      if (op->ty->size == 8 && op->ty->is_unsigned)
        return eval_fp_cast((uint64_t)val, ty);
      return eval_fp_cast(val, ty);
    }

    if (op->ty->kind == TY_BITINT) {
      BitBuf *val = eval_bitint(op);
      if (eval_recover && *eval_recover)
        return 0;

      long_double_t fval;
      switch (ty->kind) {
      case TY_FLOAT:
        fval = eval_bitint_tof32(op->ty->bit_cnt, val, op->ty->is_unsigned);
        break;
      case TY_DOUBLE:
        fval = eval_bitint_tof64(op->ty->bit_cnt, val, op->ty->is_unsigned);
        break;
      case TY_LDOUBLE:
        fval = eval_bitint_tof80(op->ty->bit_cnt, val, op->ty->is_unsigned);
        break;
      default: internal_error();
      }
      free(val);
      return fval;
    }

    internal_error();
  }
  case ND_NUM:
    if (node->num.constant) {
      FPVal fval = {0};
      build_math_constant(node, &fval);

      switch (node->ty->kind) {
      case TY_FLOAT:   return fval.f;
      case TY_DOUBLE:  return fval.d;
      case TY_LDOUBLE: return fval.ld;
      }
      internal_error();
    }
    return node->num.fval;
  }

  char *data = eval_constexpr_data(node);
  if (data)
    return read_double_buf(data, ty);

  return eval_error(node);
}

static BitBuf *eval_bitint(Node *node) {
  if (eval_recover && *eval_recover)
    return NULL;

  Type *ty = node->ty;
  Node *lhs = node->m.lhs;
  Node *rhs = node->m.rhs;

  switch (node->kind) {
  case ND_BITAND:
  case ND_BITOR:
  case ND_BITXOR:
  case ND_ADD:
  case ND_SUB:
  case ND_MUL:
  case ND_DIV:
  case ND_REM: {
    BitBuf *lval = eval_bitint(lhs);
    BitBuf *rval = eval_bitint(rhs);
    if (eval_recover && *eval_recover)
      return free(lval), NULL;

    switch (node->kind) {
    case ND_BITAND: eval_bitint_bitand(ty->bit_cnt, lval, rval); break;
    case ND_BITOR:  eval_bitint_bitor(ty->bit_cnt, lval, rval); break;
    case ND_BITXOR: eval_bitint_bitxor(ty->bit_cnt, lval, rval); break;
    case ND_ADD:    eval_bitint_add(ty->bit_cnt, lval, rval); break;
    case ND_SUB:    eval_bitint_sub(ty->bit_cnt, lval, rval); break;
    case ND_MUL:    eval_bitint_mul(ty->bit_cnt, lval, rval); break;
    case ND_DIV:
    case ND_REM: {
      bool res = eval_bitint_to_bool(ty->bit_cnt, rval);
      if (!res) {
        free(lval), free(rval);
        return (void *)eval_error2(node, "division by zero during constant evaluation");
      }
      eval_bitint_div(ty->bit_cnt, lval, rval, ty->is_unsigned, node->kind == ND_DIV);
      break;
    }
    }
    return free(lval), rval;
  }
  case ND_SHL:
  case ND_SHR:
  case ND_SAR: {
    BitBuf *val = eval_bitint(lhs);
    uint64_t amount = eval(rhs);
    if (eval_recover && *eval_recover)
      return free(val), NULL;

    if (amount >= ty->bit_cnt)
      return free(val), (void *)eval_error2(rhs, "invalid shift amount");

    if (node->kind == ND_SHL)
      eval_bitint_shl(ty->bit_cnt, val, val, amount);
    else
      eval_bitint_shr(ty->bit_cnt, val, val, amount, ty->is_unsigned);
    return val;
  }
  case ND_BITNOT:
  case ND_POS:
  case ND_NEG: {
    BitBuf *val = eval_bitint(lhs);
    if (eval_recover && *eval_recover)
      return NULL;

    switch (node->kind) {
    case ND_BITNOT: eval_bitint_bitnot(ty->bit_cnt, val); break;
    case ND_NEG:    eval_bitint_neg(ty->bit_cnt, val); break;
    }
    return val;
  }
  case ND_COND:
    return eval(node->ctrl.cond)
             ? (eval_uneval(node->ctrl.els), eval_bitint(node->ctrl.then))
             : (eval_uneval(node->ctrl.then), eval_bitint(node->ctrl.els));
  case ND_CAST: {
    Node *op = node->cast.op;

    if (is_non_ice_cast(node))
      return (void *)eval_error(node);

    if (op->ty->kind == TY_BITINT) {
      BitBuf *val = eval_bitint(op);
      if (eval_recover && *eval_recover)
        return NULL;

      val = realloc(val, bitint_buffer_size(ty));
      if (ty->bit_cnt > op->ty->bit_cnt)
        eval_bitint_sign_ext(op->ty->bit_cnt, val, ty->bit_cnt, op->ty->is_unsigned);
      return val;
    }

    if (is_integer(op->ty)) {
      BitBuf *val = malloc(bitint_buffer_size(ty));
      val->as64 = eval(op);

      if (ty->bit_cnt > op->ty->size * 8)
        eval_bitint_sign_ext(op->ty->size * 8, val, ty->bit_cnt, op->ty->is_unsigned);
      return val;
    }

    if (is_flonum(op->ty))
      return eval_fp_bitint_cast(node);

    internal_error();
  }
  case ND_NUM: {
    BitBuf *val = malloc(bitint_buffer_size(ty));
    memcpy(val, node->num.bitint_data, ty->size);
    return val;
  }
  }

  char *data = eval_constexpr_data(node);
  if (data) {
    BitBuf *val = malloc(bitint_buffer_size(ty));
    if (is_bitfield(node)) {
      memcpy(val, data, btfld_footprint(node->m.member));
      eval_bitint_bitfield_load(ty->bit_cnt, val, val, node->m.member->bit_width,
                                node->m.member->bit_offset, ty->is_unsigned);
      return val;
    }
    memcpy(val, data, ty->size);
    return val;
  }

  return (void *)eval_error(node);
}

static void clean_bitint(BitBuf *val, Type *ty) {
  if (ty->bit_cnt % 64)
    eval_bitint_sign_ext(ty->bit_cnt, val, ty->size * 8, ty->is_unsigned);
}

static Node *atomic_op(NodeKind kind, Node *lhs, Node *rhs, Token *tok, bool return_old) {
  // ({
  //   T *addr = &obj; T old = *addr; T new;
  //   do {
  //    new = old op val;
  //   } while (!atomic_compare_exchange_strong(addr, &old, new));
  //
  //   return_old ? old : new;
  // })
  Node head = {0};
  Node *cur = &head;

  add_type(lhs);
  add_type(rhs);
  Obj *addr = new_lvar(pointer_to(lhs->ty));
  Obj *val = new_lvar(rhs->ty);
  Obj *old = new_lvar(lhs->ty);
  Obj *new = new_lvar(lhs->ty);

  cur = cur->next = new_unary(ND_EXPR_STMT,
                              new_binary(ND_ASSIGN, new_var_node(addr, tok),
                                         new_unary(ND_ADDR, lhs, tok), tok),
                              tok);

  cur = cur->next = new_unary(ND_EXPR_STMT,
                              new_binary(ND_ASSIGN, new_var_node(val, tok), rhs, tok), tok);

  cur = cur->next = new_unary(ND_EXPR_STMT,
                              new_binary(ND_ASSIGN, new_var_node(old, tok),
                                         new_unary(ND_DEREF, new_var_node(addr, tok), tok),
                                         tok),
                              tok);

  Node *loop = new_node(ND_DO, tok);
  loop->ctrl.then = new_unary(ND_EXPR_STMT,
                              new_binary(ND_ASSIGN, new_var_node(new, tok),
                                         new_binary(kind, new_var_node(old, tok),
                                                    new_var_node(val, tok), tok),
                                         tok),
                              tok);

  Node *cas = new_node(ND_CAS, tok);
  cas->cas.addr = new_var_node(addr, tok);
  cas->cas.old_val = new_unary(ND_ADDR, new_var_node(old, tok), tok);
  cas->cas.new_val = new_var_node(new, tok);

  loop->ctrl.cond = new_unary(ND_NOT, cas, tok);
  cur = cur->next = loop;

  if (return_old)
    cur = cur->next = new_unary(ND_EXPR_STMT, new_var_node(old, tok), tok);
  else
    cur = cur->next = new_unary(ND_EXPR_STMT, new_var_node(new, tok), tok);

  Node *node = new_node(ND_STMT_EXPR, tok);
  node->blk.body = head.next;
  node->blk.result = cur;
  return node;
}

static Node *nonvoid_ptr(Token **rest, Token *tok) {
  Node *node = assign(rest, tok);
  ptr_convert(&node);
  if (!node->ty->base || node->ty->base->kind == TY_VOID)
    error_tok(tok, "expected pointer to non-void type");
  return node;
}

static Node *atomic_builtin_op(Token **rest, Token *tok, bool return_old) {
  Token *start = tok;
  tok = skip_tk(tok->next, TK_LPAREN);
  Node *obj = new_unary(ND_DEREF, nonvoid_ptr(&tok, tok), start);
  tok = skip_tk(tok, TK_COMMA);
  Node *val = assign(&tok, tok);
  if (consume_tk(&tok, tok, TK_COMMA))
    ident_tok(&tok, tok);
  *rest = skip_tk(tok, TK_RPAREN);

  const char *loc = start->loc + 23;
  int len = start->len - 23;

  NodeKind kind;
  if (equal_substr(loc, len, "add") && addsub_overload(&obj, &val))
    kind = ND_ADD;
  else if (equal_substr(loc, len, "sub") && addsub_overload(&obj, &val))
    kind = ND_SUB;
  else if (equal_substr(loc, len, "and"))
    kind = ND_BITAND;
  else if (equal_substr(loc, len, "or"))
    kind = ND_BITOR;
  else if (equal_substr(loc, len, "xor"))
    kind = ND_BITXOR;
  else
    error_tok(start, "unsupported atomic op");

  return atomic_op(kind, obj, val, start, return_old);
}

static Node *arith_assign(NodeKind kind, Node *lhs, Node *rhs, Token *tok) {
  if (lhs->ty->qual & Q_ATOMIC) {
    Node *node = atomic_op(kind, lhs, rhs, tok, false);
    node->is_nonlval = true;
    return node;
  }
  Node *node = new_binary(ND_ARITH_ASSIGN, lhs, rhs, tok);
  node->arith_kind = kind;
  node->is_nonlval = true;
  return node;
}

static Node *arith_assign_addsub(NodeKind kind, Node *lhs, Node *rhs, Token *tok) {
  if (!addsub_overload(&lhs, &rhs))
    error_tok(rhs->tok, "invalid operand");

  return arith_assign(kind, lhs, rhs, tok);
}

static Node *new_inc_dec(Node *lhs, Token *tok, int addend) {
  if (opt_optimize &&
      !(lhs->ty->qual & Q_ATOMIC) &&
      lhs->ty->kind != TY_BOOL &&
      !is_bitfield(lhs) &&
      !is_flonum(lhs->ty)) {
    Type *ty = lhs->ty;
    Node *node = arith_assign_addsub(ND_ADD, lhs, new_num(addend, tok), tok);
    return new_cast(new_add(node, new_num(-addend, tok), tok), ty);
  }

  Node *rhs = new_num(addend, tok);
  if (!addsub_overload(&lhs, &rhs))
    error_tok(tok, "invalid operand");

  if (lhs->ty->qual & Q_ATOMIC)
    return atomic_op(ND_ADD, lhs, rhs, tok, true);

  return new_binary(ND_POST_INCDEC, lhs, rhs, tok);
}

static void chk_assignable(Node *node) {
  add_type(node);
  if (node->is_nonlval ||
      (node->ty->qual & Q_CONST) ||
      node->ty->has_const_member ||
      is_decay_ty(node->ty))
    error_tok(node->tok, "operand unassignable");
}

static Node *assign(Token **rest, Token *tok) {
  Node *node = conditional(&tok, tok);

  TokenKind tk = tok->kind;
  if (TK_EQ <= tk && tk <= TK_RANGLE2_EQ) {
    chk_assignable(node);

    Node *rhs = assign(rest, tok->next);

    switch (tk) {
    case TK_EQ:
      // Convert A = B to (tmp = B, atomic_exchange(&A, tmp), tmp)
      if (node->ty->qual & Q_ATOMIC) {
        Node *tmp = new_var_node(new_lvar(node->ty->origin), tok);
        Node *expr = new_binary(ND_ASSIGN, tmp, rhs, tok);
        chain_expr(&expr, new_binary(ND_EXCH, new_unary(ND_ADDR, node, tok), tmp, tok));
        chain_expr(&expr, tmp);
        expr->is_nonlval = true;
        return expr;
      }

      node = new_binary(ND_ASSIGN, node, rhs, tok);
      node->is_nonlval = true;
      return node;
    case TK_ADD_EQ:     return arith_assign_addsub(ND_ADD, node, rhs, tok);
    case TK_SUB_EQ:     return arith_assign_addsub(ND_SUB, node, rhs, tok);
    case TK_MUL_EQ:     return arith_assign(ND_MUL, node, rhs, tok);
    case TK_DIV_EQ:     return arith_assign(ND_DIV, node, rhs, tok);
    case TK_REM_EQ:     return arith_assign(ND_REM, node, rhs, tok);
    case TK_AND_EQ:     return arith_assign(ND_BITAND, node, rhs, tok);
    case TK_OR_EQ:      return arith_assign(ND_BITOR, node, rhs, tok);
    case TK_XOR_EQ:     return arith_assign(ND_BITXOR, node, rhs, tok);
    case TK_LANGLE2_EQ: return arith_assign(ND_SHL, node, rhs, tok);
    case TK_RANGLE2_EQ:
      return arith_assign(node->ty->is_unsigned ? ND_SHR : ND_SAR, node, rhs, tok);
    }
    internal_error();
  }

  *rest = tok;
  return node;
}

static Node *vla_cond_result_len2(Type *ty) {
  if (!ty->vla_len_expr)
    return NULL;
  return vla_count(ty, ty->vla_len_expr->tok);
}

Type *vla_cond_result_len(Type *ty1, Type *ty2, Type *base, Node **cond, Obj **cond_var) {
  if (eval_scope != EVCTX_LOCAL)
    return vla_of(base, new_unknown(ty_size_t, (*cond)->tok), 0);

  Node *len1 = vla_cond_result_len2(ty1);
  Node *len2 = vla_cond_result_len2(ty2);

  if (!len1 + !len2 == 1)
    return vla_of(base, len1 ? len1 : len2, 0);

  if (!*cond_var) {
    int64_t val;
    if (is_const_expr(*cond, &val))
      return vla_of(base, val ? len1 : len2, 0);

    *cond_var = new_lvar2(ty_bool, base_scope());
    *cond = new_binary(ND_ASSIGN, new_var_node(*cond_var, (*cond)->tok), *cond,
                       (*cond)->tok);
    add_type(*cond);
  }
  Node *node = new_node(ND_COND, (*cond)->tok);
  node->ctrl.cond = new_var_node(*cond_var, (*cond)->tok);
  node->ctrl.then = len1;
  node->ctrl.els = len2;
  return vla_of(base, node, 0);
}

static Node *conditional(Token **rest, Token *tok) {
  Node *cond = binary(&tok, tok, PCD_LOGOR);

  if (tok->kind != TK_QMARK) {
    *rest = tok;
    return cond;
  }
  Node *node = new_node(ND_COND, tok);
  node->is_nonlval = true;

  if (!consume_tk(&tok, tok->next, TK_COLON)) {
    node->ctrl.then = expression(&tok, tok->next);
    tok = skip_tk(tok, TK_COLON);
  }
  node->ctrl.els = conditional(rest, tok);

  if (node->ctrl.then) {
    node->ctrl.cond = cond_cast(cond);
    return node;
  }
  int64_t val;
  Node n = *cond;
  if (is_const_expr(cond_cast(&n), &val)) {
    node->ctrl.cond = new_boolean(!!val, cond->tok);
    node->ctrl.then = cond;
    return node;
  }
  add_type(cond);
  enter_tmp_scope();
  Obj *var = new_lvar(cond->ty);
  node->ctrl.cond = cond_cast(new_binary(ND_ASSIGN, new_var_node(var, cond->tok), cond,
                                         tok));
  node->ctrl.then = new_var_node(var, cond->tok);
  leave_scope();
  return node;
}

static Node *binary(Token **rest, Token *tok, Preced stop) {
  Node *node = unary(&tok, tok);

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_MUL) {
      node = new_binary(ND_MUL, node, unary(&tok, tok->next), start);
      continue;
    }
    if (tok->kind == TK_DIV) {
      node = new_binary(ND_DIV, node, unary(&tok, tok->next), start);
      continue;
    }
    if (tok->kind == TK_REM) {
      node = new_binary(ND_REM, node, unary(&tok, tok->next), start);
      continue;
    }
    if (stop == PCD_MUL)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_ADD) {
      node = new_add(node, binary(&tok, tok->next, PCD_MUL), start);
      continue;
    }
    if (tok->kind == TK_SUB) {
      node = new_sub(node, binary(&tok, tok->next, PCD_MUL), start);
      continue;
    }
    if (stop == PCD_ADD)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_LANGLE2) {
      node = new_binary(ND_SHL, node, binary(&tok, tok->next, PCD_ADD), start);
      continue;
    }
    if (tok->kind == TK_RANGLE2) {
      add_type(node);
      if (node->ty->is_unsigned)
        node = new_binary(ND_SHR, node, binary(&tok, tok->next, PCD_ADD), start);
      else
        node = new_binary(ND_SAR, node, binary(&tok, tok->next, PCD_ADD), start);
      continue;
    }
    if (stop == PCD_SHFT)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_LANGLE) {
      node = new_binary(ND_LT, node, binary(&tok, tok->next, PCD_SHFT), start);
      continue;
    }
    if (tok->kind == TK_LANGLE_EQ) {
      node = new_binary(ND_LE, node, binary(&tok, tok->next, PCD_SHFT), start);
      continue;
    }
    if (tok->kind == TK_RANGLE) {
      node = new_binary(ND_GT, node, binary(&tok, tok->next, PCD_SHFT), start);
      continue;
    }
    if (tok->kind == TK_RANGLE_EQ) {
      node = new_binary(ND_GE, node, binary(&tok, tok->next, PCD_SHFT), start);
      continue;
    }
    if (stop == PCD_CMP)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_EQ2) {
      node = new_binary(ND_EQ, node, binary(&tok, tok->next, PCD_CMP), start);
      continue;
    }
    if (tok->kind == TK_NOT_EQ) {
      node = new_binary(ND_NE, node, binary(&tok, tok->next, PCD_CMP), start);
      continue;
    }
    if (stop == PCD_EQ)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_AND) {
      node = new_binary(ND_BITAND, node, binary(&tok, tok->next, PCD_EQ), start);
      continue;
    }
    if (stop == PCD_BITAND)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_XOR) {
      node = new_binary(ND_BITXOR, node, binary(&tok, tok->next, PCD_BITAND), start);
      continue;
    }
    if (stop == PCD_XOR)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_OR) {
      node = new_binary(ND_BITOR, node, binary(&tok, tok->next, PCD_XOR), start);
      continue;
    }
    if (stop == PCD_BITOR)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_AND2) {
      node = new_binary(ND_LOGAND, cond_cast(node),
                        cond_cast(binary(&tok, tok->next, PCD_BITOR)), start);
      continue;
    }
    if (stop == PCD_LOGAND)
      return *rest = tok, node;
    break;
  }

  for (;;) {
    Token *start = tok;
    if (tok->kind == TK_OR2) {
      node = new_binary(ND_LOGOR, cond_cast(node),
                        cond_cast(binary(&tok, tok->next, PCD_LOGAND)), start);
      continue;
    }
    break;
  }
  *rest = tok;
  return node;
}

static bool addsub_overload(Node **lhs, Node **rhs) {
  ptr_convert(lhs);
  ptr_convert(rhs);

  if (is_numeric((*lhs)->ty) && is_numeric((*rhs)->ty))
    return true;

  if ((*lhs)->ty->base && int_or_trunc_bitint(rhs, false)) {
    Node *sz = ptr_base_size((*lhs)->ty, (*lhs)->tok);
    *rhs = new_binary(ND_MUL, sz, *rhs, (*rhs)->tok);
    return true;
  }

  return false;
}

static Node *new_add(Node *lhs, Node *rhs, Token *tok) {
  if (addsub_overload(&lhs, &rhs))
    return new_binary(ND_ADD, lhs, rhs, tok);

  if (int_or_trunc_bitint(&lhs, false) && rhs->ty->base) {
    Node *sz = ptr_base_size(rhs->ty, tok);

    if (rhs->ty->base->kind == TY_VLA && eval_scope == EVCTX_LOCAL) {
      Obj *tmp = new_lvar(lhs->ty);
      Node *n = new_binary(ND_ASSIGN, new_var_node(tmp, tok), lhs, tok);
      sz = new_binary(ND_MUL, sz, new_var_node(tmp, tok), tok);
      chain_expr(&n, new_binary(ND_ADD, rhs, sz, tok));
      return n;
    }
    lhs = new_binary(ND_MUL, lhs, sz, tok);
    return new_binary(ND_ADD, lhs, rhs, tok);
  }

  error_tok(tok, "invalid operands");
}

static Node *new_sub(Node *lhs, Node *rhs, Token *tok) {
  if (addsub_overload(&lhs, &rhs))
    return new_binary(ND_SUB, lhs, rhs, tok);

  if (lhs->ty->base && rhs->ty->base && is_compatible(lhs->ty->base, rhs->ty->base)) {
    Node *sz = new_cast(ptr_base_size(lhs->ty, tok), ty_ptrdiff_t);
    lhs = new_cast(lhs, ty_ptrdiff_t);
    rhs = new_cast(rhs, ty_ptrdiff_t);
    return new_binary(ND_DIV, new_binary(ND_SUB, lhs, rhs, tok), sz, tok);
  }

  error_tok(tok, "invalid operands");
}

static Type *sizeof_arg(Token **rest, Token *tok, Node **expr) {
  Type *ty;
  VarAttr attr = {0};
  if (is_typename_paren(rest, tok, &ty, &attr)) {
    *expr = attr.typeof_vm_expr;
    return ty;
  }
  *expr = unary(rest, tok);
  add_type(*expr);
  return (*expr)->ty;
}

static Node *unary(Token **rest, Token *tok) {
  if (tok->kind == TK_ADD)
    return new_unary(ND_POS, unary(rest, tok->next), tok);

  if (tok->kind == TK_SUB)
    return new_unary(ND_NEG, unary(rest, tok->next), tok);

  if (tok->kind == TK_AND) {
    Node *lhs = unary(rest, tok->next);
    if (is_bitfield(lhs))
      error_tok(tok, "cannot take address of bitfield");
    return new_unary(ND_ADDR, lhs, tok);
  }

  if (tok->kind == TK_MUL) {
    // [https://www.sigbus.info/n1570#6.5.3.2p4] This is an oddity
    // in the C spec, but dereferencing a function shouldn't do
    // anything. If foo is a function, `*foo`, `**foo` or `*****foo`
    // are all equivalent to just `foo`.
    Node *node = unary(rest, tok->next);
    add_type(node);
    if (node->ty->kind == TY_FUNC)
      return node;
    return new_unary(ND_DEREF, node, tok);
  }

  if (tok->kind == TK_NOT)
    return new_unary(ND_NOT, cond_cast(unary(rest, tok->next)), tok);

  if (tok->kind == TK_BITNOT)
    return new_unary(ND_BITNOT, unary(rest, tok->next), tok);

  // Read ++i as i+=1
  if (tok->kind == TK_ADD2) {
    Node *node = unary(rest, tok->next);
    chk_assignable(node);
    return arith_assign_addsub(ND_ADD, node, new_num(1, tok), tok);
  }

  // Read --i as i-=1
  if (tok->kind == TK_SUB2) {
    Node *node = unary(rest, tok->next);
    chk_assignable(node);
    return arith_assign_addsub(ND_SUB, node, new_num(1, tok), tok);
  }

  // [GNU] labels-as-values
  if (tok->kind == TK_AND2) {
    if (!fnctx)
      error_tok(tok, "lable-as-value not in a function");

    Node *node = new_node(ND_LABEL_VAL, ident_tok(rest, tok->next));
    push_goto(node);

    fnctx->dont_dealloc_vla = true;
    return node;
  }

  if (tok->kind == TK_alignof) {
    Type *ty;
    VarAttr attr = {0};
    int attr_align = 0;
    if (is_typename_paren(rest, tok->next, &ty, &attr)) {
      attr_align = attr.align;
    } else {
      Node *node = unary(rest, tok->next);
      switch (node->kind) {
      case ND_MEMBER:
        return new_size_t(MAX(node->m.member->ty->align, node->m.member->alt_align), tok);
      case ND_VAR:
        return new_size_t(node->m.var->alt_align ? node->m.var->alt_align
                                                 : node->m.var->ty->align,
                          tok);
      }
      add_type(node);
      ty = node->ty;
    }
    ty = get_elem(ty);
    if (ty->size < 0)
      error_tok(tok, "alignof applied to incomplete type");
    return new_size_t(MAX(ty->align, attr_align), tok);
  }

  if (tok->kind == TK_Countof) {
    Node *expr = NULL;
    Type *ty = sizeof_arg(rest, tok->next, &expr);

    if (ty->kind == TY_VLA) {
      if (!ty->vla_len_expr)
        expr = NULL;
      chain_expr(&expr, vla_count(ty, tok));
      return expr;
    }
    if (ty->kind == TY_ARRAY) {
      if (ty->size < 0)
        error_tok(tok, "countof applied to incomplete array");
      return new_size_t(ty->array_len, tok);
    }
    error_tok(tok, "countof applied to non-array type");
  }

  if (tok->kind == TK_sizeof) {
    Node *expr = NULL;
    Type *ty = sizeof_arg(rest, tok->next, &expr);

    if (ty->kind == TY_VLA) {
      chain_expr(&expr, vla_size(ty, tok));
      return expr;
    }
    if (ty->is_flexible && ty->origin)
      ty = ty->origin;
    if (ty->size < 0)
      error_tok(tok, "sizeof applied to incomplete type");
    return new_size_t(ty->size, tok);
  }

  if (tok->kind == TK_static_assert) {
    eval_static_assert(rest, tok->next);
    return new_node(ND_NULL_EXPR, tok);
  }

  if (tok->kind == TK_LPAREN) {
    tok = tok->next;

    if (is_typename(tok)) {
      Type *ty;
      VarAttr attr = {0};
      if (is_typename_paren2(&tok, tok, &ty, &attr)) {
        // Casts
        Node *calc = calc_vla2(ty, tok, &attr);
        Node *node = new_cast(unary(rest, tok), ty);
        node->is_nonlval = true;
        if (calc)
          return new_binary(ND_COMMA, calc, node, tok);
        return node;
      }

      Node *node = compound_literal(&tok, tok);
      return postfix(node, rest, tok);
    }

    if (tok->kind == TK_LCURLY) {
      if (!fnctx)
        error_tok(tok, "statement expression not in a function");

      Node *node = compound_stmt(&tok, tok->next, ND_STMT_EXPR);
      return postfix(node, rest, skip_tk(tok, TK_RPAREN));
    }

    Node *node = expression(&tok, tok);
    return postfix(node, rest, skip_tk(tok, TK_RPAREN));
  }

  Node *node = primary(&tok, tok);
  return postfix(node, rest, tok);
}

static void chk_mem_name2(HashMap *map, Token *name) {
  HashEntry *ent = hashmap_get_or_insert(map, name->loc, name->len);
  Token *prv = ent->val;
  if (prv) {
    notice_tok(name, "duplicated member name");
    error_tok(prv, "previously declared here");
  }
  ent->val = name;
}

static void chk_mem_name(HashMap *map, Member *members) {
  for (Member *mem = members; mem; mem = mem->next) {
    if (mem->name)
      chk_mem_name2(map, mem->name);
    else if (mem->ty->kind == TY_STRUCT || mem->ty->kind == TY_UNION)
      chk_mem_name(map, mem->ty->members);
  }
}

static bool chk_bitfield_width(int64_t width, Member *mem) {
  if (width < 0)
    return true;
  if (width == 0)
    return mem->name;
  return width > bit_size(mem->ty);
}

static void struct_members(Token **rest, Token *tok, Type *ty) {
  Member head = {0};
  Member *cur = &head;
  Token *flex_tok = NULL;
  HashMap names = {0};
  bool has_const = false;

  while (tok->kind != TK_RCURLY) {
    if (consume_tk(&tok, tok, TK_SEMI))
      continue;
    if (tok->kind == TK_PRAGMA) {
      pragma_pack(&tok, tok);
      continue;
    }
    if (tok->kind == TK_static_assert) {
      eval_static_assert(&tok, tok->next);
      tok = skip_tk(tok, TK_SEMI);
      continue;
    }

    VarAttr attr = {0};
    Type *basety = declspec(&tok, tok, &attr, SC_NONE);

    // Anonymous struct member
    if (tok->kind == TK_SEMI && (basety->kind == TY_STRUCT || basety->kind == TY_UNION)) {
      if (basety->size < 0)
        error_tok(tok, "member has incomplete type");
      if (basety->tag && !opt_ms_anon_struct)
        error_tok(tok,
                  "enable MSVC anonymous struct extension with `-fms-anonymous-structs`");
      chk_mem_name(&names, basety->members);

      Member *mem = calloc(1, sizeof(Member));
      mem->ty = basety;

      tok = tok->next;
      cur = cur->next = mem;
      has_const |= (mem->ty->qual & Q_CONST) | mem->ty->has_const_member;
      continue;
    }

    // Regular struct members
    bool first = true;
    for (; comma_list(&tok, &tok, TK_SEMI, !first); first = false) {
      Member *mem = calloc(1, sizeof(Member));
      mem->ty = declarator(&tok, tok, basety, &mem->name);
      if (mem->name) {
        chk_mem_name2(&names, mem->name);
        mem->name->is_live = true;
      }
      if (is_vm_ty(mem->ty) || mem->ty->kind == TY_FUNC || mem->ty->kind == TY_VOID)
        error_tok(tok, "invalid member type");

      if (consume_tk(&tok, tok, TK_COLON)) {
        if (!is_int_class(mem->ty))
          error_tok(tok, "bit-field not integer");

        int64_t width = const_expr(&tok, tok);
        if (chk_bitfield_width(width, mem))
          error_tok(tok, "invalid bit-field width");

        mem->bit_width = width;
        mem->is_bitfield = true;
      } else if (!mem->name) {
        error_tok(tok, "expected member name");
      }

      aligned_attr(mem->name, tok, &attr, &mem->alt_align);
      mem_attr(mem->name, tok, &attr, mem);
      cur = cur->next = mem;

      Type *elemty = get_elem(mem->ty);
      has_const |= (elemty->qual & Q_CONST) | elemty->has_const_member;

      if (mem->ty->size < 0) {
        if (mem->ty->kind == TY_ARRAY && ty->kind == TY_STRUCT && !flex_tok) {
          flex_tok = tok;
          continue;
        }
        error_tok(flex_tok ? flex_tok : tok, "member has incomplete type");
      }
    }
  }
  free(names.buckets);
  *rest = tok->next;

  if (flex_tok) {
    if (cur->ty->size >= 0)
      error_tok(flex_tok, "member has incomplete type");
    ty->is_flexible = true;
  }
  ty->members = head.next;
  ty->has_const_member = has_const;
}

static Type *struct_ty_tag(TypeKind kind, Token *tag, Type *tag_ty) {
  if (tag_ty) {
    if (tag_ty->kind != kind)
      error_tok(tag, "mismatched tag type");
    return tag_ty;
  }

  Type *ty = new_type(kind, -1, 0);

  if (tag)
    push_tag_scope(tag, ty);
  return ty;
}

static Type *struct_union_decl(Token **rest, Token *tok, TypeKind kind) {
  bool is_packed = false;
  bool_attr(tok, TK_ATTR, "packed", &is_packed);
  bool_attr(tok, TK_BATTR, "packed", &is_packed);

  int alt_align = 0;
  attr_aligned(tok, TK_ATTR, &alt_align);
  attr_aligned(tok, TK_BATTR, &alt_align);

  Token *tag = NULL;
  if (tok->kind == TK_IDENT) {
    tag = tok;
    tok = tok->next;
  }

  Type *tag_ty = NULL;
  if (tag) {
    if (tok->kind != TK_LCURLY) {
      if (tok->kind == TK_SEMI)
        tag_ty = find_tag_in_scope(tag);
      else
        tag_ty = find_tag(tag);

      *rest = tok;
      return struct_ty_tag(kind, tag, tag_ty);
    }
    tag_ty = find_tag_in_scope(tag);
  }

  tok = skip_tk(tok, TK_LCURLY);

  bool is_redecl = false;
  if (tag_ty) {
    if (tag_ty->is_constructing)
      error_tok(tag, "nested redefinition of '%.*s'", tag->len, tag->loc);

    if (tag_ty->size >= 0) {
      if (opt_std < STD_C23)
        error_tok(tag, "redefinition of '%.*s'", tag->len, tag->loc);
      is_redecl = true;
    }
  }

  Type *ty;
  if (is_redecl) {
    ty = new_type(kind, -1, 0);
  } else {
    ty = struct_ty_tag(kind, tag, tag_ty);
    if (tag)
      ty->is_constructing = true;
  }

  struct_members(&tok, tok, ty);

  attr_aligned(tok, TK_ATTR, &alt_align);
  bool_attr(tok, TK_ATTR, "packed", &is_packed);
  *rest = tok;

  int pack_align = is_packed ? 1 : pack_stk.cnt ? pack_stk.data[pack_stk.cnt - 1] : 0;

  if (kind == TY_STRUCT)
    ty = struct_decl(ty, alt_align, pack_align);
  else
    ty = union_decl(ty, alt_align, pack_align);

  if (is_redecl) {
    if (!is_record_compat(ty, tag_ty, true))
      error_tok(tag, "struct/union redeclaration mismatch");
    return tag_ty;
  }

  if (tag)
    ty->is_constructing = false;

  for (Type *t = ty->decl_next; t;) {
    Type *t2 = t;
    t = t->decl_next;

    int align = t2->align;
    new_derived_type(t2, t2->qual, ty);
    t2->align = MAX(t2->align, align);
  }
  return ty;
}

static int64_t member_align(Member *mem, int pack_align) {
  if (mem->is_packed)
    return 1;
  if (pack_align > 0 && pack_align < mem->ty->align)
    return pack_align;
  return mem->ty->align;
}

static Type *struct_decl(Type *ty, int align, int pack_align) {
  int64_t bits = 0;

  for (Member *mem = ty->members; mem; mem = mem->next) {
    int64_t mem_align = member_align(mem, pack_align);

    if (!mem->is_bitfield || mem->name) {
      align = MAX(align, mem_align);
      align = MAX(align, mem->alt_align);
    }
    if (mem->alt_align)
      if (mem->alt_align > mem->ty->align ||
          (mem->ty->kind != TY_STRUCT && mem->ty->kind != TY_UNION))
        bits = align_to(bits, mem->alt_align * 8);

    if (mem->is_bitfield) {
      if (mem->bit_width == 0) {
        bits = align_to(bits, mem->ty->size * 8);
        continue;
      }
      if (mem->is_packed || pack_align) {
        int64_t ceil = align_to(bits + mem->bit_width, 8);
        for (int64_t rsz = 8; rsz <= 64; rsz *= 2) {
          if (ceil % rsz != 0)
            break;
          int64_t mofs = (ceil - rsz) / 8;
          if (mofs * 8 > bits)
            continue;
          mem->offset = mofs;
          mem->is_aligned_bitfield = true;
          break;
        }
        if (!mem->is_aligned_bitfield)
          mem->offset = bits / 8;
      } else {
        int64_t bsz = mem->ty->size * 8;
        if (bits / bsz != (bits + mem->bit_width - 1) / bsz)
          bits = align_to(bits, bsz);
        mem->offset = bits / bsz * mem->ty->size;
        mem->is_aligned_bitfield = true;
      }

      mem->bit_offset = bits - mem->offset * 8;
      bits += mem->bit_width;
      continue;
    }
    bits = align_to(bits, mem_align * 8);
    mem->offset = bits / 8;

    if (mem->ty->size < 0) {
      if (!mem->next && ty->is_flexible)
        break;
      internal_error();
    }
    bits += mem->ty->size * 8;
  }

  if (!align && pack_align > 0) {
    ty->align = 1;
    ty->size = align_to(bits, pack_align * 8) / 8;
  } else {
    ty->align = MAX(align, 1);
    ty->size = align_to(bits, ty->align * 8) / 8;
  }
  return ty;
}

static Type *union_decl(Type *ty, int align, int pack_align) {
  for (Member *mem = ty->members; mem; mem = mem->next) {
    int64_t mem_align = member_align(mem, pack_align);

    if (!mem->is_bitfield || mem->name) {
      align = MAX(align, mem_align);
      align = MAX(align, mem->alt_align);
    }
    int64_t sz;
    if (mem->is_bitfield)
      sz = align_to(mem->bit_width, 8) / 8;
    else
      sz = mem->ty->size;
    ty->size = MAX(ty->size, sz);
  }
  ty->align = MAX(align, 1);
  ty->size = align_to(MAX(ty->size, 0), ty->align);
  return ty;
}

static Member *get_struct_member(Type *ty, Token *tok) {
  for (Member *mem = ty->members; mem; mem = mem->next) {
    if (mem->name) {
      if (equal_tok(mem->name, tok))
        return mem;
    } else {
      if ((mem->ty->kind == TY_STRUCT || mem->ty->kind == TY_UNION) &&
          get_struct_member(mem->ty, tok))
        return mem;
    }
  }
  return NULL;
}

static Node *struct_ref(Node *node, Token *tok) {
  add_type(node);
  if (node->ty->kind != TY_STRUCT && node->ty->kind != TY_UNION)
    error_tok(node->tok, "not a struct nor a union");

  Type *ty = node->ty;
  bool is_nonlval = node->is_nonlval;

  for (;;) {
    Member *mem = get_struct_member(ty, tok);
    if (!mem)
      error_tok(tok, "no such member");
    node = new_unary(ND_MEMBER, node, tok);
    node->m.member = mem;

    ty = node->ty = add_qual(ty->qual & (Q_CONST | Q_VOLATILE), mem->ty, NULL);

    if (mem->name)
      break;
  }
  node->is_nonlval = is_nonlval;
  return node;
}

static Node *postfix(Node *node, Token **rest, Token *tok) {
  for (;;) {
    if (tok->kind == TK_LPAREN) {
      node = funcall(&tok, tok->next, node);
      continue;
    }

    if (tok->kind == TK_LBRACK) {
      // x[y] is short for *(x+y)
      Token *start = tok;
      Node *idx = expression(&tok, tok->next);
      tok = skip_tk(tok, TK_RBRACK);
      node = new_unary(ND_DEREF, new_add(node, idx, start), start);
      continue;
    }

    if (tok->kind == TK_DOT) {
      node = struct_ref(node, ident_tok(&tok, tok->next));
      continue;
    }

    if (tok->kind == TK_ARROW) {
      // x->y is short for (*x).y
      node = new_unary(ND_DEREF, node, tok);
      node = struct_ref(node, ident_tok(&tok, tok->next));
      continue;
    }

    if (tok->kind == TK_ADD2) {
      chk_assignable(node);
      node = new_inc_dec(node, tok, 1);
      tok = tok->next;
      continue;
    }

    if (tok->kind == TK_SUB2) {
      chk_assignable(node);
      node = new_inc_dec(node, tok, -1);
      tok = tok->next;
      continue;
    }

    *rest = tok;
    return node;
  }
}

static Node *funcall(Token **rest, Token *tok, Node *fn) {
  Type *ty = get_func_ty(fn);

  if (fn->kind == ND_VAR && fn->m.var->returns_twice)
    if (fnctx)
      fnctx->fn->dont_reuse_stk = true;

  Obj *param = ty->is_oldstyle ? NULL : ty->param_list;

  Obj head = {0};
  Obj *cur = &head;

  enter_tmp_scope();

  while (comma_list(rest, &tok, TK_RPAREN, cur != &head)) {
    Node *arg = assign(&tok, tok);
    add_type(arg);

    if (param) {
      arg = assign_cast(param->ty, arg);

      param = param->param_next;
    } else {
      if (!ty->is_variadic && !ty->is_oldstyle)
        error_tok(tok, "too many arguments");

      if (is_integer(arg->ty) && arg->ty->size < ty_int->size)
        arg = new_cast(arg, ty_int);
      else if (arg->ty->kind == TY_FLOAT)
        arg = new_cast(arg, ty_double);
      else
        ptr_convert(&arg);
    }
    cur = cur->param_next = alloc_ast_var(arg->ty);
    cur->arg_expr = arg;
  }
  if (param)
    error_tok(tok, "too few arguments");

  Node *node = new_node(ND_FUNCALL, tok);
  node->call.expr = fn;
  node->ty = ty->return_ty;
  node->call.args = head.param_next;
  node->is_nonlval = true;

  prepare_funcall(node, scope);
  leave_scope();

  // If a function returns a struct, it is caller's responsibility
  // to allocate a space for the return value.
  if (node->ty->kind == TY_STRUCT ||
      node->ty->kind == TY_UNION ||
      (node->ty->kind == TY_BITINT && bitint_rtn_need_copy(node->ty->bit_cnt)))
    node->call.rtn_buf = new_lvar(node->ty);
  return node;
}

static Node *generic_selection(Token **rest, Token *tok) {
  Token *start = tok;
  tok = skip_tk(tok, TK_LPAREN);

  Type *t1;
  if (is_typename(tok)) {
    t1 = typename(&tok, tok);
  } else {
    Node *ctrl = assign(&tok, tok);
    add_type(ctrl);
    t1 = unqual(ptr_decay(ctrl->ty));
  }
  Node *ret = NULL;
  Node *def = NULL;

  struct {
    Type **data;
    int32_t cap;
    int32_t len;
  } types = {0};

  while (comma_list(rest, &tok, TK_RPAREN, true)) {
    if (tok->kind == TK_default) {
      if (def)
        error_tok(tok, "duplicate default generic association");

      tok = skip_tk(tok->next, TK_COLON);
      def = assign(&tok, tok);
      continue;
    }

    Token *ty_tok = tok;
    Type *basety = declspec(&tok, tok, &(VarAttr){0}, SC_NONE);
    Type *t2 = declarator2(&tok, tok, basety, NULL);
    declarator3(basety, t2, true, false);

    for (int32_t i = 0; i < types.len; i++)
      if (is_compatible_q(types.data[i], t2, false))
        error_tok(ty_tok, "'_Generic' association compatible with a previous type");

    if (types.len == types.cap)
      GrowArr(types.data, &types.cap);
    types.data[types.len++] = t2;

    Node *node = assign(&tok, skip_tk(tok, TK_COLON));
    if (is_compatible_q(t1, t2, false)) {
      if (ret)
        internal_error();
      ret = node;
    }
  }

  free(types.data);

  if (ret)
    return ret;
  if (!def)
    error_tok(start, "controlling type not compatible with any association type");
  return def;
}

static Node *checked_arith(Token **rest, Token *tok, NodeKind kind) {
  Node *node = new_node(ND_CKD_ARITH, tok);
  node->arith_kind = kind;
  tok = skip_tk(tok->next, TK_LPAREN);
  node->m.lhs = assign(&tok, tok);
  tok = skip_tk(tok, TK_COMMA);
  node->m.rhs = assign(&tok, tok);
  tok = skip_tk(tok, TK_COMMA);
  node->m.target = assign(&tok, tok);
  *rest = skip_tk(tok, TK_RPAREN);
  add_type(node);

  Token *bad_tok = NULL;
  if (node->m.target->ty->kind != TY_PTR ||
      node->m.target->ty->base->kind == TY_BOOL ||
      !is_int_class(node->m.target->ty->base))
    bad_tok = node->m.target->tok;
  else if (!is_int_class(node->m.lhs->ty))
    bad_tok = node->m.lhs->tok;
  else if (!is_int_class(node->m.rhs->ty))
    bad_tok = node->m.rhs->tok;
  if (bad_tok)
    error_tok(bad_tok, "operand invalid for integer overflow arithmetic");

  return node;
}

static Node *compound_literal(Token **rest, Token *tok) {
  Token *start = tok;
  VarAttr attr = {0};
  Type *ty = declspec(&tok, tok, &attr, SC_CONSTEXPR | SC_REGISTER | SC_STATIC | SC_THREAD);

  ty = declarator(&tok, tok, ty, NULL);

  if (ty->kind == TY_VOID ||
      ty->kind == TY_FUNC ||
      ty->kind == TY_VLA ||
      (ty->size < 0 && ty->kind != TY_ARRAY))
    error_tok(tok, "invalid compound literal type");

  ty = qual_constexpr(ty, &attr, tok);

  Node *expr = NULL;
  chain_expr(&expr, calc_vla2(ty, tok, &attr));

  tok = skip_tk(tok, TK_RPAREN);

  if (eval_scope == EVCTX_SINIT || (attr.strg & SC_STATIC)) {
    Obj *var = new_anon_gvar(ty);
    var->is_compound_lit = true;
    var->alt_align = attr.align;
    if (attr.strg & SC_THREAD)
      var->kind = OBJ_TLS;

    if (attr.strg & SC_CONSTEXPR)
      constexpr_initializer(rest, tok, var, var);
    else
      gvar_initializer(rest, tok, var);

    chain_expr(&expr, new_var_node(var, start));
    return expr;
  }

  chk_local_tls(&attr, tok);

  Obj *var = new_lvar2(ty, decl_scope());
  var->is_compound_lit = true;
  var->alt_align = attr.align;

  if (attr.strg & SC_CONSTEXPR) {
    Obj *init_var = new_anon_gvar(ty);
    constexpr_initializer(&tok, tok, init_var, var);
    chain_expr(&expr, constexpr_lvar_init(init_var, var, tok));
  } else {
    chain_expr(&expr, lvar_initializer(&tok, tok, var, false));
  }
  chain_expr(&expr, new_var_node(var, start));
  *rest = tok;
  return expr;
}

static Node *builtin_functions(Token **rest, Token *tok) {
  if (equal(tok, "__builtin_alloca")) {
    Node *node = assign(&tok, skip_tk(tok->next, TK_LPAREN));
    node = new_unary(ND_ALLOCA, node, tok);
    *rest = skip_tk(tok, TK_RPAREN);

    if (fnctx) {
      scope->has_alloca = true;
      fnctx->dont_dealloc_vla = true;
    }
    return node;
  }

  if (equal(tok, "__builtin_frame_address")) {
    Node *node = new_node(ND_FRAME_ADDR, tok);
    node->ty = pointer_to(ty_void);
    node->num.val = const_expr(&tok, skip_tk(tok->next, TK_LPAREN));
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_return_address")) {
    Node *node = new_node(ND_RTN_ADDR, tok);
    node->ty = pointer_to(ty_void);
    node->num.val = const_expr(&tok, skip_tk(tok->next, TK_LPAREN));
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_extract_return_addr")) {
    tok = skip_tk(tok->next, TK_LPAREN);
    Node *node = assign(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_atomic_chk")) {
    tok = skip_tk(tok->next, TK_LPAREN);
    Node *node = nonvoid_ptr(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    if (!(node->ty->base->qual & Q_ATOMIC))
      node->ty = pointer_to(add_qual(Q_ATOMIC, node->ty->base, node->tok));
    return node;
  }

  if (!strncmp(tok->loc, "__builtin_atomic_arith_", 23))
    return atomic_builtin_op(rest, tok, false);

  if (!strncmp(tok->loc, "__builtin_atomic_fetch_", 23))
    return atomic_builtin_op(rest, tok, true);

  if (equal(tok, "__builtin_atomic_thread_fence")) {
    Node *node = new_node(ND_THREAD_FENCE, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_constant_p")) {
    Node *node = new_node(ND_NUM, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    Node *exp = conditional(&tok, tok);
    add_type(exp);

    if (((is_integer(exp->ty) || is_ptr(exp->ty)) && is_const_expr(exp, NULL)) ||
        (is_flonum(exp->ty) && is_const_fp(exp, NULL)) ||
        (exp->ty->kind == TY_BITINT && is_const_bitint(exp, NULL)) ||
        (exp->kind == ND_VAR && exp->m.var->is_string_lit))
      node->num.val = 1;

    node->ty = ty_int;
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_expect")) {
    tok = skip_tk(tok->next, TK_LPAREN);
    Node *node = new_cast(assign(&tok, tok), ty_long);
    tok = skip_tk(tok, TK_COMMA);
    assign(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_expect_with_probability")) {
    tok = skip_tk(tok->next, TK_LPAREN);
    Node *node = new_cast(assign(&tok, tok), ty_long);
    tok = skip_tk(tok, TK_COMMA);
    assign(&tok, tok);
    tok = skip_tk(tok, TK_COMMA);
    assign(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_offsetof")) {
    tok = skip_tk(tok->next, TK_LPAREN);
    Type *ty = typename(&tok, tok);
    Node *node = new_unary(ND_DEREF, new_cast(new_num(0, tok), pointer_to(ty)), tok);
    tok = skip_tk(tok, TK_COMMA);
    Token dot = {.kind = TK_DOT, .loc = ".", .len = 1, .next = tok, .origin = tok};
    node = postfix(node, &tok, &dot);
    add_type(node);
    *rest = skip_tk(tok, TK_RPAREN);

    int64_t ofs;
    if (eval_non_var_ofs(node, &ofs))
      return new_size_t(ofs, tok);
    return new_cast(new_unary(ND_ADDR, node, tok), ty_size_t);
  }

  if (equal(tok, "__builtin_add_overflow"))
    return checked_arith(rest, tok, ND_ADD);

  if (equal(tok, "__builtin_sub_overflow"))
    return checked_arith(rest, tok, ND_SUB);

  if (equal(tok, "__builtin_mul_overflow"))
    return checked_arith(rest, tok, ND_MUL);

  if (equal(tok, "__builtin_types_compatible_p")) {
    tok = skip_tk(tok->next, TK_LPAREN);
    Type *t1 = typename(&tok, tok);
    tok = skip_tk(tok, TK_COMMA);
    Type *t2 = typename(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return new_num(is_compatible(t1, t2), tok);
  }

  if (equal(tok, "__builtin_unreachable")) {
    Node *node = new_node(ND_UNREACHABLE, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_c23_va_start")) {
    Node *node = new_node(ND_VA_START, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->m.lhs = conditional(&tok, tok);
    if (tok->kind == TK_COMMA)
      assign(&tok, tok->next);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_va_start")) {
    Node *node = new_node(ND_VA_START, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->m.lhs = conditional(&tok, tok);
    assign(&tok, skip_tk(tok, TK_COMMA));
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_va_copy")) {
    Node *node = new_node(ND_VA_COPY, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->m.lhs = conditional(&tok, tok);
    tok = skip_tk(tok, TK_COMMA);
    node->m.rhs = conditional(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_va_end")) {
    tok = skip_tk(tok->next, TK_LPAREN);
    Node *node = conditional(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_va_arg")) {
    Node *node = new_node(ND_VA_ARG, tok);
    tok = skip_tk(tok->next, TK_LPAREN);

    Node *ap_arg = conditional(&tok, tok);
    add_type(ap_arg);
    node->m.lhs = ap_arg;
    tok = skip_tk(tok, TK_COMMA);

    VarAttr attr = {0};
    Type *ty = typename2(&tok, tok, &attr);
    *rest = skip_tk(tok, TK_RPAREN);

    if (va_arg_need_copy(ty))
      node->m.var = new_lvar(ty);

    node->ty = pointer_to(ty);
    node = new_unary(ND_DEREF, node, tok);

    Node *calc = calc_vla2(ty, tok, &attr);
    if (calc)
      return new_binary(ND_COMMA, calc, node, tok);
    return node;
  }

  if (equal(tok, "__builtin_compare_and_swap")) {
    Node *node = new_node(ND_CAS, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->cas.addr = nonvoid_ptr(&tok, tok);
    tok = skip_tk(tok, TK_COMMA);
    node->cas.old_val = nonvoid_ptr(&tok, tok);
    tok = skip_tk(tok, TK_COMMA);
    node->cas.new_val = assign(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (equal(tok, "__builtin_atomic_exchange")) {
    Node *node = new_node(ND_EXCH, tok);
    tok = skip_tk(tok->next, TK_LPAREN);
    node->m.lhs = nonvoid_ptr(&tok, tok);
    tok = skip_tk(tok, TK_COMMA);
    node->m.rhs = assign(&tok, tok);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }

  if (!strncmp(tok->loc, "__builtin_math_constant_", 24)) {
    Node *node = new_node(ND_NUM, tok);
    const char *loc = tok->loc + 24;
    int len = tok->len - 24;

    if (equal_substr(loc, len, "nanf")) {
      node->num.constant = MATH_CONSTANT_NANF;
      node->ty = ty_float;
    } else if (equal_substr(loc, len, "inff")) {
      node->num.constant = MATH_CONSTANT_INFF;
      node->ty = ty_float;
    } else if (equal_substr(loc, len, "nansf")) {
      node->num.constant = MATH_CONSTANT_NANSF;
      node->ty = ty_float;
    } else if (equal_substr(loc, len, "nans")) {
      node->num.constant = MATH_CONSTANT_NANS;
      node->ty = ty_double;
    } else if (equal_substr(loc, len, "nansl")) {
      node->num.constant = MATH_CONSTANT_NANSL;
      node->ty = ty_ldouble;
    } else {
      error_tok(tok, "unknown math constant");
    }
    tok = skip_tk(tok->next, TK_LPAREN);
    *rest = skip_tk(tok, TK_RPAREN);
    return node;
  }
  return NULL;
}

static Node *primary(Token **rest, Token *tok) {
  if (tok->kind == TK_Generic)
    return generic_selection(rest, tok->next);

  if (tok->kind == TK_IDENT) {
    VarScope *sc = find_var(tok);
    *rest = tok->next;

    if (sc) {
      if (sc->var)
        return new_var_node(sc->var, tok);
      if (sc->enum_val) {
        if (sc->enum_val->ty->kind == TY_BITINT) {
          Node *n = new_node(ND_NUM, tok);
          n->num.bitint_data = calloc(1, bitint_buffer_size(sc->enum_val->ty));
          n->num.bitint_data->as64 = sc->enum_val->val;
          n->ty = sc->enum_val->ty;
          return n;
        }
        Node *n = new_num(sc->enum_val->val, tok);
        n->ty = (sc->enum_val->ty->is_int_enum) ? ty_int : sc->enum_val->ty;
        return n;
      }
    }

    if (tok->next->kind == TK_LPAREN) {
      Node *node = builtin_functions(rest, tok);
      if (node)
        return node;

      if (opt_std < STD_C99)
        return new_var_node(func_prototype_implicit(tok), tok);

      error_tok(tok, "implicit declaration of a function");
    }
    error_tok(tok, "undefined variable");
  }

  if (tok->kind == TK_STR) {
    *rest = tok->next;

    if (fnctx && fnctx->str_cache && fnctx->str_cache->init_data == tok->str)
      return new_var_node(fnctx->str_cache, tok);

    Obj *var = new_anon_gvar(tok->ty);
    var->init_data = tok->str;
    var->is_string_lit = true;

    if (fnctx)
      fnctx->str_cache = var;
    return new_var_node(var, tok);
  }

  if (tok->kind == TK_true || tok->kind == TK_false) {
    *rest = tok->next;
    return new_boolean(tok->kind == TK_true, tok);
  }

  if (tok->kind == TK_nullptr) {
    *rest = tok->next;
    Node *node = new_node(ND_NUM, tok);
    node->ty = ty_nullptr;
    node->tok = tok;
    return node;
  }

  if (tok->kind == TK_PP_NUM) {
    Node *node = new_node(ND_NUM, tok);
    convert_pp_number(tok, node);
    *rest = tok->next;
    return node;
  }

  if (tok->kind == TK_CHAR_LIT) {
    Node *node = new_node(ND_NUM, tok);
    convert_char_lit(tok, node);
    *rest = tok->next;
    return node;
  }

  if (tok->kind == TK_FUNCTION) {
    if (!fnctx) {
      static Obj *empty_name;
      if (!empty_name) {
        empty_name = new_anon_gvar(array_of(add_qual(Q_CONST, ty_pchar, tok), 1));
        empty_name->init_data = arena_strdup(&cc1_arena, "");
      }
      *rest = tok->next;
      return new_var_node(empty_name, tok);
    }
    if (!fnctx->fnname) {
      char *name = fnctx->fn->name;
      fnctx->fnname = new_static_lvar(array_of(add_qual(Q_CONST, ty_pchar, tok),
                                               strlen(name) + 1));
      fnctx->fnname->init_data = name;
    }
    *rest = tok->next;
    return new_var_node(fnctx->fnname, tok);
  }

  error_tok(tok, "expected an expression");
}

static Node *parse_typedef(Token **rest, Token *tok, Type *basety, VarAttr *attr) {
  Node *node = NULL;
  bool first = true;
  for (; comma_list(rest, &tok, TK_SEMI, !first); first = false) {
    Token *name = NULL;
    Type *ty = declarator(&tok, tok, basety, &name);

    if (!name)
      error_tok(tok, "typedef name omitted");
    if (!scope->parent && is_vm_ty(ty))
      error_tok(tok, "variably-modified type at file scope");

    int align = 0;
    aligned_attr(name, tok, attr, &align);

    HashEntry *ent = hashmap_get_or_insert(&decl_scope()->vars, name->loc, name->len);
    VarScope *vsc = ent->val;
    if (vsc) {
      if (!vsc->type_def)
        error_tok(name, "redeclaration of '%.*s'", name->len, name->loc);
      if (!is_compatible_q(ty, vsc->type_def, true))
        error_tok(name, "incompatible redeclaration");

      vsc->type_def = aligned_type(MAX(align, vsc->type_def->align), vsc->type_def);
    } else {
      chain_expr(&node, calc_vla(ty, tok));

      vsc = ent->val = arena_calloc(fnctx ? &ast_arena : &cc1_arena, sizeof(VarScope));
      vsc->type_def = aligned_type(align, ty);
    }
  }
  return node;
}

static void set_goto(Node *node, Node *dest) {
  node->jmp.target = dest;

  switch (node->kind) {
  case ND_ASM_GOTO:
    if (node->dfr_from != dest->dfr_from)
      error_tok(node->tok, "asm goto with defer not supported");
  case ND_LABEL_VAL: {
    return;
  }
  }

  if (!dest->dfr_from)
    return;

  DeferStmt *dfr = node->dfr_from;
  for (; dfr; dfr = dfr->next)
    if (dfr == dest->dfr_from)
      break;
  if (!dfr)
    error_tok(node->tok->next, "illegal jump");

  node->dfr_dest = dfr;
  return;
}

static void resolve_gotos(Node *fn_body) {
  Node *search_list = fnctx->labels;
  Node live_head = {0};
  Node *live_cur = &live_head;
  HashMap label_cache = {0};
  for (Node *x = fnctx->gotos; x; x = x->lbl.next) {
    HashEntry *ent = hashmap_get_or_insert(&label_cache, x->tok->loc, x->tok->len);
    Node *dest = ent->val;
    if (!dest) {
      Node head = {0};
      Node *cur = &head;
      for (Node *lbl = search_list; lbl; lbl = lbl->lbl.next) {
        if (!equal_tok(lbl->tok, x->tok)) {
          cur = cur->lbl.next = lbl;
          continue;
        }
        if (dest)
          error_tok(x->tok, "duplicated label");
        dest = ent->val = lbl;
        live_cur = live_cur->lbl.next = lbl;
      }
      if (!dest)
        error_tok(x->tok, "use of undeclared label");
      cur->lbl.next = NULL;
      search_list = head.lbl.next;
    }

    set_goto(x, dest);
  }
  free(label_cache.buckets);

  live_cur->lbl.next = fn_body->blk.local_labels;
  fn_body->blk.local_labels = live_head.lbl.next;
}

static Node *resolve_local_gotos(void) {
  for (Node *x = scope->gotos; x; x = x->lbl.next) {
    LocalLabel *ll = find_local_label(scope, x->tok);
    if (!ll || !ll->label)
      error_tok(x->tok, "use of undeclared local label");

    set_goto(x, ll->label);
  }

  Node head = {0};
  Node *cur = &head;
  for (LocalLabel *ll = scope->labels; ll; ll = ll->next)
    if (ll->label)
      cur = cur->lbl.next = ll->label;
  return head.lbl.next;
}

static void chk_param_ty(Type *fn, Type *ty, int idx, Token *tok) {
  int i = 0;
  for (Obj *p = fn->param_list; p; p = p->param_next, i++) {
    if (i == idx) {
      if (!is_compatible(p->ty, ty))
        error_tok(tok, "mismatched parameter type");
      return;
    }
  }
  internal_error();
}

static Node *func_old_style_param(Token **rest, Token *tok, Type *prot_ty, Type *def_ty) {
  if (!prot_ty->is_oldstyle) {
    def_ty->is_oldstyle = false;

    Obj *p1 = prot_ty->param_list;
    Obj *p2 = def_ty->param_list;
    while (p1 && p2) {
      p1 = p1->param_next;
      p2 = p2->param_next;
    }
    if (!p1 != !p2)
      error_tok(tok, "parameter count mismatch");
  }

  Node *expr = NULL;
  while (is_typename(tok)) {
    VarAttr attr = {0};
    Type *basety = declspec(&tok, tok, &attr, SC_REGISTER);

    chain_expr(&expr, calc_vla2(basety, tok, &attr));

    do {
      Token *name = NULL;
      Type *raw_ty = declarator2(&tok, tok, basety, &name);
      Type *ty = param_declarator(basety, raw_ty, tok, true);

      chain_expr(&expr, calc_vla(raw_ty, tok));

      if (!name)
        error_tok(tok, "expected identifier");

      int idx = 0;
      Obj *var = def_ty->param_list;
      for (; var; var = var->param_next, idx++)
        if (equal(name, var->name))
          break;

      if (!var)
        error_tok(name, "no such parameter");

      if (!prot_ty->is_oldstyle) {
        chk_param_ty(prot_ty, ty, idx, name);

        var->ty = ty;
        push_var_name(name, var);
        continue;
      }

      Type *promoted = NULL;
      if (is_integer(ty) && ty->size < ty_int->size)
        promoted = ty_int;
      else if (ty->kind == TY_FLOAT)
        promoted = ty_double;

      if (!promoted) {
        var->ty = ty;
        push_var_name(name, var);
      } else {
        var->ty = promoted;
        Node *lhs = new_var_node(new_lvar2(ty, decl_scope()), name);
        push_var_name(name, lhs->m.var);

        Node *rhs = new_var_node(var, name);
        if (ty->kind == TY_BOOL)
          rhs = new_binary(ND_BITAND, rhs, new_num(1, name), name);
        chain_expr(&expr, new_binary(ND_ASSIGN, lhs, rhs, name));
      }
    } while (comma_list(&tok, &tok, TK_SEMI, true));
  }

  int idx = 0;
  Obj *var = def_ty->param_list;
  for (; var; var = var->param_next, idx++) {
    if (var->ty)
      continue;

    if (!prot_ty->is_oldstyle)
      chk_param_ty(prot_ty, ty_int, idx, tok);

    var->ty = ty_int;
    push_var_name2(var->name, strlen(var->name), tok, var);
  }

  *rest = tok;
  return expr;
}

static void func_definition(Token **rest, Token *tok, Obj *fn, Type *ty) {
  if (scope->parent)
    error_tok(tok, "nested function not supported");
  if (ty->return_ty->size < 0)
    error_tok(tok, "incomplete return type");
  fn->is_definition = true;

  Type *prot_ty = fn->ty;
  fn->ty = ty;

  EvalScope prv_evsc = eval_scope;
  eval_scope = EVCTX_LOCAL;

  fnctx = &(FuncContext){.fn = fn};

  Node *precalc = NULL;

  if (!ty->scopes) {
    enter_fn_scope(ty);
  } else {
    scope = ty->scopes;

    if (ty->is_oldstyle)
      precalc = func_old_style_param(&tok, tok, prot_ty, ty);
    else
      precalc = ty->pre_calc;
  }

  fn->body = compound_stmt2(rest, skip_tk(tok, TK_LCURLY), ND_BLOCK);

  if (precalc) {
    precalc = new_unary(ND_EXPR_STMT, precalc, tok);
    precalc->next = fn->body->blk.body;
    fn->body->blk.body = precalc;
  }
  add_type(fn->body);

  if (fnctx->use_vla &&
      !fnctx->dont_dealloc_vla &&
      (opt_reuse_stack && !fnctx->fn->dont_reuse_stk))
    fn->dealloc_vla = true;

  if (fnctx->gotos)
    resolve_gotos(fn->body);

  emit_text(fn);

  fnctx = NULL;
  eval_scope = prv_evsc;
}

static void set_returns_twice(Obj *fn) {
  if (strstr(fn->name, "setjmp") ||
      strstr(fn->name, "savectx") ||
      strstr(fn->name, "vfork") ||
      strstr(fn->name, "getcontext"))
    fn->returns_twice = true;
}

static Obj *func_prototype_implicit(Token *name) {
  HashEntry *ent = hashmap_get_or_insert(&symbols, name->loc, name->len);
  Obj *fn = ent->val;
  if (!fn) {
    Type *ty = func_type(TY_FUNC, ty_int);
    ty->is_oldstyle = true;

    fn = ent->val = new_gvar(get_ident(&cc1_arena, name), ty);
    set_returns_twice(fn);
  }
  push_gvar_name(name, fn);
  return fn;
}

static void clear_fn_obj_state(Obj *fn) {
  fn->dont_reuse_stk = false;
  fn->dealloc_vla = false;
}

static Obj *func_prototype(Token *tok, Token *name, Type *ty, VarAttr *attr, bool is_def) {
  if (!name)
    error_tok(tok, "function name omitted");
  if (is_vm_ty(ty->return_ty))
    error_tok(name, "cannot return variably-modified type");
  if (attr->strg & (SC_AUTO | SC_CONSTEXPR | SC_REGISTER | SC_THREAD))
    error_tok(name, "invalid storage class for function");

  bool is_gnu_inline = false;
  if (attr->strg & SC_INLINE) {
    is_gnu_inline = attr->is_gnu_inline || opt_gnu89_inline || opt_std < STD_C99;
    DeclAttr(bool_attr, "gnu_inline", &is_gnu_inline);
  }

  HashEntry *ent = hashmap_get_or_insert(&symbols, name->loc, name->len);
  Obj *fn = ent->val;
  if (fn) {
    if (!is_compatible(fn->ty, ty))
      error_tok(name, "incompatible redeclaration");
    if (fn->ty->is_oldstyle && !ty->is_oldstyle)
      fn->ty = ty;

    if (fn->is_gnu_inline && !fn->export_fn && !fn->is_static) {
      if (attr->strg & SC_STATIC) {
        fn->is_static = true;
        fn->is_definition = false;

        clear_fn_obj_state(fn);
      } else if (is_def && fn->is_definition) {
        if (is_gnu_inline && (attr->strg & SC_EXTERN))
          error_tok(name, "redefinition of %s", fn->name);

        clear_fn_obj_state(fn);
      }
    } else {
      if (attr->strg & SC_STATIC && !fn->is_static)
        error_tok(name, "static declaration follows a non-static declaration");
      if (is_def && fn->is_definition)
        error_tok(name, "redefinition of %s", fn->name);

      if (!fn->is_definition && !fn->is_gnu_inline)
        if (is_gnu_inline && (attr->strg & SC_EXTERN))
          fn->export_fn = false;
    }
  } else {
    fn = ent->val = new_gvar(get_ident(&cc1_arena, name), ty);
    fn->is_static = attr->strg & SC_STATIC;
    set_returns_twice(fn);
  }
  push_gvar_name(name, fn);

  fn->is_gnu_inline |= is_gnu_inline;

  aligned_attr(name, tok, attr, &fn->alt_align);
  symbol_attr(name, tok, attr, fn);
  func_attr(name, tok, attr, fn);
  return fn;
}

static void func_exportness(Obj *fn, VarAttr *attr, bool is_def) {
  if (!fn->is_static && !fn->export_fn && !scope->parent) {
    if (fn->is_gnu_inline) {
      if (is_def)
        fn->export_fn = !(attr->strg & SC_INLINE) || !(attr->strg & SC_EXTERN);
      else
        fn->export_fn = (attr->strg & SC_INLINE) && !(attr->strg & SC_EXTERN);
    } else {
      fn->export_fn = !(attr->strg & SC_INLINE) || (attr->strg & SC_EXTERN);
    }
  }
}

static void global_declaration(Token **rest, Token *tok, Type *basety, VarAttr *attr) {
  bool first = true;
  for (; comma_list(&tok, &tok, TK_SEMI, !first); first = false) {
    Token *name = NULL;
    Type *ty = declarator2(&tok, tok, basety, &name);

    bool is_fndef = first &&
                    ty->kind == TY_FUNC_INCMP &&
                    (tok->kind == TK_LCURLY || is_typename(tok));

    declarator3(basety, ty, false, is_fndef);

    if (ty->kind == TY_FUNC) {
      Obj *fn = func_prototype(tok, name, ty, attr, is_fndef);
      func_exportness(fn, attr, is_fndef);

      if (is_fndef) {
        func_definition(rest, tok, fn, ty);
        return;
      }
      assembler_name(&tok, tok, fn);
      continue;
    }

    chk_vardecl(ty, name, tok);
    chk_inline(attr, tok);
    ty = qual_constexpr(ty, attr, tok);

    if (is_vm_ty(ty))
      error_tok(name, "variably-modified type cannot be 'extern' or at file scope");

    bool is_definition = !(attr->strg & SC_EXTERN);
    if (!is_definition) {
      if (tok->kind == TK_EQ) {
        if (scope->parent)
          error_tok(tok, "extern variable cannot be initialized");
        is_definition = true;
      }
    }

    HashEntry *ent = hashmap_get_or_insert(&symbols, name->loc, name->len);
    Obj *var = ent->val;
    if (var) {
      if (!is_compatible_q(var->ty, ty, false))
        error_tok(name, "incompatible redeclaration");
      if ((!var->is_static && !!(attr->strg & SC_STATIC)) ||
          (var->is_static && !(attr->strg & (SC_STATIC | SC_EXTERN))))
        error_tok(name, "redeclaration has inconsistent 'static'");
      if ((var->kind == OBJ_TLS) != !!(attr->strg & SC_THREAD))
        error_tok(name, "redeclaration with%s thread local",
                  var->kind == OBJ_TLS ? "out" : "");

      if (!scope->parent)
        var->ty = composite_type(var->ty, ty, NULL, NULL);
    } else {
      var = ent->val = new_gvar(get_ident(&cc1_arena, name), ty);
      var->is_static = (attr->strg & SC_STATIC) || (attr->strg & SC_CONSTEXPR);
      if (attr->strg & SC_THREAD)
        var->kind = OBJ_TLS;
    }
    push_gvar_name(name, var);

    assembler_name(&tok, tok, var);
    aligned_attr(name, tok, attr, &var->alt_align);
    symbol_attr(name, tok, attr, var);

    if (!is_definition)
      continue;
    if (var->init_data) {
      if (tok->kind == TK_EQ)
        error_tok(tok, "redefinition of '%.*s'", name->len, name->loc);
      continue;
    }
    var->is_definition = true;

    if (attr->strg & SC_CONSTEXPR)
      constexpr_initializer(&tok, skip_tk(tok, TK_EQ), var, var);
    else if (tok->kind == TK_EQ)
      gvar_initializer(&tok, tok->next, var);
  }
  *rest = tok;
}

static Token *free_parsed_tok(Token *tok, Token *end) {
  while (tok != end) {
    for (Token *t = tok->attr_next; t;) {
      Token *t2 = t;
      t = t->attr_next;

      while (t2) {
        Token *tmp = t2;
        t2 = t2->next;
        free(tmp);
      }
    }
    Token *tmp = tok;
    tok = tok->next;

    if (!tmp->is_live)
      free(tmp);
  }
  return end;
}

Obj *parse(Token *tok) {
  ty_base_int = ty_int;
  eval_strictmode = ESM_ICE;

  Obj *glb_head = globals;
  Token *free_head = free_alloc ? tok : NULL;

  for (;;) {
    if (free_head)
      free_head = free_parsed_tok(free_head, tok);

    if (tok->kind == TK_EOF)
      break;

    if (consume_tk(&tok, tok, TK_SEMI))
      continue;

    if (tok->kind == TK_asm) {
      static Type ty = {.kind = TY_ASM};
      Obj *obj = new_gvar(NULL, &ty);
      obj->asm_name = str_tok(&tok, skip_tk(tok->next, TK_LPAREN))->str;
      obj->is_definition = true;
      tok = skip_tk(tok, TK_RPAREN);
      continue;
    }

    arena_on(&ast_arena);

    if (tok->kind == TK_PRAGMA) {
      pragma_pack(&tok, tok);
      arena_off(&ast_arena);
      continue;
    }

    if (tok->kind == TK_static_assert) {
      eval_static_assert(&tok, tok->next);
      tok = skip_tk(tok, TK_SEMI);
      arena_off(&ast_arena);
      continue;
    }

    VarAttr attr = {0};
    Type *basety = declspec(&tok, tok, &attr, SC_ALL | SC_INLINE);

    if (tok->kind == TK_SEMI) {
      chk_inline(&attr, tok);
      tok = tok->next;
      arena_off(&ast_arena);
      continue;
    }

    if (attr.strg & SC_TYPEDEF) {
      chk_inline(&attr, tok);
      parse_typedef(&tok, tok, basety, &attr);
      arena_off(&ast_arena);
      continue;
    }

    global_declaration(&tok, tok, basety, &attr);
    arena_off(&ast_arena);
  }

  return glb_head->next;
}
