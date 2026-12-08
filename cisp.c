#define _CRT_SECURE_NO_WARNINGS 1
#include <ctype.h>
#include <errno.h>
#include <float.h>
#include <math.h>
#include <limits.h>
#include <memory.h>
#include <setjmp.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#ifndef _MSC_VER
#include <inttypes.h>
#include <unistd.h>
#define _printf_(a, b) __attribute__((format(printf, a, b)))
#define NOINLINE __attribute__((noinline))
#else
#include <io.h>
#include <proces.h>
#define strdup(x) _strdup(x)
#define isatty(f) _isatty(f)
#define fileno(f) _fileno(f)
#define getpid() _getpid()
#define snprintf(b, n, f, ...) _snprintf(b, n, f, __VA_ARGS__)
#define _printf_(a, b)
#define NOINLINE
#endif

#ifdef _WIN32
#include <windows.h>
#endif

#define CISP_MAIN

#include "cisp.h"
#include "parser.h"
#include "util.h"

#define ILLEGAL_FUNCTION_CALL "illegal function call"

typedef struct _CONTINUATION {
  jmp_buf buf;
  NODE *value;
  int active;
} CONTINUATION;


static NODE *do_progn(ENV *env, NODE *alist);
static void func_cache_clear(void);

/* eval_node_dispatch returns &direct_tail for a tail call of an if branch
 * or a function body, with the form to evaluate next in direct_tail_next and
 * its environment (if new) in direct_tail_env. eval_node consumes it right
 * away, so a single static is enough and no TAIL node has to be allocated. */
static NODE direct_tail;
static NODE *direct_tail_next;
static ENV *direct_tail_env;
static char binop_of(f_do f);
static NODE *do_lambda(ENV *env, NODE *alist);
static NODE *run_call_cc(ENV *env, NODE *fn, NODE *args, CONTINUATION *cont);
static ITEM *find_item_in_env_chain(ENV *env, const char *k);
static long proper_list_length(NODE *x, int *improper);

static INLINE int arg_count_eq(NODE *alist, int n) {
  while (n > 0 && !node_isnull(alist)) {
    alist = alist->cdr;
    n--;
  }
  return n == 0 && node_isnull(alist);
}

static INLINE int arg_count_between(NODE *alist, int min_n, int max_n) {
  int count = 0;
  while (count < max_n && !node_isnull(alist)) {
    alist = alist->cdr;
    count++;
  }
  return count >= min_n && count <= max_n && node_isnull(alist);
}

static INLINE int node_isproper_list(NODE *node) {
  if (node_isnull(node))
    return 1;
  if (node->t == NODE_QUOTE || node->t == NODE_BQUOTE)
    return 1;
  while (node && node->t == NODE_CELL)
    node = node->cdr;
  return node_isnull(node);
}

static void buf_append_int_radix(BUFFER *buf, long value, unsigned int base) {
  char digits[] = "0123456789abcdef";
  char tmp[sizeof(unsigned long) * CHAR_BIT + 2];
  unsigned long u;
  size_t pos = 0;

  if (base < 2 || base > 16)
    return;

  if (value < 0) {
    buf_append(buf, "-");
    u = (unsigned long)(-(value + 1)) + 1;
  } else {
    u = (unsigned long)value;
  }

  do {
    tmp[pos++] = digits[u % base];
    u /= base;
  } while (u != 0);

  while (pos > 0) {
    char out[2];
    out[0] = tmp[--pos];
    out[1] = 0;
    buf_append(buf, out);
  }
}

static void dump_node(NODE *node) {
  BUFFER buf;
  buf_init(&buf);
  print_node(&buf, node, PRINT_QUOTED);
  puts(buf.ptr);
  buf_free(&buf);
}

static ENV *global_env(ENV *env) {
  static ENV *global;

  if (global == NULL) {
    while (env->p)
      env = env->p;
    global = env;
  }
  return global;
}

void skip_white(SCANNER *s) {
  int c;
  while (!s_eof(s)) {
    c = s_peek(s);
    if (c == -1)
      break;
    else if (isspace(c))
      s_getc(s);
    else if (c == ';') {
      s_getc(s);
      while (!s_eof(s) && s_peek(s) != '\n')
        s_getc(s);
    } else
      break;
  }
}

static NODE *node_freelist = NULL;
static NODE *all_nodes = NULL;
static unsigned short func_epoch = 1;
static int local_fn_envs; /* non-root environments with local functions */
static ENV *all_envs = NULL;
static ENV *env_freelist = NULL;

static void gc_mark_node(NODE *node);
static void gc_mark_env(ENV *env);
static void gc_collect(ENV *root);
static NOINLINE void free_node_zero(NODE *node);
static NOINLINE void free_env_zero(ENV *env);

/* Shared nodes for T, NIL and small integers. They are not on the GC lists
 * (gc_live == 0) and their reference count is never mutated by ref_node /
 * unref_node, so they are never recycled. Nothing modifies a node it did not
 * create, so sharing them is safe. */
#define SMALL_INT_MIN (-16)
#define SMALL_INT_MAX 1024
#define SHARED_REF (1 << 30)
static NODE shared_nodes[2 + SMALL_INT_MAX - SMALL_INT_MIN + 1];

/* Identifiers are interned (variable lookup relies on it too), so "&rest"
 * is recognized by its pointer */
static const char *rest_sym;

static void init_shared_nodes(void) {
  size_t i;
  rest_sym = intern("&rest");
  shared_nodes[0].t = NODE_NIL;
  shared_nodes[1].t = NODE_T;
  for (i = 2; i < sizeof(shared_nodes) / sizeof(shared_nodes[0]); i++) {
    shared_nodes[i].t = NODE_INT;
    shared_nodes[i].i = SMALL_INT_MIN + (long)(i - 2);
  }
  for (i = 0; i < sizeof(shared_nodes) / sizeof(shared_nodes[0]); i++)
    shared_nodes[i].r = SHARED_REF;
}

static INLINE void ref_node(NODE *node) {
  if (node->gc_live)
    node->r++;
}

static INLINE void unref_node(NODE *node) {
  if (node && node->gc_live && --node->r == 0)
    free_node_zero(node);
}

static INLINE void unref_env(ENV *env) {
  if (env && --env->r == 0) {
    if (!env->nf && !env->nm) {
      ENV *parent = env->p;
      int i;
      for (i = 0; i < env->nv; i++)
        unref_node(env->lv[i].v);
      env->nv = 0;
      env->gc_live = 0;
      env->p = env_freelist;
      env_freelist = env;
      if (parent && --parent->r == 0)
        free_env_zero(parent);
    } else {
      free_env_zero(env);
    }
  }
}

static INLINE NODE *bool_node(int v) {
  return &shared_nodes[v ? 1 : 0];
}

static INLINE NODE *int_node(long v) {
  NODE *nn;
  if (v >= SMALL_INT_MIN && v <= SMALL_INT_MAX)
    return &shared_nodes[v - SMALL_INT_MIN + 2];
  if (node_freelist) {
    nn = node_freelist;
    node_freelist = nn->cdr;
    nn->mark = 0;
    nn->epoch = 0;
    nn->cdr = NULL;
    nn->t = NODE_INT;
    nn->r = 1;
    nn->gc_live = 1;
    nn->i = v;
    return nn;
  }
  nn = new_node();
  nn->t = NODE_INT;
  nn->i = v;
  return nn;
}

static void free_node_edges(NODE *node) {
  if (!node)
    return;
  switch (node->t) {
  case NODE_LAMBDA:
  case NODE_QUOTE:
  case NODE_BQUOTE:
  case NODE_CELL:
    if (node->cdr && node->cdr->gc_live)
      node->cdr->r--;
    if (node->car && node->car->gc_live)
      node->car->r--;
    break;
  case NODE_STRING:
  case NODE_ERROR:
  case NODE_NIL:
  case NODE_T:
    free((void *)node->s);
    break;
  case NODE_CONTINUATION:
    free(node->v);
    break;
  case NODE_ENV:
    if (node->p)
      node->p->r--;
    free(node->name);
    break;
  case NODE_AREF:
    if (node->car && node->car->gc_live)
      node->car->r--;
    break;
  case NODE_TAIL:
    if (node->car && node->car->gc_live)
      node->car->r--;
    if (node->cdr)
      ((ENV *)node->cdr)->r--;
    break;
  default:
    break;
  }
}

static INLINE void recycle_node(NODE *node) {
  node->gc_live = 0;
  node->cdr = node_freelist;
  node_freelist = node;
}

NODE *new_node() {
  NODE *node;
  if (node_freelist) {
    node = node_freelist;
    node_freelist = node->cdr;
    /* clear everything but gc_next without calling memset */
    node->mark = 0;
    node->epoch = 0;
    node->car = NULL;
    node->cdr = NULL;
  } else {
    node = (NODE *)malloc(sizeof(NODE));
    memset(node, 0, sizeof(NODE));
    node->gc_next = all_nodes;
    all_nodes = node;
  }
  node->t = NODE_NIL;
  node->r = 1;
  node->gc_live = 1;
  return node;
}

static NODE *new_error(const char *msg) {
  NODE *node = new_node();
  node->t = NODE_ERROR;
  node->s = strdup(msg);
  return node;
}

_printf_(1, 0) static NODE *new_errorf(const char *fmt, ...) {
  char buf[BUFSIZ];
  va_list list;
  va_start(list, fmt);
  vsnprintf(buf, sizeof(buf) - 1, fmt, list);
  va_end(list);
  return new_error(buf);
}

static NODE *new_errorn(const char *msg, NODE *n) {
  NODE *node;
  BUFFER buf;
  buf_init(&buf);
  buf_append(&buf, msg);
  buf_append(&buf, ": ");
  print_node(&buf, n, PRINT_DEFAULT);
  node = new_error(buf.ptr);
  buf_free(&buf);
  return node;
}

ENV *new_env(ENV *p) {
  ENV *env;
  if (env_freelist) {
    /* keep the variable array allocated by the previous use */
    env = env_freelist;
    env_freelist = env->p;
    /* free_env_zero already cleared nv, nf, lf, nm, lm, mark */
    env->nv = 0;
    env->nf = 0;
    env->lf = NULL;
    env->nm = 0;
    env->lm = NULL;
    env->mark = 0;
  } else {
    env = (ENV *)malloc(sizeof(ENV));
    memset(env, 0, sizeof(ENV));
    env->lv = env->lv_inline;
    env->cv = ENV_INLINE_VARS;
    env->gc_next = all_envs;
    all_envs = env;
  }
  env->p = p;
  env->r = 1;
  env->gc_live = 1;
  if (p) {
    p->r++;
  } else {
    /* a root environment is created before anything is evaluated */
    init_shared_nodes();
  }
  return env;
}

static INLINE ENV *alloc_env(ENV *p) {
  ENV *env;
  if (env_freelist) {
    env = env_freelist;
    env_freelist = env->p;
    env->p = p;
    env->r = 1;
    env->gc_live = 1;
    if (p)
      p->r++;
    return env;
  }
  return new_env(p);
}

int node_narg(NODE *node) {
  int i = 0;
  if (node_isnull(node))
    return 0;
  i++;
  while (!node_isnull(node->cdr)) {
    node = node->cdr;
    i++;
  }
  return i;
}

static void print_args(BUFFER *buf, NODE *node, int mode) {
  while (node) {
    buf_append(buf, " ");
    print_node(buf, node->car, mode);
    node = node->cdr;
  }
}

#define PRINT_MAX_DEPTH 1000

static int print_depth = 0;

static void print_cell(BUFFER *buf, NODE *node, int mode) {
  NODE *slow = node;
  long step = 0;

  if (print_depth >= PRINT_MAX_DEPTH) {
    buf_append(buf, "...");
    return;
  }
  print_depth++;

  buf_append(buf, "(");

  while (node) {
    if (node->car)
      print_node(buf, node->car, mode);
    else
      buf_append(buf, "nil");
    if (node_isnull(node->cdr))
      break;
    if (node->cdr->t != NODE_CELL) {
      buf_append(buf, " . ");
      print_node(buf, node->cdr, mode);
      break;
    }
    buf_append(buf, " ");
    node = node->cdr;
    if (step++ & 1)
      slow = slow->cdr;
    if (node == slow) {
      buf_append(buf, "...");
      break;
    }
  }

  buf_append(buf, ")");
  print_depth--;
}

static void print_str(BUFFER *buf, NODE *node, int mode) {
  char tmp[2];
  const char *p;
  if (mode == PRINT_DEFAULT) {
    buf_append(buf, node->s);
    return;
  }
  p = node->s;
  if (!p) {
    buf_append(buf, "nil");
    return;
  }
  tmp[1] = 0;
  buf_append(buf, "\"");
  while (*p) {
    switch (*p) {
    case '\\':
      buf_append(buf, "\\\\");
      p++;
      continue;
      break;
    case '\n':
      buf_append(buf, "\\n");
      p++;
      continue;
      break;
    case '\b':
      buf_append(buf, "\\b");
      p++;
      continue;
      break;
    case '\f':
      buf_append(buf, "\\f");
      p++;
      continue;
      break;
    case '\r':
      buf_append(buf, "\\r");
      p++;
      continue;
      break;
    case '\t':
      buf_append(buf, "\\t");
      p++;
      continue;
      break;
    }
    tmp[0] = *p;
    buf_append(buf, tmp);
    p++;
  }
  buf_append(buf, "\"");
}

void print_node(BUFFER *buf, NODE *node, PRINT_MODE mode) {
  char tmp[DBL_MAX_10_EXP];
  if (!node) {
    buf_append(buf, "nil");
    return;
  }
  switch (node->t) {
  case NODE_CHARACTER:
    if (node->c == '\n')
      buf_append(buf, "#\\newline");
    else if (node->c == '\r')
      buf_append(buf, "#\\return");
    else if (node->c == ' ')
      buf_append(buf, "#\\space");
    else if (node->c == '\t')
      buf_append(buf, "#\\tab");
    else if (node->c == '\x0c')
      buf_append(buf, "#\\page");
    else {
      snprintf(tmp, sizeof(tmp) - 1, "#\\%c", node->c);
      buf_append(buf, tmp);
    }
    break;
  case NODE_INT:
    snprintf(tmp, sizeof(tmp) - 1, "%ld", node->i);
    buf_append(buf, tmp);
    break;
  case NODE_DOUBLE:
    snprintf(tmp, sizeof(tmp) - 1, "%lf", node->d);
    buf_append(buf, tmp);
    break;
  case NODE_STRING:
    print_str(buf, node, mode);
    break;
  case NODE_IDENT:
  case NODE_SPECIAL:
  case NODE_BUILTINFUNC:
    buf_append(buf, node->s);
    break;
  case NODE_NIL:
    buf_append(buf, "nil");
    break;
  case NODE_T:
    buf_append(buf, "t");
    break;
  case NODE_QUOTE:
    buf_append(buf, "'");
    print_node(buf, node->car, mode);
    break;
  case NODE_BQUOTE:
    buf_append(buf, "`");
    print_node(buf, node->car, mode);
    break;
  case NODE_CELL:
    print_cell(buf, node, mode);
    break;
  case NODE_AREF:
    buf_append(buf, "(aref");
    print_args(buf, node->car, mode);
    buf_append(buf, ")");
    break;
  case NODE_LAMBDA:
    buf_append(buf, "(lambda");
    print_args(buf, node->cdr, mode);
    buf_append(buf, ")");
    break;
  case NODE_CONTINUATION:
    buf_append(buf, "#<continuation>");
    break;
  default:
    buf_append(buf, "()");
    break;
  }
}

static NOINLINE void free_node_zero(NODE *node) {
  switch (node->t) {
  case NODE_LAMBDA:
  case NODE_QUOTE:
  case NODE_BQUOTE:
  case NODE_CELL:
    if (node->cdr)
      unref_node(node->cdr);
    if (node->car)
      unref_node(node->car);
    break;
  case NODE_ENV:
    if (node->p)
      unref_env(node->p);
    free(node->name);
    break;
  case NODE_AREF:
    if (node->car)
      unref_node(node->car);
    break;
  case NODE_TAIL:
    if (node->car)
      unref_node(node->car);
    if (node->cdr)
      unref_env((ENV *)node->cdr);
    break;
  default:
    free_node_edges(node);
    break;
  }
  recycle_node(node);
}

void free_node(NODE *node) { unref_node(node); }

static NOINLINE void free_env_zero(ENV *env) {
  int i;
  ENV *parent;
  for (i = 0; i < env->nv; i++) {
    unref_node(env->lv[i].v);
  }
  env->nv = 0;
  if (!env->nf && !env->nm) {
    /* the common case of a function call's environment */
    parent = env->p;
    env->gc_live = 0;
    env->p = env_freelist;
    env_freelist = env;
    if (parent)
      unref_env(parent);
    return;
  }
  if (env->nf) {
    func_cache_clear();
    if (env->p)
      local_fn_envs--;
  }
  for (i = 0; i < env->nf; i++) {
    unref_node(env->lf[i]->v);
    free((void *)env->lf[i]);
  }
  for (i = 0; i < env->nm; i++) {
    unref_node(env->lm[i]->v);
    free((void *)env->lm[i]);
  }
  /* lv is kept for reuse by new_env/alloc_env */
  if (env->lf)
    free((void *)env->lf);
  if (env->lm)
    free((void *)env->lm);
  env->nv = 0;
  env->nf = 0;
  env->nm = 0;
  env->lf = NULL;
  env->lm = NULL;
  parent = env->p;
  env->gc_live = 0;
  env->p = env_freelist;
  env_freelist = env;
  if (parent) {
    unref_env(parent);
  }
}

void free_env(ENV *env) { unref_env(env); }

static void gc_mark_env(ENV *env) {
  int i;

  if (!env || !env->gc_live || env->mark)
    return;
  env->mark = 1;
  for (i = 0; i < env->nv; i++) {
    gc_mark_node(env->lv[i].v);
  }
  for (i = 0; i < env->nf; i++) {
    gc_mark_node(env->lf[i]->v);
  }
  for (i = 0; i < env->nm; i++) {
    gc_mark_node(env->lm[i]->v);
  }
  gc_mark_env(env->p);
}

static void gc_mark_node(NODE *node) {
  if (!node || !node->gc_live || node->mark)
    return;
  node->mark = 1;
  switch (node->t) {
  case NODE_LAMBDA:
  case NODE_QUOTE:
  case NODE_BQUOTE:
  case NODE_CELL:
    gc_mark_node(node->car);
    gc_mark_node(node->cdr);
    break;
  case NODE_ENV:
    gc_mark_env(node->p);
    break;
  case NODE_AREF:
    gc_mark_node(node->car);
    break;
  case NODE_TAIL:
    gc_mark_node(node->car);
    gc_mark_env((ENV *)node->cdr);
    break;
  default:
    break;
  }
}

static void gc_collect(ENV *root) {
  NODE *node;
  ENV *env;

  for (node = all_nodes; node; node = node->gc_next)
    node->mark = 0;
  for (env = all_envs; env; env = env->gc_next)
    env->mark = 0;

  gc_mark_env(root);

  for (node = all_nodes; node; node = node->gc_next) {
    if (node->gc_live && !node->mark)
      free_node_edges(node);
  }
  for (env = all_envs; env; env = env->gc_next) {
    int i;
    if (!env->gc_live || env->mark)
      continue;
    for (i = 0; i < env->nv; i++) {
      if (env->lv[i].v && env->lv[i].v->gc_live)
        env->lv[i].v->r--;
    }
    for (i = 0; i < env->nf; i++) {
      if (env->lf[i]->v && env->lf[i]->v->gc_live)
        env->lf[i]->v->r--;
    }
    for (i = 0; i < env->nm; i++) {
      if (env->lm[i]->v && env->lm[i]->v->gc_live)
        env->lm[i]->v->r--;
    }
    if (env->p)
      env->p->r--;
  }

  for (node = all_nodes; node; node = node->gc_next) {
    if (node->gc_live && !node->mark)
      recycle_node(node);
  }
  for (env = all_envs; env; env = env->gc_next) {
    int i;
    if (!env->gc_live || env->mark)
      continue;
    if (env->nf) {
      func_cache_clear();
      if (env->p)
        local_fn_envs--;
    }
    for (i = 0; i < env->nf; i++) {
      free((void *)env->lf[i]);
    }
    for (i = 0; i < env->nm; i++) {
      free((void *)env->lm[i]);
    }
    if (env->lv && env->lv != env->lv_inline)
      free((void *)env->lv);
    free((void *)env->lf);
    free((void *)env->lm);
    env->nv = 0;
    env->cv = ENV_INLINE_VARS;
    env->nf = 0;
    env->nm = 0;
    env->lv = env->lv_inline;
    env->lf = NULL;
    env->lm = NULL;
    env->gc_live = 0;
    env->p = env_freelist;
    env_freelist = env;
  }
}

static int compare_item(const void *a, const void *b) {
  if ((*((ITEM **)a))->k == (*((ITEM **)b))->k)
    return 0;
  else if ((*((ITEM **)a))->k < (*((ITEM **)b))->k)
    return -1;
  else
    return 1;
}

static INLINE void add_item(ITEM ***ll, int *nl, const char *k, NODE *v,
                            int do_sort) {
  ITEM *ni = (ITEM *)malloc(sizeof(ITEM));
  memset(ni, 0, sizeof(ITEM));
  ni->k = k;
  ni->v = v;
  *ll = (ITEM **)realloc(*ll, sizeof(ITEM *) * (*nl + 1));
  (*ll)[*nl] = ni;
  (*nl)++;
  if (do_sort)
    qsort(*ll, *nl, sizeof(ITEM *), compare_item);
}

static INLINE ITEM *find_item_linear(ITEM *ll, int nl, const char *k) {
  int i;
  for (i = 0; i < nl; i++) {
    if (ll[i].k == k) {
      return &ll[i];
    }
  }
  return NULL;
}

static INLINE ITEM *find_item(ITEM **ll, int nl, const char *k) {
  int left, right, mid;

  left = 0;
  right = nl - 1;
  while (left <= right) {
    mid = (left + right) / 2;
    if (ll[mid]->k == k) {
      return ll[mid];
    } else if (ll[mid]->k < k) {
      left = mid + 1;
    } else {
      right = mid - 1;
    }
  }
  return NULL;
}

static NODE *look_ident(ENV *env, const char *k) {
  ITEM *ni;

  if (!k)
    return NULL;

  ni = find_item_linear(env->lv, env->nv, k);
  if (ni) {
    ref_node(ni->v);
    return ni->v;
  }

  if (env->p)
    return look_ident(env->p, k);

  return NULL;
}

/* Cache of functions found in the global environment, keyed by the interned
 * name. Freeing an environment with functions or redefining a function
 * clears the cache. */
#define FUNC_CACHE_SIZE 256
static struct {
  const char *k;
  NODE *v;
} func_cache[FUNC_CACHE_SIZE];

/* Identifiers also cache the function they name (fn_cache), valid while
 * their epoch equals func_epoch and no environment other than the root has
 * local functions (flet/labels), since those could shadow it. */
static void func_cache_clear(void) {
  NODE *node;

  memset(func_cache, 0, sizeof(func_cache));
  if (++func_epoch == 0xFFFF) {
    /* reset identifier caches before the epoch wraps around */
    for (node = all_nodes; node; node = node->gc_next)
      if (node->t == NODE_IDENT)
        node->epoch = 0;
    func_epoch = 1;
  }
}

/* Like look_func but does not take a reference to the returned node */
static NODE *look_func_noref(ENV *env, const char *k) {
  ITEM *ni;
  size_t h;

  if (!k)
    return NULL;

  while (env->p) {
    if (env->nf) {
      ni = find_item(env->lf, env->nf, k);
      if (ni)
        return ni->v;
    }
    env = env->p;
  }

  h = ((uintptr_t)k >> 4) % FUNC_CACHE_SIZE;
  if (func_cache[h].k == k)
    return func_cache[h].v;
  ni = find_item(env->lf, env->nf, k);
  if (!ni)
    return NULL;
  func_cache[h].k = k;
  func_cache[h].v = ni->v;
  return ni->v;
}

static NODE *look_func_ident(ENV *env, NODE *id) {
  NODE *fn;

  if (!local_fn_envs && id->epoch == func_epoch)
    return id->fn_cache;
  fn = look_func_noref(env, id->s);
  if (fn && !local_fn_envs) {
    id->fn_cache = fn;
    id->epoch = func_epoch;
  }
  return fn;
}

static NODE *look_func(ENV *env, const char *k) {
  NODE *x = look_func_noref(env, k);
  if (x)
    ref_node(x);
  return x;
}

static NODE *look_macro(ENV *env, const char *k) {
  ENV *global;
  ITEM *ni;

  if (!k)
    return NULL;

  global = global_env(env);
  ni = find_item(global->lm, global->nm, k);
  if (ni) {
    ref_node(ni->v);
    return ni->v;
  }

  return NULL;
}

void add_variable(ENV *env, const char *k, NODE *node) {
  ITEM *ni = find_item_linear(env->lv, env->nv, k);
  if (ni) {
    unref_node(ni->v);
    ni->v = node;
    return;
  }
  if (env->nv >= env->cv) {
    int newcv = env->cv ? env->cv * 2 : ENV_INLINE_VARS;
    if (env->lv == env->lv_inline) {
      ITEM *grown = (ITEM *)malloc(sizeof(ITEM) * newcv);
      memcpy(grown, env->lv_inline, sizeof(ITEM) * env->nv);
      env->lv = grown;
    } else {
      env->lv = (ITEM *)realloc(env->lv, sizeof(ITEM) * newcv);
    }
    env->cv = newcv;
  }
  ni = &env->lv[env->nv++];
  ni->k = k;
  ni->v = node;
}

void add_function(ENV *env, const char *k, NODE *node) {
  ITEM *ni = find_item(env->lf, env->nf, k);
  if (ni) {
    func_cache_clear();
    free_node(ni->v);
    ni->v = node;
    return;
  }
  if (env->p && !env->nf) {
    local_fn_envs++;
    func_cache_clear();
  }
  add_item(&env->lf, &env->nf, k, node, 1);
}

void add_macro(ENV *env, const char *k, NODE *node) {
  ITEM *ni = find_item(env->lm, env->nm, k);
  if (ni) {
    free_node(ni->v);
    ni->v = node;
    return;
  }
  add_item(&env->lm, &env->nm, k, node, 1);
}

static long int_value(ENV *env, NODE *node, NODE **err) {
  long r = 0;
  UNUSED(env);
  if (*err)
    return 0;
  switch (node->t) {
  case NODE_ERROR:
    *err = node;
    return 0;
  case NODE_INT:
    r = node->i;
    break;
  case NODE_DOUBLE:
    r = (long)node->d;
    break;
  default:
    *err = new_error("malformed number");
    break;
  }
  return r;
}

static double double_value(ENV *env, NODE *node, NODE **err) {
  double r = 0;
  UNUSED(env);
  if (*err)
    return 0;
  switch (node->t) {
  case NODE_ERROR:
    *err = node;
    return 0;
  case NODE_INT:
    r = (double)node->i;
    break;
  case NODE_DOUBLE:
    r = node->d;
    break;
  default:
    *err = new_error("malformed number");
    break;
  }
  return r;
}

static NODE *eval_list(ENV *env, NODE *list) {
  NODE *head = NULL, *prev = NULL, *child, *cur;

  while (!node_isnull(list)) {
    child = eval_node(env, list->car);
    if (child->t == NODE_ERROR) {
      free_node(head);
      return child;
    }
    cur = new_node();
    cur->t = NODE_CELL;
    cur->car = child;
    if (prev)
      prev->cdr = cur;
    else
      head = cur;
    prev = cur;
    list = list->cdr;
  }

  if (head)
    return head;

  return new_node();
}

static NODE *do_plus(ENV *env, NODE *alist) {
  NODE *nn, *c, *err = NULL;

  nn = new_node();
  nn->t = NODE_INT;
  nn->i = 0;

  while (!node_isnull(alist)) {
    c = alist->car;
    if (nn->t == NODE_INT) {
      if (c->t == NODE_DOUBLE) {
        nn->d = double_value(env, nn, &err) + double_value(env, c, &err);
        nn->t = c->t;
      } else
        nn->i += int_value(env, c, &err);
    } else {
      nn->d += double_value(env, c, &err);
    }
    if (err) {
      free_node(nn);
      return err;
    }
    alist = alist->cdr;
  }
  return nn;
}

static NODE *do_minus(ENV *env, NODE *alist) {
  NODE *nn, *c, *err = NULL;

  if (node_isnull(alist))
    return new_errorn("malformed -", alist);

  c = alist->car;
  nn = new_node();
  nn->t = c->t;
  switch (nn->t) {
  case NODE_INT:
    nn->i = c->i;
    break;
  case NODE_DOUBLE:
    nn->d = c->d;
    break;
  default:
    free_node(nn);
    return new_error("malformed number");
  }

  alist = alist->cdr;
  if (node_isnull(alist)) {
    if (nn->t == NODE_INT)
      nn->i = -nn->i;
    else
      nn->d = -nn->d;
    return nn;
  }

  while (!node_isnull(alist)) {
    c = alist->car;
    if (nn->t == NODE_INT) {
      if (c->t == NODE_DOUBLE) {
        nn->d = double_value(env, nn, &err) - double_value(env, c, &err);
        nn->t = c->t;
      } else
        nn->i -= int_value(env, c, &err);
    } else {
      nn->d -= double_value(env, c, &err);
    }
    if (err) {
      free_node(nn);
      return err;
    }
    alist = alist->cdr;
  }
  return nn;
}

static NODE *do_mul(ENV *env, NODE *alist) {
  NODE *nn, *c, *err = NULL;

  nn = new_node();
  nn->t = NODE_INT;
  nn->i = 1;

  while (!node_isnull(alist)) {
    c = alist->car;
    if (nn->t == NODE_INT) {
      if (c->t == NODE_DOUBLE) {
        nn->d = double_value(env, nn, &err) * double_value(env, c, &err);
        nn->t = c->t;
      } else
        nn->i *= int_value(env, c, &err);
    } else {
      nn->d *= double_value(env, c, &err);
    }
    if (err) {
      free_node(nn);
      return err;
    }
    alist = alist->cdr;
  }
  return nn;
}

static NODE *do_div(ENV *env, NODE *alist) {
  NODE *nn, *c, *err = NULL;

  if (node_isnull(alist))
    return new_errorn("malformed /", alist);

  c = alist->car;
  nn = new_node();
  nn->t = c->t;
  switch (nn->t) {
  case NODE_INT:
    nn->i = c->i;
    break;
  case NODE_DOUBLE:
    nn->d = c->d;
    break;
  default:
    free_node(nn);
    return new_error("malformed number");
  }

  alist = alist->cdr;
  if (node_isnull(alist)) {
    if (nn->t == NODE_INT) {
      if (nn->i == 0) {
        free_node(nn);
        return new_error("division by zero");
      }
      nn->d = 1.0 / (double)nn->i;
      nn->t = NODE_DOUBLE;
    } else {
      if (nn->d == 0.0) {
        free_node(nn);
        return new_error("division by zero");
      }
      nn->d = 1.0 / nn->d;
    }
    return nn;
  }

  while (!node_isnull(alist)) {
    c = alist->car;
    if (nn->t == NODE_INT) {
      if (c->t == NODE_DOUBLE) {
        double dv = double_value(env, c, &err);
        if (err) { free_node(nn); return err; }
        if (dv == 0.0) { free_node(nn); return new_error("division by zero"); }
        nn->d = double_value(env, nn, &err) / dv;
        nn->t = c->t;
      } else {
        long iv = int_value(env, c, &err);
        if (err) { free_node(nn); return err; }
        if (iv == 0) { free_node(nn); return new_error("division by zero"); }
        if (nn->i % iv != 0) {
          nn->d = (double)nn->i / (double)iv;
          nn->t = NODE_DOUBLE;
        } else {
          nn->i /= iv;
        }
      }
    } else {
      double dv = double_value(env, c, &err);
      if (err) { free_node(nn); return err; }
      if (dv == 0.0) { free_node(nn); return new_error("division by zero"); }
      nn->d /= dv;
    }
    alist = alist->cdr;
  }
  return nn;
}

static NODE *do_plus1(ENV *env, NODE *alist) {
  NODE *x, *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed 1+", alist);

  x = alist->car;
  if (x->t == NODE_INT)
    return int_node(x->i + 1);
  if (x->t == NODE_DOUBLE) {
    c = new_node();
    c->t = NODE_DOUBLE;
    c->d = x->d + 1.0;
    return c;
  }
  return new_error("malformed number");
}

static NODE *do_minus1(ENV *env, NODE *alist) {
  NODE *x, *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed 1-", alist);

  x = alist->car;
  if (x->t == NODE_INT)
    return int_node(x->i - 1);
  if (x->t == NODE_DOUBLE) {
    c = new_node();
    c->t = NODE_DOUBLE;
    c->d = x->d - 1.0;
    return c;
  }
  return new_error("malformed number");
}

static NODE *do_and(ENV *env, NODE *alist) {
  NODE *c;

  c = NULL;
  while (!node_isnull(alist)) {
    if (c)
      free_node(c);
    c = eval_node(env, alist->car);
    if (c->t == NODE_ERROR || c->t == NODE_NIL)
      break;
    alist = alist->cdr;
  }
  if (c)
    return c;
  c = new_node();
  c->t = NODE_T;
  return c;
}

static NODE *do_or(ENV *env, NODE *alist) {
  NODE *c;

  c = NULL;
  while (!node_isnull(alist)) {
    if (c)
      free_node(c);
    c = eval_node(env, alist->car);
    if (c->t == NODE_ERROR || c->t != NODE_NIL)
      break;
    alist = alist->cdr;
  }
  if (c)
    return c;
  return new_node();
}

static NODE *do_not(ENV *env, NODE *alist) {
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed not", alist);

  return bool_node(node_isnull(alist->car));
}

static NODE *do_null(ENV *env, NODE *alist) {
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed null", alist);

  return bool_node(node_isnull(alist->car));
}

static NODE *do_atom(ENV *env, NODE *alist) {
  NODE *x, *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed atom", alist);

  x = alist->car;
  c = new_node();
  if (x->t != NODE_QUOTE && x->t != NODE_BQUOTE && x->t != NODE_CELL)
    c->t = NODE_T;
  return c;
}

static NODE *do_symbolp(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed symbolp", alist);

  c = new_node();
  if (alist->car->t == NODE_IDENT)
    c->t = NODE_T;
  return c;
}

static NODE *do_numberp(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed numberp", alist);

  c = new_node();
  if (alist->car->t == NODE_INT || alist->car->t == NODE_DOUBLE)
    c->t = NODE_T;
  return c;
}

static NODE *do_stringp(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed stringp", alist);

  c = new_node();
  if (alist->car->t == NODE_STRING)
    c->t = NODE_T;
  return c;
}

static NODE *do_functionp(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed functionp", alist);

  c = new_node();
  switch (alist->car->t) {
  case NODE_BUILTINFUNC:
  case NODE_SPECIAL:
  case NODE_LAMBDA:
  case NODE_CONTINUATION:
    c->t = NODE_T;
    break;
  default:
    break;
  }
  return c;
}

static NODE *do_listp(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed listp", alist);

  c = new_node();
  if (node_isproper_list(alist->car))
    c->t = NODE_T;
  return c;
}

static NODE *do_evenp(ENV *env, NODE *alist) {
  NODE *c, *err = NULL;

  if (!arg_count_eq(alist, 1) || alist->car->t != NODE_INT)
    return new_errorn("malformed evenp", alist);

  c = new_node();
  if (int_value(env, alist->car, &err) % 2 == 0) {
    c->t = NODE_T;
  }
  if (err) {
    free_node(c);
    return err;
  }
  return c;
}

static NODE *do_oddp(ENV *env, NODE *alist) {
  NODE *c, *err = NULL;

  if (!arg_count_eq(alist, 1) || alist->car->t != NODE_INT)
    return new_errorn("malformed oddp", alist);

  c = new_node();
  if (int_value(env, alist->car, &err) % 2 != 0) {
    c->t = NODE_T;
  }
  if (err) {
    free_node(c);
    return err;
  }
  return c;
}

static NODE *do_mod(ENV *env, NODE *alist) {
  NODE *c, *err = NULL;
  long lhs, rhs;

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed mod", alist);

  lhs = int_value(env, alist->car, &err);
  rhs = int_value(env, alist->cdr->car, &err);
  if (err)
    return err;

  if (rhs == 0)
    return new_errorn("malformed mod", alist);

  c = new_node();
  c->t = NODE_INT;
#if LONG_MIN < -LONG_MAX
  c->i = (lhs == LONG_MIN && rhs == -1) ? 0 : lhs % rhs;
#else
  c->i = lhs % rhs;
#endif
  if (c->i != 0 && ((c->i < 0) != (rhs < 0)))
    c->i += rhs;
  return c;
}

static NODE *do_rem(ENV *env, NODE *alist) {
  NODE *c, *err = NULL;
  long lhs, rhs;

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed rem", alist);

  lhs = int_value(env, alist->car, &err);
  rhs = int_value(env, alist->cdr->car, &err);
  if (err)
    return err;

  if (rhs == 0)
    return new_errorn("malformed rem", alist);

  c = new_node();
  c->t = NODE_INT;
#if LONG_MIN < -LONG_MAX
  c->i = (lhs == LONG_MIN && rhs == -1) ? 0 : lhs % rhs;
#else
  c->i = lhs % rhs;
#endif
  return c;
}

static NODE *do_max_min(ENV *env, NODE *alist, int is_max, const char *msg) {
  NODE *c, *best = NULL, *nn, *err = NULL;
  double bv = 0, cv;

  if (node_isnull(alist))
    return new_errorn(msg, alist);

  while (!node_isnull(alist)) {
    c = alist->car;
    if (c->t != NODE_INT && c->t != NODE_DOUBLE)
      return new_errorn(msg, alist);
    cv = double_value(env, c, &err);
    if (err)
      return err;
    if (!best || (is_max ? cv > bv : cv < bv)) {
      best = c;
      bv = cv;
    }
    alist = alist->cdr;
  }

  nn = new_node();
  nn->t = best->t;
  if (best->t == NODE_INT)
    nn->i = best->i;
  else
    nn->d = best->d;
  return nn;
}

static NODE *do_max(ENV *env, NODE *alist) {
  return do_max_min(env, alist, 1, "malformed max");
}

static NODE *do_min(ENV *env, NODE *alist) {
  return do_max_min(env, alist, 0, "malformed min");
}

static NODE *do_abs(ENV *env, NODE *alist) {
  NODE *c, *nn;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed abs", alist);

  c = alist->car;
  nn = new_node();
  if (c->t == NODE_INT) {
    nn->t = NODE_INT;
    nn->i = c->i < 0 ? -c->i : c->i;
  } else if (c->t == NODE_DOUBLE) {
    nn->t = NODE_DOUBLE;
    nn->d = fabs(c->d);
  } else {
    free_node(nn);
    return new_errorn("malformed abs", alist);
  }
  return nn;
}

static NODE *do_expt(ENV *env, NODE *alist) {
  NODE *b, *e, *nn;
  UNUSED(env);

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed expt", alist);

  b = alist->car;
  e = alist->cdr->car;
  if ((b->t != NODE_INT && b->t != NODE_DOUBLE) ||
      (e->t != NODE_INT && e->t != NODE_DOUBLE))
    return new_errorn("malformed expt", alist);

  nn = new_node();
  if (b->t == NODE_INT && e->t == NODE_INT && e->i >= 0) {
    long r = 1, base = b->i, n = e->i;
    while (n) {
      if (n & 1)
        r *= base;
      n >>= 1;
      if (n)
        base *= base;
    }
    nn->t = NODE_INT;
    nn->i = r;
  } else {
    nn->t = NODE_DOUBLE;
    nn->d = pow(b->t == NODE_INT ? (double)b->i : b->d,
                e->t == NODE_INT ? (double)e->i : e->d);
  }
  return nn;
}

static NODE *do_sqrt(ENV *env, NODE *alist) {
  NODE *c, *nn;
  double v;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed sqrt", alist);

  c = alist->car;
  if (c->t == NODE_INT)
    v = (double)c->i;
  else if (c->t == NODE_DOUBLE)
    v = c->d;
  else
    return new_errorn("malformed sqrt", alist);
  if (v < 0)
    return new_errorn("malformed sqrt", alist);

  nn = new_node();
  nn->t = NODE_DOUBLE;
  nn->d = sqrt(v);
  return nn;
}

static NODE *do_if(ENV *env, NODE *alist) {
  NODE *c;
  int r = 0, has_else;

  if (!arg_count_between(alist, 2, 3))
    return new_errorn("malformed if", alist);
  has_else = !node_isnull(alist->cdr->cdr);

  c = eval_node(env, alist->car);
  if (c->t == NODE_ERROR)
    return c;
  r = !node_isnull(c);
  free_node(c);
  if (!has_else) {
    if (r) {
      NODE *tail = new_node();
      tail->t = NODE_TAIL;
      tail->car = alist->cdr->car;
      tail->cdr = NULL;
      return tail;
    }
    return new_node();
  }
  {
    NODE *tail = new_node();
    tail->t = NODE_TAIL;
    tail->car = r ? alist->cdr->car : alist->cdr->cdr->car;
    tail->cdr = NULL;
    return tail;
  }
}

static NODE *do_incf_decf(ENV *env, NODE *alist, int sign, const char *msg) {
  NODE *x, *c, *nn;
  ITEM *ni;

  if (node_narg(alist) != 2 || alist->car->t != NODE_IDENT)
    return new_errorn(msg, alist);

  x = alist->car;
  ni = find_item_in_env_chain(env, x->s);
  if (!ni)
    return new_errorn("invalid identifier", x);
  if (ni->v->t != NODE_INT && ni->v->t != NODE_DOUBLE)
    return new_errorn("invalid type", alist);

  c = eval_node(env, alist->cdr->car);
  if (c->t == NODE_ERROR)
    return c;
  if (c->t != NODE_INT && c->t != NODE_DOUBLE) {
    free_node(c);
    return new_errorn(msg, alist);
  }

  nn = new_node();
  if (ni->v->t == NODE_DOUBLE || c->t == NODE_DOUBLE) {
    nn->t = NODE_DOUBLE;
    nn->d = (ni->v->t == NODE_DOUBLE ? ni->v->d : (double)ni->v->i) +
            sign * (c->t == NODE_DOUBLE ? c->d : (double)c->i);
  } else {
    nn->t = NODE_INT;
    nn->i = ni->v->i + sign * c->i;
  }
  unref_node(c);
  unref_node(ni->v);
  ni->v = nn;
  ref_node(nn);
  return nn;
}

static NODE *do_incf(ENV *env, NODE *alist) {
  return do_incf_decf(env, alist, 1, "malformed incf");
}

static NODE *do_decf(ENV *env, NODE *alist) {
  return do_incf_decf(env, alist, -1, "malformed decf");
}

static NODE *do_ordered(ENV *env, NODE *alist, int op, const char *msg) {
  NODE *nn, *err = NULL;
  double prev, cur;
  int ok;

  if (node_narg(alist) < 1)
    return new_errorn(msg, alist);

  prev = double_value(env, alist->car, &err);
  if (err)
    return err;

  nn = new_node();
  nn->t = NODE_T;
  for (alist = alist->cdr; !node_isnull(alist); alist = alist->cdr) {
    cur = double_value(env, alist->car, &err);
    if (err) {
      free_node(nn);
      return err;
    }
    switch (op) {
    case 0:
      ok = prev < cur;
      break;
    case 1:
      ok = prev <= cur;
      break;
    case 2:
      ok = prev > cur;
      break;
    default:
      ok = prev >= cur;
      break;
    }
    if (!ok) {
      nn->t = NODE_NIL;
      break;
    }
    prev = cur;
  }
  return nn;
}

static NODE *do_lt(ENV *env, NODE *alist) {
  return do_ordered(env, alist, 0, "malformed <");
}

static NODE *do_le(ENV *env, NODE *alist) {
  return do_ordered(env, alist, 1, "malformed <=");
}

static NODE *do_gt(ENV *env, NODE *alist) {
  return do_ordered(env, alist, 2, "malformed >");
}

static NODE *do_ge(ENV *env, NODE *alist) {
  return do_ordered(env, alist, 3, "malformed >=");
}

static int node_value_eq(ENV *env, NODE *lhs, NODE *rhs, NODE **err) {
  switch (lhs->t) {
  case NODE_CHARACTER:
    if (rhs->t != NODE_CHARACTER) {
      *err = new_error("illegal comparing");
      return 0;
    }
    return lhs->c == rhs->c;
  case NODE_INT:
    if (rhs->t == NODE_DOUBLE)
      return double_value(env, lhs, err) == double_value(env, rhs, err);
    return int_value(env, lhs, err) == int_value(env, rhs, err);
  case NODE_DOUBLE:
    return double_value(env, lhs, err) == double_value(env, rhs, err);
  case NODE_STRING:
    if (rhs->t != NODE_STRING)
      return 0;
    return !strcmp(lhs->s, rhs->s);
  default:
    *err = new_error("illegal comparing");
    return 0;
  }
}

static NODE *do_eq(ENV *env, NODE *alist) {
  NODE *nn, *err = NULL;

  if (node_narg(alist) < 1)
    return new_errorn("malformed =", alist);

  nn = new_node();
  nn->t = NODE_T;
  for (; !node_isnull(alist->cdr); alist = alist->cdr) {
    if (!node_value_eq(env, alist->car, alist->cdr->car, &err)) {
      if (err) {
        free_node(nn);
        return err;
      }
      nn->t = NODE_NIL;
      break;
    }
    if (err) {
      free_node(nn);
      return err;
    }
  }
  return nn;
}

static int node_eql(NODE *a, NODE *b) {
  if (a == b)
    return 1;
  if (node_isnull(a) || node_isnull(b))
    return node_isnull(a) && node_isnull(b);
  if (a->t != b->t)
    return 0;
  switch (a->t) {
  case NODE_T:
    return 1;
  case NODE_INT:
    return a->i == b->i;
  case NODE_DOUBLE:
    return a->d == b->d;
  case NODE_CHARACTER:
    return a->c == b->c;
  case NODE_IDENT:
    return a->s == b->s;
  default:
    return 0;
  }
}

static int node_equal(NODE *a, NODE *b) {
  if (node_eql(a, b))
    return 1;
  if (node_isnull(a) || node_isnull(b))
    return 0;
  if (a->t != b->t)
    return 0;
  if (a->t == NODE_STRING)
    return a->s && b->s && strcmp(a->s, b->s) == 0;
  if (a->t == NODE_CELL) {
    while (!node_isnull(a) && a->t == NODE_CELL && !node_isnull(b) &&
           b->t == NODE_CELL) {
      if (!node_equal(a->car, b->car))
        return 0;
      a = a->cdr;
      b = b->cdr;
      if (node_eql(a, b))
        return 1;
    }
    if (node_isnull(a) && node_isnull(b))
      return 1;
    if (node_isnull(a) || node_isnull(b))
      return 0;
    return node_equal(a, b);
  }
  return 0;
}

static NODE *do_eq_ident(ENV *env, NODE *alist) {
  NODE *a, *b, *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed eq", alist);
  a = alist->car;
  b = alist->cdr->car;
  c = new_node();
  if (a == b || (!node_isnull(a) && !node_isnull(b) && a->t == b->t &&
                 a->t != NODE_DOUBLE && node_eql(a, b)) ||
      (node_isnull(a) && node_isnull(b)))
    c->t = NODE_T;
  return c;
}

static NODE *do_eql(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed eql", alist);
  c = new_node();
  if (node_eql(alist->car, alist->cdr->car))
    c->t = NODE_T;
  return c;
}

static NODE *do_equal(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed equal", alist);
  c = new_node();
  if (node_equal(alist->car, alist->cdr->car))
    c->t = NODE_T;
  return c;
}

typedef struct _CATCH_FRAME {
  jmp_buf buf;
  NODE *tag;
  NODE *value;
  struct _CATCH_FRAME *prev;
} CATCH_FRAME;

static CATCH_FRAME *catch_stack = NULL;

static NODE *do_catch(ENV *env, NODE *alist) {
  CATCH_FRAME frame;
  NODE *volatile tag;
  NODE *volatile result = NULL;

  if (node_narg(alist) < 1)
    return new_errorn("malformed catch", alist);

  tag = eval_node(env, alist->car);
  if (tag->t == NODE_ERROR)
    return (NODE *)tag;

  frame.tag = (NODE *)tag;
  frame.value = NULL;
  frame.prev = catch_stack;
  catch_stack = &frame;

  if (setjmp(frame.buf) == 0) {
    NODE *c = do_progn(env, alist->cdr);
    if (c->t == NODE_TAIL)
      c = eval_node(env, c);
    result = c;
  } else {
    result = frame.value;
  }

  catch_stack = frame.prev;
  free_node((NODE *)tag);
  if (!result)
    result = new_node();
  return (NODE *)result;
}

static NODE *do_throw(ENV *env, NODE *alist) {
  NODE *tag, *value;
  CATCH_FRAME *f;

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed throw", alist);

  tag = eval_node(env, alist->car);
  if (tag->t == NODE_ERROR)
    return tag;
  value = eval_node(env, alist->cdr->car);
  if (value->t == NODE_ERROR) {
    free_node(tag);
    return value;
  }

  for (f = catch_stack; f; f = f->prev) {
    if (node_eql(f->tag, tag)) {
      free_node(tag);
      f->value = value;
      longjmp(f->buf, 1);
    }
  }

  free_node(tag);
  free_node(value);
  return new_errorn("no catch for throw", alist);
}

static NODE *do_string_eq(ENV *env, NODE *alist) {
  NODE *a, *b, *c;
  UNUSED(env);

  if (!arg_count_eq(alist, 2))
    return new_errorn("malformed string=", alist);
  a = alist->car;
  b = alist->cdr->car;
  if (a->t != NODE_STRING || b->t != NODE_STRING)
    return new_errorn("malformed string=", alist);
  c = new_node();
  if (strcmp(a->s, b->s) == 0)
    c->t = NODE_T;
  return c;
}

static NODE *do_string_case(ENV *env, NODE *alist, int up, const char *msg) {
  NODE *x, *c;
  char *p;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn(msg, alist);
  x = alist->car;
  if (x->t != NODE_STRING)
    return new_errorn(msg, alist);
  c = new_node();
  c->t = NODE_STRING;
  c->s = strdup(x->s);
  for (p = c->s; *p; p++)
    *p = up ? toupper((unsigned char)*p) : tolower((unsigned char)*p);
  return c;
}

static NODE *do_string_upcase(ENV *env, NODE *alist) {
  return do_string_case(env, alist, 1, "malformed string-upcase");
}

static NODE *do_string_downcase(ENV *env, NODE *alist) {
  return do_string_case(env, alist, 0, "malformed string-downcase");
}

static NODE *do_subseq(ENV *env, NODE *alist) {
  NODE *x, *c, *err = NULL;
  long start, end = -1;
  int narg;
  UNUSED(env);

  narg = node_narg(alist);
  if (narg != 2 && narg != 3)
    return new_errorn("malformed subseq", alist);

  x = alist->car;
  start = int_value(env, alist->cdr->car, &err);
  if (!err && narg == 3)
    end = int_value(env, alist->cdr->cdr->car, &err);
  if (err)
    return err;
  if (start < 0 || (narg == 3 && end < start))
    return new_errorn("malformed subseq", alist);

  if (x->t == NODE_STRING) {
    long len = (long)strlen(x->s);
    if (end < 0)
      end = len;
    if (start > len || end > len)
      return new_errorn("malformed subseq", alist);
    c = new_node();
    c->t = NODE_STRING;
    c->s = (char *)malloc(end - start + 1);
    memcpy(c->s, x->s + start, end - start);
    c->s[end - start] = 0;
    return c;
  }
  if (x->t == NODE_CELL || x->t == NODE_NIL) {
    NODE *head = NULL, *tail = NULL, *nc;
    long i = 0;
    for (; !node_isnull(x) && x->t == NODE_CELL && (end < 0 || i < end);
         x = x->cdr, i++) {
      if (i < start)
        continue;
      nc = new_node();
      nc->t = NODE_CELL;
      nc->car = x->car;
      if (nc->car)
        ref_node(nc->car);
      if (head == NULL)
        head = tail = nc;
      else {
        tail->cdr = nc;
        tail = nc;
      }
    }
    if (i < start || (end >= 0 && i < end)) {
      if (head)
        free_node(head);
      return new_errorn("malformed subseq", alist);
    }
    if (head)
      return head;
    return new_node();
  }
  return new_errorn("malformed subseq", alist);
}

static NODE *do_prin1(ENV *env, NODE *alist) {
  NODE *c;
  BUFFER buf;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed print", alist);

  c = alist->car;

  buf_init(&buf);
  print_node(&buf, c, PRINT_QUOTED);
  printf("%s", buf.ptr);
  buf_free(&buf);

  ref_node(c);
  return c;
}

static NODE *do_print(ENV *env, NODE *alist) {
  NODE *c;
  BUFFER buf;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed print", alist);

  c = alist->car;

  buf_init(&buf);
  print_node(&buf, c, PRINT_QUOTED);
  puts("");
  printf("%s ", buf.ptr);
  buf_free(&buf);

  ref_node(c);
  return c;
}

static NODE *do_println(ENV *env, NODE *alist) {
  NODE *c;
  BUFFER buf;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed println", alist);

  c = alist->car;

  buf_init(&buf);
  print_node(&buf, c, PRINT_QUOTED);
  puts(buf.ptr);
  buf_free(&buf);

  ref_node(c);
  return c;
}

static NODE *do_terpri(ENV *env, NODE *alist) {
  UNUSED(env);

  if (node_narg(alist) != 0)
    return new_errorn("malformed terpri", alist);

  putchar('\n');
  return new_node();
}

static NODE *do_princ(ENV *env, NODE *alist) {
  NODE *c;
  BUFFER buf;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed princ", alist);

  c = alist->car;

  buf_init(&buf);
  print_node(&buf, alist->car, PRINT_DEFAULT);
  printf("%s", buf.ptr);
  buf_free(&buf);

  ref_node(c);
  return c;
}

static NODE *do_quote(ENV *env, NODE *alist) {
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed quote", alist);

  alist = alist->car;
  ref_node(alist);
  return alist;
}

static NODE *do_function(ENV *env, NODE *alist) {
  NODE *x;

  if (node_narg(alist) != 1)
    return new_errorn("malformed function", alist);

  x = alist->car;
  if (x->t == NODE_IDENT) {
    NODE *fn = look_func(env, x->s);
    if (!fn)
      return new_errorn(ILLEGAL_FUNCTION_CALL, x);
    return fn;
  }

  if (x->t == NODE_CELL && x->car && x->car->t == NODE_IDENT &&
      !strcmp(x->car->s, "lambda")) {
    return do_lambda(env, x->cdr);
  }

  if (x->t == NODE_LAMBDA || x->t == NODE_BUILTINFUNC || x->t == NODE_SPECIAL ||
      x->t == NODE_CONTINUATION) {
    ref_node(x);
    return x;
  }

  return new_errorn("malformed function", alist);
}

static NODE *do_let_(ENV *env, NODE *alist, int star) {
  ENV *newenv;
  NODE *x, *c, *n;
  long l;

  if (node_narg(alist) < 1)
    return new_errorn(star ? "malformed let*" : "malformed let", alist);

  x = alist->car;
  newenv = new_env(env);

  while (!node_isnull(x)) {
    n = x->car;
    if (!n) {
      free_env(newenv);
      return new_errorn(star ? "malformed let*" : "malformed let", alist);
    }
    if (n->t == NODE_IDENT)
      add_variable(newenv, n->s, new_node());
    else if (n->t != NODE_CELL) {
      free_env(newenv);
      return new_errorn(star ? "malformed let*" : "malformed let", alist);
    } else {
      l = node_narg(n);
      if ((l != 1 && l != 2) || !n->car || n->car->t != NODE_IDENT) {
        free_env(newenv);
        return new_errorn(star ? "malformed let*" : "malformed let", alist);
      }
      if (l == 1)
        add_variable(newenv, n->car->s, new_node());
      else {
        c = eval_node(env, n->cdr->car);
        if (c->t == NODE_ERROR) {
          free_env(newenv);
          return c;
        }
        add_variable(newenv, n->car->s, c);
      }
    }
    if (star) {
      env = newenv;
    }
    x = x->cdr;
  }
  c = do_progn(newenv, alist->cdr);
  if (c->t == NODE_TAIL) {
    c->cdr = (NODE *)newenv; // Transfer environment ownership
    return c;
  }
  free_env(newenv);
  return c;
}

static NODE *do_list(ENV *env, NODE *alist) {
  UNUSED(env);

  if (!alist)
    return new_node();
  ref_node(alist);
  return alist;
}

static NODE *do_bquote(ENV *env, NODE *alist) {
  int bq = 0;
  NODE *c, *v, *x, *nc, *l = NULL, *rr = NULL;
  UNUSED(env);

  if (alist->t == NODE_BQUOTE) {
    alist = alist->car;
    bq = 1;
  }

  while (!node_isnull(alist)) {
    int expand = 0;
    v = alist->car;
    if (bq && v->t == NODE_IDENT) {
      const char *name;
      if (*v->s == '@') {
        expand = 2;
        name = intern(v->s + 1);
      } else {
        expand = 1;
        name = v->s;
      }
      c = look_ident(env, name);
      if (!c) {
        if (rr)
          free_node(rr);
        return new_errorf("unknown identity: %s", name);
      }
    } else if (bq && v->t == NODE_QUOTE && v->car && v->car->t == NODE_CELL) {
      NODE tmp;
      memset(&tmp, 0, sizeof(NODE));
      tmp.t = NODE_BQUOTE;
      tmp.car = v->car;
      c = do_bquote(env, &tmp);
    } else {
      c = eval_node(env, v);
    }
    if (c->t == NODE_ERROR) {
      if (rr)
        free_node(rr);
      return c;
    }
    if (expand == 2) {
      for (x = c; !node_isnull(x); x = x->cdr) {
        if (x->t != NODE_CELL) {
          free_node(c);
          if (rr)
            free_node(rr);
          return new_errorn("malformed unquote-splicing", alist);
        }
        nc = new_node();
        nc->t = NODE_CELL;
        nc->car = x->car;
        if (nc->car)
          ref_node(nc->car);
        if (l == NULL)
          rr = l = nc;
        else {
          l->cdr = nc;
          l = nc;
        }
      }
      free_node(c);
    } else {
      nc = new_node();
      nc->t = NODE_CELL;
      nc->car = c;
      if (l == NULL)
        rr = l = nc;
      else {
        l->cdr = nc;
        l = nc;
      }
    }
    alist = alist->cdr;
  }
  if (rr)
    return rr;
  return new_node();
}

static NODE *do_let(ENV *env, NODE *alist) { return do_let_(env, alist, 0); }

static NODE *do_let_s(ENV *env, NODE *alist) { return do_let_(env, alist, 1); }

static NODE *do_flet_labels(ENV *env, NODE *alist, int mode) {
  ENV *newenv;
  NODE *x, *c, *n, *e, *nn;

  if (node_narg(alist) < 1)
    return new_errorn(mode ? "malformed labels" : "malformed flet", alist);

  x = alist->car;
  newenv = new_env(env);

  while (!node_isnull(x)) {
    n = x->car;
    if (node_narg(n) < 2)
      return new_errorn(mode ? "malformed labels" : "malformed flet", alist);
    if (!n->car || n->car->t != NODE_IDENT ||
        (!node_isnull(n->cdr->car) && n->cdr->car->t != NODE_CELL)) {
      free_env(newenv);
      return new_errorn(mode ? "malformed labels" : "malformed flet", alist);
    }
    e = new_node();
    e->t = NODE_ENV;
    e->p = mode ? newenv : env;
    e->name = strdup(n->car->s);
    e->p->r++;

    nn = new_node();
    nn->t = NODE_LAMBDA;
    nn->car = e;
    nn->cdr = n->cdr;
    ref_node(nn->cdr);

    add_function(newenv, n->car->s, nn);
    x = x->cdr;
  }
  c = do_progn(newenv, alist->cdr);
  if (c && c->t == NODE_TAIL) {
    c->cdr = (NODE *)newenv; // Transfer environment ownership
    return c;
  }
  free_env(newenv);
  if (c)
    return c;
  return new_node();
}

static NODE *do_float(ENV *env, NODE *alist) {
  NODE *c, *err = NULL;
  double d;

  if (node_narg(alist) != 1)
    return new_errorn("malformed float", alist);

  d = double_value(env, alist->car, &err);
  if (err) {
    return err;
  }
  c = new_node();
  c->t = NODE_DOUBLE;
  c->d = d;
  return c;
}

static NODE *do_flet(ENV *env, NODE *alist) {
  return do_flet_labels(env, alist, 0);
}

static NODE *do_labels(ENV *env, NODE *alist) {
  return do_flet_labels(env, alist, 1);
}

static NODE *do_error(ENV *env, NODE *alist) {
  UNUSED(env);

  if (node_narg(alist) != 1 || alist->car->t != NODE_STRING)
    return new_errorn("malformed error", alist);

  return new_error(alist->car->s);
}

static NODE *do_exit(ENV *env, NODE *alist) {
  UNUSED(env);

  if (node_narg(alist))
    return new_errorn("malformed exit", alist);

  exit(0);
  return NULL;
}

static ITEM *find_item_in_env_chain(ENV *env, const char *k) {
  while (env) {
    ITEM *ni = find_item_linear(env->lv, env->nv, k);
    if (ni)
      return ni;
    env = env->p;
  }
  return NULL;
}

static NODE *do_setq(ENV *env, NODE *alist) {
  NODE *x, *c, *last = NULL;

  while (!node_isnull(alist)) {
    x = alist->car;
    if (!x || x->t != NODE_IDENT)
      return new_errorn("invalid identifier", x);

    c = alist->cdr;
    if (!c || c->t != NODE_CELL)
      return new_errorn("malformed setq", alist);

    last = eval_node(env, c->car);
    if (last->t == NODE_ERROR)
      return last;
    // Search in current and parent environments
    ITEM *ni = find_item_in_env_chain(env, x->s);
    if (ni) {
      free_node(ni->v);
      ni->v = last;
    } else {
      // Variable not found anywhere, create a global like CL does
      add_variable(global_env(env), x->s, last);
    }
    alist = c->cdr;
  }
  if (!last)
    return new_node();
  ref_node(last);
  return last;
}

static NODE *do_setf(ENV *env, NODE *alist) {
  NODE *x, *c, *y, *z, *last = NULL;
  int i, n;

  if (node_narg(alist) != 2)
    return new_errorn("malformed setf", alist);

  while (alist) {
    if (last)
      free_node(last);

    x = alist->car;
    if (x->t == NODE_CELL) {
      x = eval_node(env, x);
    }
    switch (x->t) {
    case NODE_AREF:
      c = eval_node(env, alist->cdr->car);
      if (c->t == NODE_ERROR) {
        free_node(x);
        return c;
      }
      y = x->car->car;
      z = x->car->cdr ? x->car->cdr->car : NULL;
      if (!y || y->t != NODE_CELL || !z || z->t != NODE_INT) {
        free_node(c);
        free_node(x);
        return new_errorn("malformed setf", alist);
      }
      n = z->i;
      for (i = 0; i < n; i++) {
        y = y->cdr;
        if (!y || y->t != NODE_CELL) {
          free_node(c);
          free_node(x);
          return new_errorn("malformed setf", alist);
        }
      }
      free_node(y->car);
      y->car = c;
      free_node(x);
      break;
    case NODE_IDENT:
      c = alist->cdr->car;
      if (!c)
        break;
      if (c->t == NODE_CELL && c->car && c->car->t == NODE_CELL) {
        c = c->car;
      }
      c = eval_node(env, c);
      if (c->t == NODE_ERROR)
        return c;
      while (env) {
        ITEM *ni = find_item_linear(env->lv, env->nv, x->s);
        if (!env->p) {
          add_variable(env, x->s, c);
          break;
        }
        if (ni) {
          free_node(ni->v);
          ni->v = c;
          break;
        }
        env = env->p;
      }
      break;
    default:
      return new_errorn("invalid identifier", x);
    }

    last = c;
    alist = alist->cdr->cdr;
  }
  ref_node(last);
  if (last->t == NODE_LAMBDA) {
    x = new_node();
    x->t = NODE_QUOTE;
    x->car = last;
    last = x;
  }

  return last;
}

static INLINE NODE *do_ident(ENV *env, NODE *alist) {
  ITEM *ni;
  while (env) {
    ni = find_item_linear(env->lv, env->nv, alist->s);
    if (ni) {
      ref_node(ni->v);
      return ni->v;
    }
    env = env->p;
  }

  return new_errorf("unknown identity: %s", alist->s);
}



#if 0
static NODE*
copy_node(ENV *env, NODE *lhs) {
  ITEM *ni;
  NODE *rhs;

  if (!lhs) return NULL;
  if (lhs->t == NODE_IDENT) {
    ni = find_item_linear(env->lv, env->nv, lhs->s);
    if (ni) {
      ni->v->r++;
      rhs = ni->v;
    } else {
      rhs = new_node();
      rhs->t = lhs->t;
      rhs->s = strdup(lhs->s);
    }
    return rhs;
  }
  rhs = new_node();
  rhs->t = lhs->t;
  switch (lhs->t) {
  case NODE_INT:
    rhs->i = lhs->i;
    break;
  case NODE_DOUBLE:
    rhs->d = lhs->d;
    break;
  case NODE_STRING:
    rhs->s = strdup(lhs->s);
    break;
  case NODE_ERROR:
    rhs->s = strdup(lhs->s);
    break;
  case NODE_LAMBDA:
  case NODE_QUOTE:
  case NODE_CELL:
    rhs->car = copy_node(env, lhs->car);
    rhs->cdr = copy_node(env, lhs->cdr);
    break;
  default:
    break;
  }
  return rhs;
}
#endif

enum {
  BINOP_NONE = 0,
  UNOP_PLUS1,
  UNOP_MINUS1,
  BINOP_PLUS,
  BINOP_MINUS,
  BINOP_MUL,
  BINOP_LT,
  BINOP_LE,
  BINOP_GT,
  BINOP_GE,
  BINOP_EQ,
};

static char binop_of(f_do f) {
  if (f == do_plus1)
    return UNOP_PLUS1;
  if (f == do_minus1)
    return UNOP_MINUS1;
  if (f == do_plus)
    return BINOP_PLUS;
  if (f == do_minus)
    return BINOP_MINUS;
  if (f == do_mul)
    return BINOP_MUL;
  if (f == do_lt)
    return BINOP_LT;
  if (f == do_le)
    return BINOP_LE;
  if (f == do_gt)
    return BINOP_GT;
  if (f == do_ge)
    return BINOP_GE;
  if (f == do_eq)
    return BINOP_EQ;
  return BINOP_NONE;
}

/* Whether alist has exactly one or two elements, without counting all of them */
static INLINE int has_one_arg(NODE *alist) {
  return !node_isnull(alist) && node_isnull(alist->cdr);
}

static INLINE int has_two_args(NODE *alist) {
  return !node_isnull(alist) && !node_isnull(alist->cdr) &&
         node_isnull(alist->cdr->cdr);
}

/* The value of a literal or a bound variable, without taking a reference.
 * NULL when x needs a real evaluation. */
static INLINE NODE *borrow_value(ENV *env, NODE *x) {
  ITEM *ni;
  if (x->t == NODE_INT)
    return x;
  if (x->t != NODE_IDENT)
    return NULL;
  for (; env; env = env->p) {
    ni = find_item_linear(env->lv, env->nv, x->s);
    if (ni)
      return ni->v;
  }
  return NULL;
}

static NOINLINE NODE *eval_int_unop_slow(ENV *env, f_do f, char op,
                                         NODE *args) {
  NODE *arg, *nn, *x;
  long res;

  arg = eval_node(env, args->car);
  if (arg->t == NODE_ERROR)
    return arg;

  if (arg->t != NODE_INT) {
    x = new_node();
    x->t = NODE_CELL;
    x->car = arg;
    nn = f(env, x);
    unref_node(x);
    return nn;
  }

  res = op == UNOP_PLUS1 ? arg->i + 1 : arg->i - 1;
  if (res >= SMALL_INT_MIN && res <= SMALL_INT_MAX) {
    unref_node(arg);
    return &shared_nodes[res - SMALL_INT_MIN + 2];
  }
  if (arg->gc_live && arg->r == 1) {
    arg->i = res;
    return arg;
  }
  unref_node(arg);
  return int_node(res);
}

/* Apply a one-argument integer builtin (1+, 1-) directly without building
 * the argument list that the builtin takes. */
static INLINE NODE *eval_int_unop(ENV *env, NODE *fn, NODE *args) {
  NODE *arg = borrow_value(env, args->car);
  char op = fn->op;
  if (arg && arg->t == NODE_INT)
    return int_node(op == UNOP_PLUS1 ? arg->i + 1 : arg->i - 1);
  return eval_int_unop_slow(env, fn->f, op, args);
}

static NOINLINE NODE *eval_int_binop_slow(ENV *env, f_do f, char op,
                                          NODE *args) {
  NODE *lhs, *rhs, *nn, *x;
  long a, b;

  lhs = eval_node(env, args->car);
  if (lhs->t == NODE_ERROR)
    return lhs;
  rhs = eval_node(env, args->cdr->car);
  if (rhs->t == NODE_ERROR) {
    unref_node(lhs);
    return rhs;
  }

  if (lhs->t != NODE_INT || rhs->t != NODE_INT) {
    x = new_node();
    x->t = NODE_CELL;
    x->car = lhs;
    x->cdr = new_node();
    x->cdr->t = NODE_CELL;
    x->cdr->car = rhs;
    nn = f(env, x);
    unref_node(x);
    return nn;
  }

  a = lhs->i;
  b = rhs->i;
  if (op <= BINOP_MUL) {
    long res = op == BINOP_PLUS ? a + b : op == BINOP_MINUS ? a - b : a * b;
    if (res >= SMALL_INT_MIN && res <= SMALL_INT_MAX) {
      unref_node(lhs);
      unref_node(rhs);
      return &shared_nodes[res - SMALL_INT_MIN + 2];
    }
    if (lhs->gc_live && lhs->r == 1) {
      unref_node(rhs);
      lhs->i = res;
      return lhs;
    }
    if (rhs->gc_live && rhs->r == 1) {
      unref_node(lhs);
      rhs->i = res;
      return rhs;
    }
    unref_node(lhs);
    unref_node(rhs);
    return int_node(res);
  }
  unref_node(lhs);
  unref_node(rhs);
  switch (op) {
  case BINOP_LT:
    return bool_node(a < b);
  case BINOP_LE:
    return bool_node(a <= b);
  case BINOP_GT:
    return bool_node(a > b);
  case BINOP_GE:
    return bool_node(a >= b);
  default:
    return bool_node(a == b);
  }
}

/* Apply a two-argument arithmetic or comparison builtin. When both arguments
 * are integers the result is computed directly, without building the
 * argument list that the builtin takes. */
static INLINE NODE *eval_int_binop(ENV *env, NODE *fn, NODE *args) {
  NODE *lhs, *rhs;
  char op = fn->op;

  /* integer literals and variables are read in place; looking them up has
   * no side effects, so anything else falls back to evaluating both */
  lhs = borrow_value(env, args->car);
  rhs = lhs && lhs->t == NODE_INT ? borrow_value(env, args->cdr->car) : NULL;
  if (rhs && rhs->t == NODE_INT) {
    long a = lhs->i;
    long b = rhs->i;
    switch (op) {
    case BINOP_PLUS:
      return int_node(a + b);
    case BINOP_MINUS:
      return int_node(a - b);
    case BINOP_MUL:
      return int_node(a * b);
    case BINOP_LT:
      return bool_node(a < b);
    case BINOP_LE:
      return bool_node(a <= b);
    case BINOP_GT:
      return bool_node(a > b);
    case BINOP_GE:
      return bool_node(a >= b);
    default:
      return bool_node(a == b);
    }
  }
  return eval_int_binop_slow(env, fn->f, op, args);
}

/* Evaluate a call argument, handling variables, literals and simple integer
 * expressions inline without recursing through eval_node. */
static INLINE NODE *eval_arg(ENV *env, NODE *arg) {
  if (arg->t == NODE_IDENT)
    return do_ident(env, arg);
  if (arg->t == NODE_INT || arg->t == NODE_DOUBLE || arg->t == NODE_NIL ||
      arg->t == NODE_T) {
    ref_node(arg);
    return arg;
  }
  if (arg->t == NODE_CELL && arg->car && arg->car->t == NODE_IDENT) {
    NODE *fn = look_func_ident(env, arg->car);
    if (fn && fn->op) {
      if (fn->op >= BINOP_PLUS) {
        if (has_two_args(arg->cdr))
          return eval_int_binop(env, fn, arg->cdr);
      } else if (has_one_arg(arg->cdr)) {
        return eval_int_unop(env, fn, arg->cdr);
      }
    }
  }
  return eval_node(env, arg);
}

static INLINE int is_rest(const char *s) { return s == rest_sym; }

/* Whether lambda x takes only distinct plain parameters, so a call can bind
 * them without the general checks. Computed once per lambda node. */
static NOINLINE int classify_lambda_params(NODE *x) {
  NODE *c, *d;

  x->simple = 2;
  c = x->cdr->car;
  if (!node_isnull(c) && c->t != NODE_CELL)
    return 0;
  for (; !node_isnull(c); c = c->cdr) {
    if (c->t != NODE_CELL || !c->car || c->car->t != NODE_IDENT ||
        is_rest(c->car->s))
      return 0;
    for (d = x->cdr->car; d != c; d = d->cdr)
      if (d->car->s == c->car->s)
        return 0;
  }
  x->simple = 1;
  return 1;
}

static INLINE int lambda_params_simple(NODE *x) {
  if (x->simple)
    return x->simple == 1;
  return classify_lambda_params(x);
}

/* Bind k in env, which is known not to have it yet */
static INLINE void append_variable(ENV *env, const char *k, NODE *node) {
  ITEM *ni;
  if (env->nv >= env->cv) {
    add_variable(env, k, node);
    return;
  }
  ni = &env->lv[env->nv++];
  ni->k = k;
  ni->v = node;
}

static NOINLINE NODE *call_lambda_general(ENV *env, NODE *x, NODE *alist,
                                          int macro, int direct) {
  ENV *newenv = NULL;
  NODE *p = NULL, *c = NULL, *nn = NULL;

  if (x->t == NODE_SPECIAL || x->t == NODE_BUILTINFUNC)
    return x->f(env, alist);
  if (x->t == NODE_CONTINUATION) {
    CONTINUATION *cont = (CONTINUATION *)x->v;
    if (macro)
      return new_error("illegal continuation call");
    if (node_narg(alist) != 1)
      return new_errorn("malformed continuation", alist);
    if (!cont || !cont->active)
      return new_error("continuation is no longer active");
    nn = eval_node(env, alist->car);
    if (nn->t == NODE_ERROR)
      return nn;
    cont->value = nn;
    longjmp(cont->buf, 1);
  }
  if (x->t != NODE_LAMBDA)
    return new_errorn("malformed arguments", x);

  newenv = alloc_env(x->car->p);
  c = x->cdr->car;
  p = x->cdr->cdr;

  if (!macro && lambda_params_simple(x)) {
    for (; !node_isnull(alist) && !node_isnull(c);
         alist = alist->cdr, c = c->cdr) {
      nn = eval_arg(env, alist->car);
      if (nn->t == NODE_ERROR) {
        unref_env(newenv);
        return nn;
      }
      append_variable(newenv, c->car->s, nn);
    }
    goto body;
  }

  if (!node_isnull(c) && c->t != NODE_CELL && c->t != NODE_IDENT) {
    unref_env(newenv);
    return new_errorn("malformed arguments", x->cdr->car);
  }

  while (!node_isnull(alist) && !node_isnull(c)) {
    if (c->t != NODE_IDENT && (!c->car || c->car->t != NODE_IDENT)) {
      unref_env(newenv);
      return new_errorn("malformed arguments", x->cdr->car);
    }
    if (c->t == NODE_IDENT || is_rest(c->car->s)) {
      NODE *l = NULL, *rr = NULL, *nc;
      const char *name;
      if (c->t == NODE_IDENT)
        name = c->s;
      else if (c->cdr && c->cdr->t == NODE_CELL && c->cdr->car &&
               c->cdr->car->t == NODE_IDENT)
        name = c->cdr->car->s;
      else {
        unref_env(newenv);
        return new_errorn("malformed arguments", x->cdr->car);
      }
      while (alist) {
        if (macro) {
          nn = alist->car;
          ref_node(nn);
        } else
          nn = eval_node(env, alist->car);
        if (nn->t == NODE_ERROR) {
          unref_env(newenv);
          return nn;
        }

        nc = new_node();
        nc->t = NODE_CELL;
        nc->car = nn;
        if (l == NULL)
          rr = l = nc;
        else {
          l->cdr = nc;
          l = l->cdr;
        }
        alist = alist->cdr;
      }
      add_variable(newenv, name, rr ? rr : new_node());
      c = NULL;
      break;
    }
    if (macro) {
      nn = alist->car;
      ref_node(nn);
    } else
      nn = eval_node(env, alist->car);
    if (nn->t == NODE_ERROR) {
      unref_env(newenv);
      return nn;
    }
    add_variable(newenv, c->car->s, nn);
    alist = alist->cdr;
    c = c->cdr;
  }

  if (!node_isnull(c) && c->t == NODE_CELL && c->car &&
      c->car->t == NODE_IDENT && is_rest(c->car->s)) {
    if (c->cdr && c->cdr->t == NODE_CELL && c->cdr->car &&
        c->cdr->car->t == NODE_IDENT)
      add_variable(newenv, c->cdr->car->s, new_node());
    else {
      unref_env(newenv);
      return new_errorn("malformed arguments", x->cdr->car);
    }
  }

body:
  if (macro) {
    nn = do_progn(newenv, p);
    if (nn->t == NODE_TAIL)
      nn = eval_node(newenv, nn);
    {
      NODE *tail = new_node();
      tail->t = NODE_TAIL;
      tail->car = nn;
      tail->cdr = NULL;
      unref_env(newenv);
      return tail;
    }
  }

  if (direct && !node_isnull(p) && node_isnull(p->cdr)) {
    direct_tail_next = p->car;
    direct_tail_env = newenv;
    return &direct_tail;
  }

  c = do_progn(newenv, p);
  if (c && c->t == NODE_TAIL) {
    c->cdr = (NODE *)newenv;
    return c;
  }

  unref_env(newenv);
  if (c)
    return c;
  return new_node();
}

/* Fast path for calling a simple single-form lambda with tail-call env reuse.
 * Kept separate from non-tail calls so the non-reuse path needs no temporary
 * buffers and avoids stack-protector overhead on every call. */
static NOINLINE NODE *call_lambda_reuse(ENV *env, NODE *x, NODE *alist,
                                        ENV *reuse_env) {
  NODE *p = x->cdr->cdr;
  NODE *pa = alist, *pc = x->cdr->car;
  const char *k0 = NULL, *k1 = NULL, *k2 = NULL, *k3 = NULL;
  NODE *v0 = NULL, *v1 = NULL, *v2 = NULL, *v3 = NULL;
  int argc = 0, i;

  while (!node_isnull(pa) && !node_isnull(pc) && argc < ENV_INLINE_VARS) {
    NODE *nn = eval_arg(env, pa->car);
    if (nn->t == NODE_ERROR) {
      if (argc >= 1)
        unref_node(v0);
      if (argc >= 2)
        unref_node(v1);
      if (argc >= 3)
        unref_node(v2);
      return nn;
    }
    switch (argc) {
    case 0:
      k0 = pc->car->s;
      v0 = nn;
      break;
    case 1:
      k1 = pc->car->s;
      v1 = nn;
      break;
    case 2:
      k2 = pc->car->s;
      v2 = nn;
      break;
    default:
      k3 = pc->car->s;
      v3 = nn;
      break;
    }
    argc++;
    pa = pa->cdr;
    pc = pc->cdr;
  }

  if (node_isnull(pa) || node_isnull(pc)) {
    ENV *target_parent = x->car->p;
    if (reuse_env->r == 1 && !reuse_env->nf && !reuse_env->nm) {
      for (i = 0; i < reuse_env->nv; i++)
        unref_node(reuse_env->lv[i].v);
      if (reuse_env->p != target_parent) {
        ENV *oldp = reuse_env->p;
        reuse_env->p = target_parent;
        if (target_parent)
          target_parent->r++;
        if (oldp)
          unref_env(oldp);
      }
      if (argc >= 1) {
        reuse_env->lv[0].k = k0;
        reuse_env->lv[0].v = v0;
      }
      if (argc >= 2) {
        reuse_env->lv[1].k = k1;
        reuse_env->lv[1].v = v1;
      }
      if (argc >= 3) {
        reuse_env->lv[2].k = k2;
        reuse_env->lv[2].v = v2;
      }
      if (argc >= 4) {
        reuse_env->lv[3].k = k3;
        reuse_env->lv[3].v = v3;
      }
      reuse_env->nv = argc;
      direct_tail_next = p->car;
      direct_tail_env = NULL;
      return &direct_tail;
    }
  }

  {
    ENV *newenv = alloc_env(x->car->p);
    if (argc >= 1) {
      newenv->lv[0].k = k0;
      newenv->lv[0].v = v0;
    }
    if (argc >= 2) {
      newenv->lv[1].k = k1;
      newenv->lv[1].v = v1;
    }
    if (argc >= 3) {
      newenv->lv[2].k = k2;
      newenv->lv[2].v = v2;
    }
    if (argc >= 4) {
      newenv->lv[3].k = k3;
      newenv->lv[3].v = v3;
    }
    newenv->nv = argc;
    for (; !node_isnull(pa) && !node_isnull(pc); pa = pa->cdr, pc = pc->cdr) {
      NODE *nn = eval_arg(env, pa->car);
      if (nn->t == NODE_ERROR) {
        unref_env(newenv);
        return nn;
      }
      append_variable(newenv, pc->car->s, nn);
    }
    direct_tail_next = p->car;
    direct_tail_env = newenv;
    return &direct_tail;
  }
}

/* Fast path for calling a simple single-form lambda from eval_node.
 * reuse_env: if non-NULL, an uncaptured tail-call environment owned by
 * eval_node that may be overwritten in place after arguments are evaluated. */
static NODE *call_simple_lambda(ENV *env, NODE *x, NODE *alist,
                                ENV *reuse_env) {
  if (x->t == NODE_LAMBDA && lambda_params_simple(x)) {
    NODE *p = x->cdr->cdr;
    if (!node_isnull(p) && node_isnull(p->cdr)) {
      if (reuse_env)
        return call_lambda_reuse(env, x, alist, reuse_env);
      {
        ENV *newenv = alloc_env(x->car->p);
        NODE *pa = alist, *pc = x->cdr->car;
        int nv = 0;
        while (!node_isnull(pa) && !node_isnull(pc)) {
          NODE *nn = eval_arg(env, pa->car);
          if (nn->t == NODE_ERROR) {
            newenv->nv = nv;
            unref_env(newenv);
            return nn;
          }
          if (nv < newenv->cv) {
            newenv->lv[nv].k = pc->car->s;
            newenv->lv[nv].v = nn;
            nv++;
          } else {
            newenv->nv = nv;
            add_variable(newenv, pc->car->s, nn);
            nv = newenv->nv;
          }
          pa = pa->cdr;
          pc = pc->cdr;
        }
        newenv->nv = nv;
        direct_tail_next = p->car;
        direct_tail_env = newenv;
        return &direct_tail;
      }
    }
  }
  return call_lambda_general(env, x, alist, 0, 1);
}

static NODE *call_node(ENV *env, NODE *node, NODE *alist) {
  NODE *x = NULL, *c = NULL;
  int macro = 0;

  if (node->t == NODE_IDENT) {
    x = look_func(env, node->s);
    if (!x) {
      x = look_macro(env, node->s);
      if (!x) {
        return new_errorn(ILLEGAL_FUNCTION_CALL, node);
      }
      macro = 1;
    }
  } else {
    x = node;
    ref_node(x);
  }

  c = call_lambda_general(env, x, alist, macro, 0);
  unref_node(x);
  return c;
}

static NODE *do_lambda(ENV *env, NODE *alist) {
  NODE *e, *x;

  if (node_narg(alist) < 2)
    return new_errorn("malformed lambda", alist);

  e = new_node();
  e->t = NODE_ENV;
  e->p = env;
  env->r++;

  x = new_node();
  x->t = NODE_LAMBDA;
  x->car = e;
  x->cdr = alist;
  ref_node(alist);
  return x;
}

static NODE *do_eval(ENV *env, NODE *alist) {
  NODE *x;
  if (node_narg(alist) != 1)
    return new_errorn("malformed eval", alist);
  x = eval_node(env, alist->car);
  return x;
}

static NODE *do_format(ENV *env, NODE *alist) {
  char tmp[2];
  const char *p;
  NODE *c, *n;
  BUFFER buf;
  UNUSED(env);

  if (node_narg(alist) < 2)
    return new_errorn("malformed format", alist);
  if (alist->car->t != NODE_T && alist->car->t != NODE_NIL)
    return new_errorn("malformed format", alist);
  if (alist->cdr->car->t != NODE_STRING)
    return new_errorn("malformed format", alist);

  p = alist->cdr->car->s;
  n = alist->cdr->cdr;

  buf_init(&buf);

  tmp[1] = 0;
  while (*p) {
    if (*p == '~') {
      int r = 0, i;
      char atmp[DBL_MAX_10_EXP];
      p++;

      while (isdigit(*p))
        r = r * 10 + (int)(*p++ - '0');
      if (*p == 0) {
        buf_free(&buf);
        return new_errorn("malformed format", alist);
      }
      if (*p == '~') {
        tmp[0] = '~';
        r = r == 0 ? 1 : r;
        for (i = 0; i < r; i++)
          buf_append(&buf, tmp);
      } else if (*p == '%') {
        tmp[0] = '\n';
        r = r == 0 ? 1 : r;
        for (i = 0; i < r; i++)
          buf_append(&buf, tmp);
      } else if (*p == '&') {
        tmp[0] = '\n';
        r = r == 0 ? 1 : r;
        for (i = 0; i < r; i++)
          buf_append(&buf, tmp);
      } else if (*p == '|') {
        tmp[0] = '\x0c';
        r = r == 0 ? 1 : r;
        for (i = 0; i < r; i++)
          buf_append(&buf, tmp);
      } else if (node_isnull(n)) {
        buf_free(&buf);
        return new_errorn("malformed format", alist);
      } else {
        // TODO:
        //   ~T: Tabulate
        //   ~P: Plural
        //   ~^: Escape Upward
        //   ~<: Left Justification
        //   ~>: Right Justification
        //   ~[~]: Conditional Expression
        //   ~{~}: Iteration
        //   ~(~): Case Conversion
        //   ~*: Goto
        //   ~?: Recursive Processing
        char f = tolower(*p);
        if (f == 'c' && n->car->t == NODE_CHARACTER) {
          snprintf(atmp, sizeof(atmp) - 1, "%c", n->car->c);
          buf_append(&buf, atmp);
          n = n->cdr;
        } else if (f == 'd' && n->car->t == NODE_INT) {
          // TODO: mincol , padchar , commachar , comma-interval
          buf_append_int_radix(&buf, n->car->i, 10);
          n = n->cdr;
        } else if (f == 'x' && n->car->t == NODE_INT) {
          // TODO: mincol , padchar , commachar , comma-interval
          buf_append_int_radix(&buf, n->car->i, 16);
          n = n->cdr;
        } else if (f == 'o' && n->car->t == NODE_INT) {
          // TODO: mincol , padchar , commachar , comma-interval
          buf_append_int_radix(&buf, n->car->i, 8);
          n = n->cdr;
        } else if (f == 'b' && n->car->t == NODE_INT) {
          // TODO: mincol , padchar , commachar , comma-interval
          buf_append_int_radix(&buf, n->car->i, 2);
          n = n->cdr;
        } else if (f == 'f' && n->car->t == NODE_INT) {
          // TODO: w , d , k , overflowchar , padchar
          snprintf(atmp, sizeof(atmp) - 1, "%lf", (double)n->car->i);
          buf_append(&buf, atmp);
          n = n->cdr;
        } else if (f == 'f' && n->car->t == NODE_DOUBLE) {
          // TODO: w , d , k , overflowchar , padchar
          snprintf(atmp, sizeof(atmp) - 1, "%lf", n->car->d);
          buf_append(&buf, atmp);
          n = n->cdr;
        } else if (f == 'e' && n->car->t == NODE_INT) {
          // TODO: w , d , e , k , overflowchar , padchar , exponentchar
          snprintf(atmp, sizeof(atmp) - 1, "%le", (double)n->car->i);
          buf_append(&buf, atmp);
          n = n->cdr;
        } else if (f == 'e' && n->car->t == NODE_DOUBLE) {
          // TODO: w , d , e , k , overflowchar , padchar , exponentchar
          snprintf(atmp, sizeof(atmp) - 1, "%le", n->car->d);
          buf_append(&buf, atmp);
          n = n->cdr;
        } else if (f == 'g' && n->car->t == NODE_INT) {
          // TODO w , d , e , k , overflowchar , padchar , exponentchar
          snprintf(atmp, sizeof(atmp) - 1, "%lg", (double)n->car->i);
          buf_append(&buf, atmp);
          n = n->cdr;
        } else if (f == 'g' && n->car->t == NODE_DOUBLE) {
          // TODO w , d , e , k , overflowchar , padchar , exponentchar
          snprintf(atmp, sizeof(atmp) - 1, "%lg", n->car->d);
          buf_append(&buf, atmp);
          n = n->cdr;
        } else if (f == 'a' && n->car->t == NODE_STRING) {
          print_node(&buf, n->car, 0);
          n = n->cdr;
        } else if (f == 's' && n->car->t == NODE_STRING) {
          print_node(&buf, n->car, 1);
          n = n->cdr;
        } else {
          print_node(&buf, n->car, 0);
          n = n->cdr;
        }
      }
    } else {
      tmp[0] = *p;
      buf_append(&buf, tmp);
    }
    p++;
  }
  buf_reserve(&buf, 1);
  c = new_node();
  if (alist->car->t == NODE_T) {
    printf("%s", buf.ptr);
    buf_free(&buf);
  } else {
    c->t = NODE_STRING;
    c->s = buf.ptr;
  }
  return c;
}

static NODE *do_funcall(ENV *env, NODE *alist) {
  if (node_narg(alist) < 1)
    return new_errorn("malformed funcall", alist);
  return call_node(env, alist->car, alist->cdr);
}

static NODE *run_call_cc(ENV *env, NODE *fn, NODE *args, CONTINUATION *cont) {
  if (setjmp(cont->buf) == 0) {
    NODE *ret = call_node(env, fn, args);
    cont->active = 0;
    return ret;
  }

  cont->active = 0;
  {
    NODE *ret = cont->value;
    cont->value = NULL;
    return ret;
  }
}

static NODE *do_call_cc(ENV *env, NODE *alist) {
  CONTINUATION *cont;
  NODE *args, *ret;
  NODE *k;

  if (node_narg(alist) != 1)
    return new_errorn("malformed call/cc", alist);

  cont = (CONTINUATION *)malloc(sizeof(CONTINUATION));
  memset(cont, 0, sizeof(CONTINUATION));
  cont->active = 1;

  k = new_node();
  k->t = NODE_CONTINUATION;
  k->v = cont;

  args = new_node();
  args->t = NODE_CELL;
  args->car = k;

  ret = run_call_cc(env, alist->car, args, cont);
  free_node(args);
  return ret;
}

static NODE *do_defun(ENV *env, NODE *alist) {
  ENV *global;
  NODE *x, *e, *n;

  if (node_narg(alist) < 2)
    return new_errorn("malformed defun", alist);

  x = alist->car;
  if (!x || x->t != NODE_IDENT) {
    return new_errorn("invalid identifier", x);
  }
  if (!node_isnull(alist->cdr->car) && alist->cdr->car->t != NODE_CELL) {
    return new_errorn("argument is not a list", alist);
  }

  e = new_node();
  e->t = NODE_ENV;
  e->p = env;
  e->name = strdup(x->s);
  env->r++;

  n = new_node();
  n->t = NODE_LAMBDA;
  n->car = e;
  n->cdr = alist->cdr;
  ref_node(alist->cdr);

  global = global_env(env);
  add_function(global, x->s, n);
  ref_node(x);
  return x;
}

static NODE *do_defmacro(ENV *env, NODE *alist) {
  ENV *global;
  NODE *x, *e, *n;

  if (node_narg(alist) < 2)
    return new_errorn("malformed defmacro", alist);

  x = alist->car;
  if (!x || x->t != NODE_IDENT) {
    return new_errorn("invalid identifier", x);
  }
  if (!node_isnull(alist->cdr->car) && alist->cdr->car->t != NODE_CELL) {
    return new_errorn("argument is not a list", alist);
  }

  e = new_node();
  e->t = NODE_ENV;
  e->p = env;
  e->name = strdup(x->s);
  env->r++;

  n = new_node();
  n->t = NODE_LAMBDA;
  n->car = e;
  n->cdr = alist->cdr;
  ref_node(alist->cdr);

  global = global_env(env);
  add_macro(global, x->s, n);
  ref_node(x);
  return x;
}

static NODE *do_progn(ENV *env, NODE *alist) {
  NODE *c;

  c = NULL;
  while (!node_isnull(alist)) {
    if (c)
      free_node(c);
    if (node_isnull(alist->cdr)) {
      NODE *tail = new_node();
      tail->t = NODE_TAIL;
      tail->car = alist->car;
      tail->cdr = NULL;
      return tail;
    }
    c = eval_node(env, alist->car);
    if (c->t == NODE_ERROR)
      break;
    alist = alist->cdr;
  }
  if (c) {
    return c;
  }
  return new_node();
}

static NODE *do_dotimes(ENV *env, NODE *alist) {
  ENV *newenv;
  NODE *c = NULL, *x, *nn, *err = NULL;
  int i, r;
  long l;

  if (node_narg(alist) < 1)
    return new_errorn("malformed dotimes", alist);

  x = alist->car;
  l = node_narg(x);
  if (!(l == 2 || l == 3) || !(x->car && x->car->t == NODE_IDENT))
    return new_errorn("malformed dotimes", alist);

  c = eval_node(env, x->cdr->car);
  r = int_value(env, c, &err);
  free_node(c);
  if (err)
    return err;

  newenv = new_env(env);
  add_variable(newenv, x->car->s, NULL);

  for (i = 0; i < r; i++) {
    nn = int_node(i);
    add_variable(newenv, x->car->s, nn);
    NODE *result = do_progn(newenv, alist->cdr);
    if (result->t == NODE_TAIL) {
      result = eval_node(newenv, result);
    }
    if (result->t == NODE_ERROR) {
      unref_env(newenv);
      return result;
    }
    unref_node(result);
  }

  if (l == 3) {
    nn = int_node(r);
    add_variable(newenv, x->car->s, nn);
    c = eval_node(newenv, x->cdr->cdr->car);
    if (!c)
      c = new_node();
  } else
    c = new_node();
  unref_env(newenv);
  return c;
}

static NODE *do_dolist(ENV *env, NODE *alist) {
  ENV *newenv;
  NODE *c, *x, *lst, *it;
  int improper;
  long l;

  if (node_narg(alist) < 1)
    return new_errorn("malformed dolist", alist);

  x = alist->car;
  l = node_narg(x);
  if (!(l == 2 || l == 3) || !(x->car && x->car->t == NODE_IDENT))
    return new_errorn("malformed dolist", alist);

  lst = eval_node(env, x->cdr->car);
  if (lst->t == NODE_ERROR)
    return lst;
  if (!node_isnull(lst) && lst->t != NODE_CELL) {
    free_node(lst);
    return new_errorn("malformed dolist", alist);
  }
  if (lst->t == NODE_CELL && proper_list_length(lst, &improper) < 0) {
    free_node(lst);
    return new_errorn("circular list", alist);
  }

  newenv = new_env(env);

  for (it = lst; !node_isnull(it) && it->t == NODE_CELL; it = it->cdr) {
    NODE *result, *val = it->car;
    if (val)
      ref_node(val);
    else
      val = new_node();
    add_variable(newenv, x->car->s, val);
    result = do_progn(newenv, alist->cdr);
    if (result->t == NODE_TAIL) {
      result = eval_node(newenv, result);
    }
    if (result->t == NODE_ERROR) {
      free_env(newenv);
      free_node(lst);
      return result;
    }
    free_node(result);
  }

  if (l == 3) {
    add_variable(newenv, x->car->s, new_node());
    c = eval_node(newenv, x->cdr->cdr->car);
    if (!c)
      c = new_node();
  } else
    c = new_node();
  free_env(newenv);
  free_node(lst);
  return c;
}

static NODE *do_type_of(ENV *env, NODE *alist) {
  NODE *c;
  const char *p = "unknown";
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed type-of", alist);

  c = alist->car;
  switch (c->t) {
  case NODE_NIL:
    p = "null";
    break;
  case NODE_T:
    p = "boolean";
    break;
  case NODE_CHARACTER:
    p = "character";
    break;
  case NODE_INT:
    p = "int";
    break;
  case NODE_DOUBLE:
    p = "float";
    break;
  case NODE_STRING:
    p = "string";
    break;
  case NODE_QUOTE:
    p = "cons";
    break;
  case NODE_BQUOTE:
    p = "cons";
    break;
  case NODE_CELL:
    p = "cons";
    break;
  case NODE_AREF:
    p = "aref";
    break;
  case NODE_BUILTINFUNC:
  case NODE_SPECIAL:
  case NODE_LAMBDA:
    p = "function";
    break;
  case NODE_IDENT:
    p = "symbol";
    break;
  case NODE_ENV:
    p = "environment";
    break;
  case NODE_ERROR:
    p = "error";
    break;
  case NODE_CONTINUATION:
    p = "function";
    break;
  case NODE_TAIL:
    p = "tail";
    break;
  }
  c = new_node();
  c->t = NODE_STRING;
  c->s = strdup(p);
  return c;
}

static NODE *do_sleep(ENV *env, NODE *alist) {
  NODE *err = NULL;
  double d;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed time", alist);

  d = double_value(env, alist->car, &err);
  if (err) {
    return err;
  }
#ifdef _WIN32
  Sleep((int)(d * 1000));
#else
  usleep((int)(d * 1000000));
#endif
  return new_node();
}

static NODE *do_time(ENV *env, NODE *alist) {
  NODE *c;
  clock_t start;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed time", alist);
  start = clock();
  c = eval_node(env, alist->car);
  printf("Elapsed time: %f msecs\n", (double)(clock() - start));
  return c;
}

static NODE *do_getenv(ENV *env, NODE *alist) {
  NODE *c;
  const char *p;
  UNUSED(env);
  if (node_narg(alist) != 1)
    return new_errorn("malformed getenv", alist);

  c = alist->car;
  if (c->t != NODE_STRING || !c->s)
    return new_errorn("malformed getenv", alist);
  p = getenv(c->s);
  if (p) {
    c = new_node();
    c->t = NODE_STRING;
    c->s = strdup(p);
    return c;
  }
  return new_node();
}

static NODE *do_cond(ENV *env, NODE *alist) {
  NODE *c, *n;

  n = alist;
  while (!node_isnull(n)) {
    if (!n->car || n->car->t != NODE_CELL)
      return new_errorn("malformed cond", alist);
    c = eval_node(env, n->car->car);
    if (c->t == NODE_ERROR)
      return c;
    if (!node_isnull(c)) {
      if (node_narg(n->car->cdr) == 0)
        return c;
      free_node(c);
      return do_progn(env, n->car->cdr);
    }
    free_node(c);
    n = n->cdr;
  }
  return new_node();
}

static NODE *do_car(ENV *env, NODE *alist) {
  NODE *x, *c;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed car", alist);

  x = alist->car;
  if (x->t == NODE_QUOTE) {
    c = new_node();
    c->t = NODE_IDENT;
    c->s = (char *)intern("quote");
    return c;
  }
  if (x->t != NODE_CELL && x->t != NODE_NIL)
    return new_errorn("argument is not a list", alist);

  c = x->car;
  if (c)
    ref_node(c);
  else
    c = new_node();
  return c;
}

static NODE *do_cdr(ENV *env, NODE *alist) {
  NODE *x, *c;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed cdr", alist);

  x = alist->car;
  if (x->t == NODE_QUOTE) {
    c = new_node();
    c->t = NODE_CELL;
    c->car = x->car;
    ref_node(c->car);
    return c;
  }
  if (x->t != NODE_CELL && x->t != NODE_NIL)
    return new_errorn("argument is not a list", alist);

  c = x->cdr;
  if (c)
    ref_node(c);
  else
    c = new_node();
  return c;
}

static NODE *do_random(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed random", alist);
  if (alist->car->t != NODE_INT && alist->car->t != NODE_DOUBLE)
    return new_errorn("malformed random", alist);

  if (alist->car->t == NODE_INT ? alist->car->i <= 0 : alist->car->d <= 0.0)
    return new_errorn("malformed random", alist);

  c = new_node();
  c->t = alist->car->t;
  if (c->t == NODE_INT)
    c->i = rand() % alist->car->i;
  else
    c->d = alist->car->d * ((double)rand() / ((double)RAND_MAX + 1.0));
  return c;
}

static NODE *do_rplaca(ENV *env, NODE *alist) {
  NODE *lhs, *rhs;
  UNUSED(env);

  if (node_narg(alist) != 2)
    return new_errorn("malformed rplaca", alist);

  lhs = alist->car;
  if (lhs->t != NODE_CELL)
    return new_errorn("malformed rplaca", alist);
  rhs = alist->cdr->car;
  unref_node(lhs->car);
  lhs->car = rhs;
  ref_node(rhs);
  ref_node(lhs);
  return lhs;
}

static NODE *do_rplacd(ENV *env, NODE *alist) {
  NODE *lhs, *rhs;
  UNUSED(env);

  if (node_narg(alist) != 2)
    return new_errorn("malformed rplacd", alist);

  lhs = alist->car;
  if (lhs->t != NODE_CELL)
    return new_errorn("malformed rplacd", alist);
  rhs = alist->cdr->car;
  unref_node(lhs->cdr);
  lhs->cdr = rhs;
  ref_node(rhs);
  ref_node(lhs);
  return lhs;
}

static NODE *do_cons(ENV *env, NODE *alist) {
  NODE *c, *lhs, *rhs;
  UNUSED(env);

  if (node_narg(alist) != 2)
    return new_errorn("malformed cons", alist);

  lhs = alist->car;
  ref_node(lhs);
  rhs = alist->cdr->car;
  ref_node(rhs);
  c = new_node();
  c->t = NODE_CELL;
  c->car = lhs;
  c->cdr = rhs;
  // puts(">-----------------");
  // dump_node(lhs);
  // dump_node(rhs);
  // puts("-----------------<");
  return c;
}

static NODE *do_consp(ENV *env, NODE *alist) {
  NODE *c;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed consp", alist);

  c = new_node();
  switch (alist->car->t) {
  case NODE_QUOTE:
  case NODE_BQUOTE:
  case NODE_CELL:
    c->t = NODE_T;
    break;
  default:
    break;
  }
  return c;
}

/* Count the elements of a proper list. Returns -1 when the list is
 * circular; sets *improper when it ends in a non-nil tail. */
static long proper_list_length(NODE *x, int *improper) {
  NODE *slow = x, *fast = x;
  long n = 0;

  *improper = 0;
  while (!node_isnull(fast) && fast->t == NODE_CELL) {
    fast = fast->cdr;
    n++;
    if (node_isnull(fast) || fast->t != NODE_CELL)
      break;
    fast = fast->cdr;
    n++;
    slow = slow->cdr;
    if (slow == fast)
      return -1;
  }
  if (!node_isnull(fast) && fast->t != NODE_CELL)
    *improper = 1;
  return n;
}

static NODE *do_length(ENV *env, NODE *alist) {
  NODE *x, *c;
  int improper;
  long n = 0;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed length", alist);

  x = alist->car;
  if (x->t != NODE_CELL && x->t != NODE_NIL && x->t != NODE_STRING)
    return new_errorn("argument is not a list", alist);
  if (x->t == NODE_CELL) {
    n = proper_list_length(x, &improper);
    if (n < 0)
      return new_errorn("circular list", alist);
    if (improper)
      return new_errorn("argument is not a list", alist);
  }
  c = new_node();
  c->t = NODE_INT;
  c->i = x->t == NODE_NIL      ? 0
         : x->t == NODE_STRING ? (long)strlen(x->s)
                               : n;
  return c;
}

static NODE *do_list_length(ENV *env, NODE *alist) {
  NODE *x, *c;
  int improper;
  long n = 0;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed list-length", alist);

  x = alist->car;
  if (x->t != NODE_CELL && x->t != NODE_NIL)
    return new_errorn("argument is not a list", alist);
  if (x->t == NODE_CELL) {
    n = proper_list_length(x, &improper);
    if (n < 0)
      return new_node();
    if (improper)
      return new_errorn("argument is not a list", alist);
  }
  c = new_node();
  c->t = NODE_INT;
  c->i = n;
  return c;
}

static NODE *do_concatenate(ENV *env, NODE *alist) {
  NODE *x, *c, *l, *nn;
  BUFFER buf;
  int is_string;
  NODE *result_head = NULL, *result_tail = NULL;
  UNUSED(env);

  if (node_narg(alist) < 3)
    return new_errorn("malformed concatenate", alist);

  x = alist->car;
  if (x->t == NODE_QUOTE && x->car && x->car->t == NODE_IDENT) {
    x = x->car;
  }
  if (x->t != NODE_IDENT)
    return new_errorn("first argument is not a quote", alist);
  l = alist->cdr->car;
  if (l->t != NODE_CELL && l->t != NODE_NIL && l->t != NODE_STRING)
    return new_errorn("argument is not a list", alist);

  is_string = !strcmp(x->s, "string");

  if (is_string) {
    c = new_node();
    c->t = NODE_STRING;
    buf_init(&buf);

    alist = alist->cdr;
    while (!node_isnull(alist)) {
      nn = alist->car;
      if (nn->t != NODE_STRING) {
        free_node(c);
        c = new_errorn("argument is not string", nn);
        buf_free(&buf);
        return c;
      }
      buf_append(&buf, nn->s);
      alist = alist->cdr;
    }
    c->s = buf.ptr;
    return c;
  } else {
    alist = alist->cdr;
    while (alist && !node_isnull(alist)) {
      nn = alist->car;
      if (nn->t != NODE_CELL && nn->t != NODE_NIL) {
        return new_errorn("argument is not a list", nn);
      }
      while (nn && nn->t == NODE_CELL) {
        NODE *new_cell = new_node();
        new_cell->t = NODE_CELL;
        new_cell->car = nn->car;
        if (new_cell->car)
          ref_node(new_cell->car);
        new_cell->cdr = NULL;
        if (result_head == NULL) {
          result_head = new_cell;
          result_tail = new_cell;
        } else {
          result_tail->cdr = new_cell;
          result_tail = new_cell;
        }
        nn = nn->cdr;
      }
      alist = alist->cdr;
    }
    if (result_head == NULL) {
      c = new_node();
      c->t = NODE_NIL;
      return c;
    }
    result_tail->cdr = new_node();
    result_tail->cdr->t = NODE_NIL;
    return result_head;
  }
}

static NODE *do_make_string(ENV *env, NODE *alist) {
  NODE *x, *c;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed make-string", alist);

  x = alist->car;
  if (x->t != NODE_INT || x->i < 0)
    return new_errorn("malformed make-string", alist);
  c = new_node();
  c->t = NODE_STRING;
  c->s = (char *)malloc(x->i + 1);
  memset(c->s, ' ', x->i);
  *(c->s + x->i) = 0;
  return c;
}

static NODE *do_make_array(ENV *env, NODE *alist) {
  NODE *x, *c;
  int i, n;
  UNUSED(env);

  if (node_narg(alist) != 1)
    return new_errorn("malformed make-array", alist);

  x = alist->car;
  if (x->t != NODE_INT || x->i < 0)
    return new_errorn("malformed make-array", alist);
  n = x->i;

  c = new_node();
  if (n == 0)
    return c;
  c->t = NODE_CELL;
  x = c;
  for (i = 0; i < n - 1; i++) {
    x->cdr = new_node();
    x->cdr->t = NODE_CELL;
    x->cdr->car = new_node();
    x = x->cdr;
  }
  return c;
}

static NODE *do_nconc(ENV *env, NODE *alist) {
  NODE *x, *c, *n = NULL, *head = NULL;
  UNUSED(env);

  if (node_isnull(alist))
    return new_node();

  for (c = alist; !node_isnull(c->cdr); c = c->cdr) {
    int improper;
    x = c->car;
    if (!node_isnull(x) && x->t != NODE_CELL)
      return new_errorn("malformed nconc", alist);
    if (x->t == NODE_CELL && proper_list_length(x, &improper) < 0)
      return new_errorn("circular list", alist);
  }

  for (c = alist; !node_isnull(c); c = c->cdr) {
    x = c->car;
    if (node_isnull(x) && !node_isnull(c->cdr))
      continue;

    if (head) {
      while (n->cdr && n->cdr->t == NODE_CELL)
        n = n->cdr;
      free_node(n->cdr);
      n->cdr = x;
    } else
      head = n = x;
    ref_node(x);
  }

  return head;
}

static NODE *do_append(ENV *env, NODE *alist) {
  NODE *x, *c, *head = NULL, *tail = NULL;
  UNUSED(env);

  if (node_isnull(alist))
    return new_node();

  for (c = alist; !node_isnull(c->cdr); c = c->cdr) {
    int improper;
    x = c->car;
    if (!node_isnull(x) && x->t != NODE_CELL)
      return new_errorn("malformed append", alist);
    if (x->t == NODE_CELL && proper_list_length(x, &improper) < 0)
      return new_errorn("circular list", alist);
  }

  for (c = alist; !node_isnull(c->cdr); c = c->cdr) {
    for (x = c->car; !node_isnull(x); x = x->cdr) {
      NODE *nc;
      if (x->t != NODE_CELL) {
        free_node(head);
        return new_errorn("malformed append", alist);
      }
      nc = new_node();
      nc->t = NODE_CELL;
      nc->car = x->car;
      if (nc->car)
        ref_node(nc->car);
      if (head == NULL) {
        head = tail = nc;
      } else {
        tail->cdr = nc;
        tail = nc;
      }
    }
  }

  x = c->car;
  if (!head) {
    ref_node(x);
    return x;
  }
  tail->cdr = x;
  ref_node(x);
  return head;
}

static NODE *do_reverse(ENV *env, NODE *alist) {
  NODE *x, *head = NULL;
  UNUSED(env);

  if (!arg_count_eq(alist, 1))
    return new_errorn("malformed reverse", alist);

  x = alist->car;
  if (!node_isnull(x) && x->t != NODE_CELL)
    return new_errorn("argument is not a list", alist);
  if (x->t == NODE_CELL) {
    int improper;
    if (proper_list_length(x, &improper) < 0)
      return new_errorn("circular list", alist);
  }

  while (!node_isnull(x)) {
    NODE *nc = new_node();
    nc->t = NODE_CELL;
    nc->car = x->car;
    if (nc->car)
      ref_node(nc->car);
    if (head == NULL) {
      nc->cdr = new_node();
    } else {
      nc->cdr = head;
    }
    head = nc;
    x = x->cdr;
    if (x && x->t != NODE_CELL && !node_isnull(x)) {
      free_node(head);
      return new_errorn("argument is not a list", alist);
    }
  }

  if (head == NULL)
    return new_node();
  return head;
}

static NODE *do_aref(ENV *env, NODE *alist) {
  NODE *x, *c;
  UNUSED(env);

  if (node_narg(alist) != 2)
    return new_errorn("malformed aref", alist);

  x = alist->car;
  if (x->t != NODE_CELL)
    return new_errorn("malformed aref", alist);

  ref_node(x);
  c = new_node();
  c->t = NODE_AREF;
  c->car = alist;
  ref_node(alist);
  return c;
}

NODE *load_lisp(ENV *env, const char *fname) {
  NODE *ret, *top;
  SCANNER sv, *s = &sv;
  FILE *fp;

  fp = fopen(fname, "rb");
  if (!fp) {
    return new_errorf("%s", strerror(errno));
  }

  s_file_init(s, fp);

  top = parse_paren(s, PARSE_ANY);
  if (top == NULL) {
    NODE *e = new_node();
    e->t = NODE_ERROR;
    e->s = strdup(s->err ? s->err : "parse error");
    s_reset(s);
    fclose(fp);
    return e;
  }

  skip_white(s);
  if (!s_eof(s)) {
    free_node(top);
    fclose(fp);
    return invalid_token(s);
  }
  fclose(fp);

  ret = do_progn(env, top);
  if (ret && ret->t == NODE_TAIL) {
    NODE *tail_car = ret->car;
    if (tail_car)
      ref_node(tail_car);
    unref_node(ret);
    ret = eval_node(env, tail_car); // Evaluate the tail's content
  }

  free_node(top);
  return ret;
}

static NODE *do_load(ENV *env, NODE *alist) {
  NODE *x, *ret;

  if (node_narg(alist) != 1)
    return new_errorn("malformed load", alist);
  x = alist->car;
  if (x->t != NODE_STRING)
    return new_errorn("malformed load", alist);
  ret = load_lisp(env, x->s);
  if (ret->t == NODE_ERROR)
    return ret;
  free_node(ret);
  ret = new_node();
  ret->t = NODE_T;
  return ret;
}

static NODE *do_apply(ENV *env, NODE *alist) {
  NODE *c, *nn, *x = NULL, *head = NULL;

  if (node_narg(alist) < 2)
    return new_errorn("malformed apply", alist);

  for (c = alist->cdr; !node_isnull(c->cdr); c = c->cdr) {
    nn = new_node();
    nn->t = NODE_CELL;
    nn->car = c->car;
    ref_node(c->car);
    if (head) {
      x->cdr = nn;
      x = nn;
    } else
      head = x = nn;
  }

  if (!node_isnull(c->car) && c->car->t != NODE_CELL) {
    unref_node(head);
    return new_errorn("last argument should be list", alist);
  }
  if (head)
    x->cdr = c->car;
  else
    head = c->car;
  ref_node(c->car);

  nn = call_node(env, alist->car, head);
  free_node(head);
  return nn;
}

static NODE *do_while(ENV *env, NODE *alist) {
  ENV *newenv;
  NODE *c;
  int r;

  if (node_narg(alist) < 1)
    return new_errorn("malformed while", alist);

  newenv = new_env(env);

  while (1) {
    c = eval_node(env, alist->car);
    if (c->t == NODE_ERROR) {
      free_env(newenv);
      return c;
    }
    r = !node_isnull(c);
    free_node(c);
    if (r == 0)
      break;

    c = do_progn(newenv, alist->cdr);
    if (c->t == NODE_TAIL) {
      c = eval_node(newenv, c);
    }
    if (c->t == NODE_ERROR) {
      free_env(newenv);
      return c;
    }
    free_node(c);
  }

  c = new_node();
  free_env(newenv);
  return c;
}

void add_sym(ENV *env, NODE_TYPE t, const char *n, f_do f) {
  ITEM *ni;
  NODE *node;
  node = new_node();
  node->t = t;
  node->s = (char *)intern(n);
  node->f = f;
  if (t == NODE_BUILTINFUNC)
    node->op = binop_of(f);
  ni = (ITEM *)malloc(sizeof(ITEM));
  memset(ni, 0, sizeof(ITEM));
  ni->k = intern(n);
  ni->v = node;
  env->lf = (ITEM **)realloc(env->lf, sizeof(ITEM *) * (env->nf + 1));
  env->lf[env->nf] = ni;
  env->nf++;
}

void sort_syms(ENV *env) {
  qsort(env->lf, env->nf, sizeof(ITEM *), compare_item);
}

static void add_defaults(ENV *env) {
  add_sym(env, NODE_BUILTINFUNC, "%", do_rem);
  add_sym(env, NODE_BUILTINFUNC, "*", do_mul);
  add_sym(env, NODE_BUILTINFUNC, "+", do_plus);
  add_sym(env, NODE_BUILTINFUNC, "-", do_minus);
  add_sym(env, NODE_BUILTINFUNC, "/", do_div);
  add_sym(env, NODE_BUILTINFUNC, "1+", do_plus1);
  add_sym(env, NODE_BUILTINFUNC, "1-", do_minus1);
  add_sym(env, NODE_BUILTINFUNC, "<", do_lt);
  add_sym(env, NODE_BUILTINFUNC, "<=", do_le);
  add_sym(env, NODE_BUILTINFUNC, "=", do_eq);
  add_sym(env, NODE_BUILTINFUNC, ">", do_gt);
  add_sym(env, NODE_BUILTINFUNC, ">=", do_ge);
  add_sym(env, NODE_SPECIAL, "and", do_and);
  add_sym(env, NODE_BUILTINFUNC, "append", do_append);
  add_sym(env, NODE_BUILTINFUNC, "apply", do_apply);
  add_sym(env, NODE_BUILTINFUNC, "aref", do_aref);
  add_sym(env, NODE_BUILTINFUNC, "atom", do_atom);
  add_sym(env, NODE_BUILTINFUNC, "car", do_car);
  add_sym(env, NODE_BUILTINFUNC, "call/cc", do_call_cc);
  add_sym(env, NODE_BUILTINFUNC, "cdr", do_cdr);
  add_sym(env, NODE_BUILTINFUNC, "concatenate", do_concatenate);
  add_sym(env, NODE_SPECIAL, "catch", do_catch);
  add_sym(env, NODE_SPECIAL, "cond", do_cond);
  add_sym(env, NODE_BUILTINFUNC, "cons", do_cons);
  add_sym(env, NODE_BUILTINFUNC, "consp", do_consp);
  add_sym(env, NODE_SPECIAL, "decf", do_decf);
  add_sym(env, NODE_SPECIAL, "defmacro", do_defmacro);
  add_sym(env, NODE_SPECIAL, "defun", do_defun);
  add_sym(env, NODE_SPECIAL, "dolist", do_dolist);
  add_sym(env, NODE_SPECIAL, "dotimes", do_dotimes);
  add_sym(env, NODE_SPECIAL, "throw", do_throw);
  add_sym(env, NODE_BUILTINFUNC, "eq?", do_eq);
  add_sym(env, NODE_BUILTINFUNC, "eq", do_eq_ident);
  add_sym(env, NODE_BUILTINFUNC, "eql", do_eql);
  add_sym(env, NODE_BUILTINFUNC, "equal", do_equal);
  add_sym(env, NODE_BUILTINFUNC, "string=", do_string_eq);
  add_sym(env, NODE_BUILTINFUNC, "string-upcase", do_string_upcase);
  add_sym(env, NODE_BUILTINFUNC, "string-downcase", do_string_downcase);
  add_sym(env, NODE_BUILTINFUNC, "subseq", do_subseq);
  add_sym(env, NODE_BUILTINFUNC, "eval", do_eval);
  add_sym(env, NODE_BUILTINFUNC, "evenp", do_evenp);
  add_sym(env, NODE_BUILTINFUNC, "error", do_error);
  add_sym(env, NODE_BUILTINFUNC, "exit", do_exit);
  add_sym(env, NODE_SPECIAL, "flet", do_flet);
  add_sym(env, NODE_BUILTINFUNC, "float", do_float);
  add_sym(env, NODE_BUILTINFUNC, "format", do_format);
  add_sym(env, NODE_SPECIAL, "function", do_function);
  add_sym(env, NODE_BUILTINFUNC, "functionp", do_functionp);
  add_sym(env, NODE_BUILTINFUNC, "funcall", do_funcall);
  add_sym(env, NODE_BUILTINFUNC, "getenv", do_getenv);
  add_sym(env, NODE_SPECIAL, "if", do_if);
  add_sym(env, NODE_SPECIAL, "incf", do_incf);
  add_sym(env, NODE_SPECIAL, "labels", do_labels);
  add_sym(env, NODE_SPECIAL, "lambda", do_lambda);
  add_sym(env, NODE_BUILTINFUNC, "length", do_length);
  add_sym(env, NODE_BUILTINFUNC, "list-length", do_list_length);
  add_sym(env, NODE_SPECIAL, "let", do_let);
  add_sym(env, NODE_SPECIAL, "let*", do_let_s);
  add_sym(env, NODE_BUILTINFUNC, "list", do_list);
  add_sym(env, NODE_BUILTINFUNC, "listp", do_listp);
  add_sym(env, NODE_BUILTINFUNC, "load", do_load);
  add_sym(env, NODE_BUILTINFUNC, "make-array", do_make_array);
  add_sym(env, NODE_BUILTINFUNC, "make-string", do_make_string);
  add_sym(env, NODE_BUILTINFUNC, "abs", do_abs);
  add_sym(env, NODE_BUILTINFUNC, "expt", do_expt);
  add_sym(env, NODE_BUILTINFUNC, "max", do_max);
  add_sym(env, NODE_BUILTINFUNC, "min", do_min);
  add_sym(env, NODE_BUILTINFUNC, "mod", do_mod);
  add_sym(env, NODE_BUILTINFUNC, "sqrt", do_sqrt);
  add_sym(env, NODE_BUILTINFUNC, "rem", do_rem);
  add_sym(env, NODE_BUILTINFUNC, "nconc", do_nconc);
  add_sym(env, NODE_BUILTINFUNC, "not", do_not);
  add_sym(env, NODE_BUILTINFUNC, "null", do_null);
  add_sym(env, NODE_BUILTINFUNC, "oddp", do_oddp);
  add_sym(env, NODE_SPECIAL, "or", do_or);
  add_sym(env, NODE_BUILTINFUNC, "princ", do_princ);
  add_sym(env, NODE_BUILTINFUNC, "print", do_print);
  add_sym(env, NODE_BUILTINFUNC, "prin1", do_prin1);
  add_sym(env, NODE_BUILTINFUNC, "println", do_println);
  add_sym(env, NODE_SPECIAL, "progn", do_progn);
  add_sym(env, NODE_SPECIAL, "quote", do_quote);
  add_sym(env, NODE_BUILTINFUNC, "random", do_random);
  add_sym(env, NODE_BUILTINFUNC, "reverse", do_reverse);
  add_sym(env, NODE_BUILTINFUNC, "rplaca", do_rplaca);
  add_sym(env, NODE_BUILTINFUNC, "rplacd", do_rplacd);
  add_sym(env, NODE_SPECIAL, "setf", do_setf);
  add_sym(env, NODE_SPECIAL, "setq", do_setq);
  add_sym(env, NODE_BUILTINFUNC, "sleep", do_sleep);
  add_sym(env, NODE_BUILTINFUNC, "stringp", do_stringp);
  add_sym(env, NODE_BUILTINFUNC, "symbolp", do_symbolp);
  add_sym(env, NODE_BUILTINFUNC, "type-of", do_type_of);
  add_sym(env, NODE_BUILTINFUNC, "terpri", do_terpri);
  add_sym(env, NODE_BUILTINFUNC, "time", do_time);
  add_sym(env, NODE_BUILTINFUNC, "numberp", do_numberp);
  add_sym(env, NODE_SPECIAL, "while", do_while);
  sort_syms(env);

  load_libs(env);
}

/* If x is an integer comparison whose operands are integer literals or
 * variables, store its truth in *r and return 1 */
static INLINE int int_compare_in_place(ENV *env, NODE *x, int *r) {
  NODE *fn, *lhs, *rhs;
  long a, b;

  if (x->t != NODE_CELL || !x->car || x->car->t != NODE_IDENT)
    return 0;
  fn = look_func_ident(env, x->car);
  if (!fn || fn->op < BINOP_LT || !has_two_args(x->cdr))
    return 0;
  lhs = borrow_value(env, x->cdr->car);
  if (!lhs || lhs->t != NODE_INT)
    return 0;
  rhs = borrow_value(env, x->cdr->cdr->car);
  if (!rhs || rhs->t != NODE_INT)
    return 0;
  a = lhs->i;
  b = rhs->i;
  switch (fn->op) {
  case BINOP_LT:
    *r = a < b;
    break;
  case BINOP_LE:
    *r = a <= b;
    break;
  case BINOP_GT:
    *r = a > b;
    break;
  case BINOP_GE:
    *r = a >= b;
    break;
  default:
    *r = a == b;
    break;
  }
  return 1;
}

static NODE *eval_if(ENV *env, NODE *alist) {
  NODE *c, *else_cell, *branch;
  int r;

  if (node_isnull(alist) || node_isnull(alist->cdr))
    return new_errorn("malformed if", alist);
  else_cell = alist->cdr->cdr;
  if (!node_isnull(else_cell) && !node_isnull(else_cell->cdr))
    return new_errorn("malformed if", alist);

  /* a plain integer comparison needs no T/NIL node */
  if (!int_compare_in_place(env, alist->car, &r)) {
    c = eval_node(env, alist->car);
    if (c->t == NODE_ERROR)
      return c;
    r = !node_isnull(c);
    unref_node(c);
  }
  if (r) {
    branch = alist->cdr->car;
  } else {
    if (node_isnull(else_cell))
      return bool_node(0);
    branch = else_cell->car;
  }
  /* evaluate simple non-tail branches directly to skip an extra loop turn */
  if (branch) {
    if (branch->t == NODE_IDENT)
      return do_ident(env, branch);
    if (branch->t == NODE_INT || branch->t == NODE_DOUBLE ||
        branch->t == NODE_NIL || branch->t == NODE_T) {
      ref_node(branch);
      return branch;
    }
    if (branch->t == NODE_CELL && branch->car && branch->car->t == NODE_IDENT) {
      NODE *fn = look_func_ident(env, branch->car);
      if (fn && fn->op) {
        if (fn->op >= BINOP_PLUS) {
          if (has_two_args(branch->cdr))
            return eval_int_binop(env, fn, branch->cdr);
        } else if (has_one_arg(branch->cdr)) {
          return eval_int_unop(env, fn, branch->cdr);
        }
      }
    }
  }
  direct_tail_next = branch;
  direct_tail_env = NULL;
  return &direct_tail;
}

static NOINLINE NODE *eval_node_slow(ENV *env, NODE *node) {
  NODE *c;
  switch (node->t) {
  case NODE_TAIL:
  case NODE_LAMBDA:
  case NODE_BUILTINFUNC:
  case NODE_SPECIAL:
  case NODE_CHARACTER:
  case NODE_INT:
  case NODE_DOUBLE:
  case NODE_NIL:
  case NODE_T:
  case NODE_STRING:
  case NODE_ENV:
  case NODE_ERROR:
  case NODE_CONTINUATION:
    ref_node(node);
    return node;
  case NODE_QUOTE:
    c = node->car;
    ref_node(c);
    return c;
  case NODE_BQUOTE:
    return do_bquote(env, node);
  case NODE_IDENT:
    return do_ident(env, node);
  case NODE_CELL:
    c = node->car;
    if (!c)
      return new_errorn(ILLEGAL_FUNCTION_CALL, node);
    if (c->t == NODE_CELL && c->car && c->car->t == NODE_IDENT &&
        !strcmp(c->car->s, "lambda")) {
      NODE *r = do_lambda(env, c->cdr);
      if (r->t != NODE_LAMBDA) {
        unref_node(r);
        return new_errorn(ILLEGAL_FUNCTION_CALL, node);
      }
      c = call_node(env, r, node->cdr);
      unref_node(r);
      return c ? c : new_node();
    }
    return new_errorn(ILLEGAL_FUNCTION_CALL, node);
  case NODE_AREF: {
    NODE *x = node->car ? node->car->car : NULL;
    NODE *ix = node->car && node->car->cdr ? node->car->cdr->car : NULL;
    long i, n;
    if (!ix || ix->t != NODE_INT)
      return new_errorn("malformed aref", node);
    n = ix->i;
    for (i = 0; i < n; i++) {
      if (node_isnull(x) || x->t != NODE_CELL)
        break;
      x = x->cdr;
    }
    if (node_isnull(x) || x->t != NODE_CELL || !x->car)
      return new_node();
    x = x->car;
    ref_node(x);
    return x;
  }
  }
  return new_error("unknown node");
}

static NOINLINE NODE *eval_builtin_call(ENV *env, f_do f, NODE *args) {
  NODE *x = eval_list(env, args);
  NODE *c;
  if (x->t == NODE_ERROR)
    return x;
  c = f(env, x);
  unref_node(x);
  return c ? c : new_node();
}

static NOINLINE NODE *eval_macro_call(ENV *env, NODE *node, const char *name) {
  NODE *r = look_macro(env, name);
  NODE *c;
  if (!r)
    return new_errorn(ILLEGAL_FUNCTION_CALL, node);
  c = call_lambda_general(env, r, node->cdr, 1, 0);
  unref_node(r);
  return c ? c : new_node();
}

static INLINE NODE *eval_node_dispatch(ENV *env, NODE *node, ENV *owned_env) {
  NODE *c;
  if (node->t == NODE_CELL && node->car && node->car->t == NODE_IDENT) {
    NODE *r = look_func_ident(env, node->car);
    if (r) {
      if (r->op) {
        if (r->op >= BINOP_PLUS) {
          if (has_two_args(node->cdr))
            return eval_int_binop(env, r, node->cdr);
        } else if (has_one_arg(node->cdr)) {
          return eval_int_unop(env, r, node->cdr);
        }
      }
      if (r->t == NODE_SPECIAL) {
        if (r->f == do_if)
          return eval_if(env, node->cdr);
        c = r->f(env, node->cdr);
        return c ? c : new_node();
      }
      if (r->t == NODE_BUILTINFUNC)
        return eval_builtin_call(env, r->f, node->cdr);
      {
        ENV *reuse_env =
            (owned_env && owned_env == env && owned_env->r == 1 &&
             !owned_env->nf && !owned_env->nm)
                ? owned_env
                : NULL;
        ref_node(r);
        c = call_simple_lambda(env, r, node->cdr, reuse_env);
        unref_node(r);
        return c ? c : new_node();
      }
    }
    return eval_macro_call(env, node, node->car->s);
  }
  return eval_node_slow(env, node);
}

NODE *eval_node(ENV *env, NODE *node) {
  NODE *ret = NULL;
  ENV *curr_env = env;
  ENV *owned_env = NULL;
  NODE *curr_node = node;

  /* literals and variables never produce a tail call */
  if (node->t == NODE_IDENT)
    return do_ident(env, node);
  if (node->t == NODE_INT || node->t == NODE_DOUBLE || node->t == NODE_NIL ||
      node->t == NODE_T) {
    ref_node(node);
    return node;
  }

  while (1) {
    ret = eval_node_dispatch(curr_env, curr_node, owned_env);
    if (ret == &direct_tail || (ret && ret->t == NODE_TAIL)) {
      NODE *next_node;
      ENV *next_env;

      if (ret == &direct_tail) {
        next_node = direct_tail_next;
        next_env = direct_tail_env;
      } else {
        next_node = ret->car;
        next_env = (ENV *)ret->cdr;
      }

      if (next_node)
        ref_node(next_node);

      if (ret != &direct_tail) {
        ret->car = NULL;
        ret->cdr = NULL;
        unref_node(ret);
      }

      if (curr_node != node) {
        unref_node(curr_node);
      }
      curr_node = next_node;

      if (next_env) {
        if (owned_env)
          unref_env(owned_env);
        owned_env = next_env;
        curr_env = next_env;
      }

      if (curr_node) {
        if (curr_node->t == NODE_IDENT) {
          ret = do_ident(curr_env, curr_node);
          break;
        }
        if (curr_node->t == NODE_INT || curr_node->t == NODE_DOUBLE ||
            curr_node->t == NODE_NIL || curr_node->t == NODE_T) {
          ref_node(curr_node);
          ret = curr_node;
          break;
        }
      }
      continue;
    }
    break;
  }

  if (owned_env)
    unref_env(owned_env);
  if (curr_node != node)
    unref_node(curr_node);
  return ret;
}

int main(int argc, char *argv[]) {
  ENV *env;
  NODE *node, *ret;
  SCANNER sv, *s = &sv;

  srand(time(NULL) ^ getpid());

  if (argc > 1) {
    int err = 0;
    env = new_env(NULL);
    add_defaults(env);
    ret = load_lisp(env, argv[1]);
    if (ret->t == NODE_ERROR) {
      fprintf(stderr, "cisp: %s\n", ret->s);
      err = 1;
    }
    free_node(ret);
    gc_collect(env);
    free_env(env);
    exit(err);
  }

  s_file_init(s, stdin);

  env = new_env(NULL);
  add_defaults(env);
  while (!s_eof(s)) {
    if (isatty(fileno(stdin)))
      printf("> ");

    node = parse_any(s, PARSE_ANY);
    if (node == NULL) {
      if (!isatty(fileno(stdin)))
        break;
      if (s->err)
        fprintf(stderr, "cisp: %s\n", s->err);
      s_reset(s);
      continue;
    }

    ret = eval_node(env, node);
    if (ret->t == NODE_ERROR) {
      fprintf(stderr, "cisp: %s\n", ret->s);
    } else if (isatty(fileno(stdin))) {
      puts("");
      dump_node(ret);
    }
    free_node(ret);
    free_node(node);
    gc_collect(env);
  }
  free_env(env);
  return 0;
}

/* vim:set et sw=2 cino=>2,\:0: */
