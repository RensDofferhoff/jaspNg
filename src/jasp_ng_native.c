#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <Rversion.h>
#include <R_ext/Rdynload.h>

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "blake3.h"

static void bytes_to_hex(const uint8_t *in, size_t n, char *out) {
  static const char hex[] = "0123456789abcdef";
  for (size_t i = 0; i < n; ++i) {
    out[2 * i]     = hex[(in[i] >> 4) & 0x0F];
    out[2 * i + 1] = hex[in[i] & 0x0F];
  }
  out[2 * n] = '\0';
}

/* Stream a single raw vector or length-1 character string into BLAKE3. */
static void update_hasher_from_sexp(blake3_hasher *hasher, SEXP x) {
  if (x == R_NilValue) {
    return;
  }
  if (TYPEOF(x) == RAWSXP) {
    R_xlen_t n = Rf_xlength(x);
    if (n > 0) {
      blake3_hasher_update(hasher, RAW(x), (size_t)n);
    }
    return;
  }
  if (TYPEOF(x) == STRSXP) {
    R_xlen_t n = Rf_xlength(x);
    for (R_xlen_t i = 0; i < n; ++i) {
      SEXP elt = STRING_ELT(x, i);
      if (elt != NA_STRING) {
        const char *s = Rf_translateCharUTF8(elt);
        blake3_hasher_update(hasher, s, strlen(s));
      }
    }
    return;
  }
  if (TYPEOF(x) == REALSXP) {
    R_xlen_t n = Rf_xlength(x);
    if (n > 0) {
      blake3_hasher_update(hasher, REAL(x), (size_t)n * sizeof(double));
    }
    return;
  }
  if (TYPEOF(x) == INTSXP) {
    R_xlen_t n = Rf_xlength(x);
    if (n > 0) {
      blake3_hasher_update(hasher, INTEGER(x), (size_t)n * sizeof(int));
    }
    return;
  }
  if (TYPEOF(x) == LGLSXP) {
    R_xlen_t n = Rf_xlength(x);
    if (n > 0) {
      blake3_hasher_update(hasher, LOGICAL(x), (size_t)n * sizeof(int));
    }
    return;
  }
  Rf_error("jasp_blake3_chunks: unsupported chunk type '%s'", Rf_type2char(TYPEOF(x)));
}

SEXP C_jasp_blake3_raw(SEXP x) {
  blake3_hasher hasher;
  blake3_hasher_init(&hasher);
  update_hasher_from_sexp(&hasher, x);

  uint8_t digest[BLAKE3_OUT_LEN];
  blake3_hasher_finalize(&hasher, digest, BLAKE3_OUT_LEN);

  char hex[BLAKE3_OUT_LEN * 2 + 1];
  bytes_to_hex(digest, BLAKE3_OUT_LEN, hex);
  return Rf_mkString(hex);
}

SEXP C_jasp_blake3_chunks(SEXP chunks) {
  if (TYPEOF(chunks) != VECSXP) {
    Rf_error("jasp_blake3_chunks expects a list of raw/character/atomic chunks");
  }
  blake3_hasher hasher;
  blake3_hasher_init(&hasher);
  R_xlen_t n = Rf_xlength(chunks);
  for (R_xlen_t i = 0; i < n; ++i) {
    update_hasher_from_sexp(&hasher, VECTOR_ELT(chunks, i));
  }

  uint8_t digest[BLAKE3_OUT_LEN];
  blake3_hasher_finalize(&hasher, digest, BLAKE3_OUT_LEN);

  char hex[BLAKE3_OUT_LEN * 2 + 1];
  bytes_to_hex(digest, BLAKE3_OUT_LEN, hex);
  return Rf_mkString(hex);
}

/* Return the non-moving SEXP pointer address as a lowercase hex string (O(1), zero copy). */
SEXP C_jasp_sexp_addr(SEXP x) {
  char buf[32];
  snprintf(buf, sizeof(buf), "%p", (const void *)x);
  return Rf_mkString(buf);
}

/* Tiny open-addressing pointer hash set for cycle-safe SEXP graph walks. */
typedef struct {
  const void **slots;
  size_t cap;
  size_t len;
} ptr_set;

static void ptr_set_init(ptr_set *s, size_t initial_cap) {
  s->cap = initial_cap;
  s->len = 0;
  s->slots = (const void **)calloc(initial_cap, sizeof(const void *));
  if (!s->slots) {
    Rf_error("jasp_has_externalptr: out of memory");
  }
}

static void ptr_set_free(ptr_set *s) {
  free(s->slots);
  s->slots = NULL;
  s->cap = 0;
  s->len = 0;
}

static size_t hash_ptr(const void *p) {
  uintptr_t v = (uintptr_t)p;
  v ^= v >> 33;
  v *= (uintptr_t)0xff51afd7ed558ccdULL;
  v ^= v >> 33;
  v *= (uintptr_t)0xc4ceb9fe1a85ec53ULL;
  v ^= v >> 33;
  return (size_t)v;
}

static int ptr_set_insert(ptr_set *s, const void *p) {
  if (!p) return 0;
  if ((s->len + 1) * 10 >= s->cap * 7) {
    size_t new_cap = s->cap * 2;
    const void **new_slots = (const void **)calloc(new_cap, sizeof(const void *));
    if (!new_slots) {
      ptr_set_free(s);
      Rf_error("jasp_has_externalptr: out of memory");
    }
    for (size_t i = 0; i < s->cap; ++i) {
      const void *old_p = s->slots[i];
      if (old_p) {
        size_t idx = hash_ptr(old_p) & (new_cap - 1);
        while (new_slots[idx]) idx = (idx + 1) & (new_cap - 1);
        new_slots[idx] = old_p;
      }
    }
    free(s->slots);
    s->slots = new_slots;
    s->cap = new_cap;
  }
  size_t mask = s->cap - 1;
  size_t idx = hash_ptr(p) & mask;
  while (s->slots[idx]) {
    if (s->slots[idx] == p) return 0; /* already visited */
    idx = (idx + 1) & mask;
  }
  s->slots[idx] = p;
  s->len++;
  return 1;
}

static int is_skip_env(SEXP e) {
  if (e == R_GlobalEnv || e == R_BaseEnv || e == R_BaseNamespace || e == R_EmptyEnv) {
    return 1;
  }
  /* Skip package namespaces (recognized by R_IsNamespaceEnv or .__NAMESPACE__. binding). */
  if (R_IsNamespaceEnv(e)) {
    return 1;
  }
  return 0;
}

static int walk_has_extptr(SEXP x, ptr_set *seen, int depth);

#if defined(R_VERSION) && R_VERSION >= R_Version(4, 6, 0)
typedef struct {
  ptr_set *seen;
  int depth;
  int found;
} attrib_walk_ctx;

static SEXP check_attrib_cb(SEXP tag, SEXP val, void *data) {
  (void)tag;
  attrib_walk_ctx *ctx = (attrib_walk_ctx *)data;
  if (walk_has_extptr(val, ctx->seen, ctx->depth + 1)) {
    ctx->found = 1;
    return R_GlobalEnv; /* non-NULL terminates R_mapAttrib early */
  }
  return NULL; /* C NULL continues R_mapAttrib iteration */
}
#endif

static int walk_has_extptr(SEXP x, ptr_set *seen, int depth) {
  if (x == R_NilValue) return 0;
  if (depth > 256) return 0;

  int t = TYPEOF(x);
  if (t == EXTPTRSXP || t == WEAKREFSXP) {
    return 1;
  }
  /* Detect R connection handles (integer with class containing "connection"). */
  if (t == INTSXP && Rf_inherits(x, "connection")) {
    return 1;
  }

  /* Cycle guard for composite/attributed/environment nodes. */
  if (t == ENVSXP || t == VECSXP || t == EXPRSXP || t == CLOSXP ||
      t == LANGSXP || t == LISTSXP || t == S4SXP) {
    if (!ptr_set_insert(seen, (const void *)x)) {
      return 0;
    }
  }

  /* Inspect attributes via R 4.6+ public R_mapAttrib API (zero non-API ATTRIB calls). */
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 6, 0)
  attrib_walk_ctx actx;
  actx.seen = seen;
  actx.depth = depth;
  actx.found = 0;
  R_mapAttrib(x, check_attrib_cb, &actx);
  if (actx.found) return 1;
#else
  SEXP attrs = ATTRIB(x);
  if (attrs != R_NilValue) {
    if (walk_has_extptr(attrs, seen, depth + 1)) return 1;
  }
#endif

  switch (t) {
    case VECSXP:
    case EXPRSXP: {
      R_xlen_t n = Rf_xlength(x);
      for (R_xlen_t i = 0; i < n; ++i) {
        if (walk_has_extptr(VECTOR_ELT(x, i), seen, depth + 1)) return 1;
      }
      return 0;
    }
    case LISTSXP:
    case LANGSXP:
    case DOTSXP: {
      for (SEXP cur = x; cur != R_NilValue; cur = CDR(cur)) {
        if (walk_has_extptr(CAR(cur), seen, depth + 1)) return 1;
      }
      return 0;
    }
    case CLOSXP: {
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 5, 0)
      if (walk_has_extptr(R_ClosureFormals(x), seen, depth + 1)) return 1;
      if (walk_has_extptr(R_ClosureBody(x), seen, depth + 1)) return 1;
      SEXP cenv = R_ClosureEnv(x);
#else
      if (walk_has_extptr(FORMALS(x), seen, depth + 1)) return 1;
      if (walk_has_extptr(BODY(x), seen, depth + 1)) return 1;
      SEXP cenv = CLOENV(x);
#endif
      if (cenv != R_NilValue && !is_skip_env(cenv)) {
        if (walk_has_extptr(cenv, seen, depth + 1)) return 1;
      }
      return 0;
    }
    case ENVSXP: {
      if (is_skip_env(x)) return 0;
      SEXP names = PROTECT(R_lsInternal3(x, TRUE, FALSE));
      R_xlen_t n = Rf_xlength(names);
      int found = 0;
      for (R_xlen_t i = 0; i < n; ++i) {
        SEXP sym = Rf_installTrChar(STRING_ELT(names, i));
        /* Avoid forcing active bindings (could trigger arbitrary side effects). */
        if (R_BindingIsActive(sym, x)) continue;
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 5, 0)
        SEXP val = R_getVarEx(sym, x, FALSE, R_UnboundValue);
#else
        SEXP val = Rf_findVarInFrame3(x, sym, FALSE);
#endif
        if (val == R_UnboundValue || val == R_MissingArg) continue;
        if (walk_has_extptr(val, seen, depth + 1)) { found = 1; break; }
      }
      UNPROTECT(1);
      return found;
    }
    case S4SXP: {
      /* All S4 slots live in attributes, already checked above. */
      return 0;
    }
    default:
      return 0;
  }
}

SEXP C_jasp_has_externalptr(SEXP x) {
  ptr_set seen;
  ptr_set_init(&seen, 128);
  int res = walk_has_extptr(x, &seen, 0);
  ptr_set_free(&seen);
  return Rf_ScalarLogical(res);
}

static const R_CallMethodDef CallEntries[] = {
  {"C_jasp_blake3_raw",       (DL_FUNC) &C_jasp_blake3_raw,       1},
  {"C_jasp_blake3_chunks",    (DL_FUNC) &C_jasp_blake3_chunks,    1},
  {"C_jasp_sexp_addr",        (DL_FUNC) &C_jasp_sexp_addr,        1},
  {"C_jasp_has_externalptr",  (DL_FUNC) &C_jasp_has_externalptr,  1},
  {NULL, NULL, 0}
};

void R_init_jaspNg(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
