#include "compat.h"
#include <stdio.h>
#include <string.h>

extern SEXP sym_S7_class;
extern SEXP sym_S7_class_legacy;
extern SEXP sym_S7_version;
extern SEXP sym_class;
extern SEXP sym_dot_S3Class;

extern SEXP sym_name;
extern SEXP sym_parent;
extern SEXP sym_package;
extern SEXP sym_properties;
extern SEXP sym_abstract;
extern SEXP sym_constructor;
extern SEXP sym_validator;

extern SEXP ns_S7;

extern SEXP sym_u_getting_prop;
extern SEXP sym_u_setting_prop;
extern SEXP sym_u_should_validate;

extern SEXP sym_comment;

extern SEXP sym_u_names;
extern SEXP sym_u_dim;
extern SEXP sym_u_dimnames;
extern SEXP sym_u_class;
extern SEXP sym_u_tsp;
extern SEXP sym_u_comment;
extern SEXP sym_u_row_names;

extern SEXP fn_base_quote;

extern SEXP R_TRUE;
extern SEXP R_FALSE;

// Read the stored S7 class object, falling back to the legacy "S7_class"
// attribute name so objects created with an older version of S7 keep working.
// Can be removed >1 year after S7 0.3.0
static inline
SEXP get_S7_class(SEXP object) {
  SEXP S7_class = Rf_getAttrib(object, sym_S7_class);
  if (S7_class == R_NilValue)
    S7_class = Rf_getAttrib(object, sym_S7_class_legacy);
  if (TYPEOF(S7_class) == ENVSXP && Rf_inherits(S7_class, "S7_class_ref"))
    S7_class = s7_get_var_in_frame(S7_class, sym_class, R_NilValue);
  return S7_class;
}

// R-callable wrapper around get_S7_class().
SEXP S7_class_(SEXP object) {
  return get_S7_class(object);
}

SEXP obj_addr_(SEXP object) {
  char address[2 * sizeof(void *) + 3];
  snprintf(address, sizeof(address), "%p", (void *) object);
  return Rf_mkString(address);
}

static inline
SEXP eval_here(SEXP lang) {
  PROTECT(lang);
  SEXP ans = Rf_eval(lang, ns_S7);
  UNPROTECT(1);
  return ans;
}

static inline
SEXP ns_get(const char* name) {
  SEXP val = s7_get_var_in_frame(ns_S7, Rf_install(name), NULL);
  if (val == NULL)
    Rf_error("Can't find `%s` in the S7 namespace.", name);
  return val;
}

static inline
SEXP protect_quote_if_needed(SEXP object, int* n_protected) {
  switch (TYPEOF(object)) {
  case LANGSXP:
  case SYMSXP:
    ++*n_protected;
    return PROTECT(Rf_lang2(fn_base_quote, object));
  default:
    return object;
  }
}

static __attribute__((noreturn))
void signal_is_not_S7(SEXP object) {
  static SEXP check_is_S7 = NULL;
  if (check_is_S7 == NULL)
    check_is_S7 = ns_get("check_is_S7");

  eval_here(Rf_lang2(check_is_S7, object));
  Rf_error("Internal error: native and R checks disagree on whether the object is S7");
}


static __attribute__((noreturn))
void signal_prop_error(const char* msg, SEXP object, SEXP name) {
  static SEXP signal_prop_error = NULL;
  if (signal_prop_error == NULL)
    signal_prop_error = ns_get("signal_prop_error");

  int n_protected = 0;
  SEXP msg_string = PROTECT(Rf_mkString(msg));
  n_protected++;
  // Quote the object so it doesn't evaluate in Rf_eval()
  object = protect_quote_if_needed(object, &n_protected);
  eval_here(Rf_lang4(signal_prop_error, msg_string, object, name));
  UNPROTECT(n_protected);
  Rf_error("Internal error: signal_prop_error() returned");
}

static __attribute__((noreturn))
void signal_prop_error_unknown(SEXP object, SEXP name) {
  signal_prop_error("Property not found.", object, name);
}

static inline
int name_idx(SEXP list, SEXP name_rchar) {
  SEXP names = Rf_getAttrib(list, R_NamesSymbol);
  const char* name = CHAR(name_rchar);

  if (TYPEOF(names) == STRSXP) {
    for (int i = 0, n = Rf_length(names); i < n; i++) {
      SEXP elt = STRING_ELT(names, i);
      if (elt == name_rchar || strcmp(CHAR(elt), name) == 0)
        return i;
    }
  }
  return -1;
}

static inline
SEXP extract_name(SEXP list, SEXP name_rchar) {
  int i = name_idx(list, name_rchar);
  return i == -1 ? R_NilValue : VECTOR_ELT(list, i);
}

static inline
SEXP prop_storage_sym(SEXP name_sym) {
  // Handle properties that would otherwise clash with base R attributes.
  if (name_sym == R_NamesSymbol)    return sym_u_names;
  if (name_sym == R_DimSymbol)      return sym_u_dim;
  if (name_sym == R_DimNamesSymbol) return sym_u_dimnames;
  if (name_sym == R_ClassSymbol)    return sym_u_class;
  if (name_sym == R_TspSymbol)      return sym_u_tsp;
  if (name_sym == sym_comment)      return sym_u_comment;
  if (name_sym == R_RowNamesSymbol) return sym_u_row_names;
  return name_sym;
}

SEXP prop_storage_rename_(SEXP names) {
  if (names == R_NilValue)
    return names;
  if (TYPEOF(names) != STRSXP)
    Rf_error("`names` must be a character vector.");

  R_xlen_t n = Rf_xlength(names);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP name_rchar = STRING_ELT(names, i);
    if (name_rchar == NA_STRING) {
      SET_STRING_ELT(out, i, name_rchar);
    } else {
      SEXP storage_sym = prop_storage_sym(Rf_installTrChar(name_rchar));
      SET_STRING_ELT(out, i, PRINTNAME(storage_sym));
    }
  }
  UNPROTECT(1);
  return out;
}


static inline
Rboolean class_contains(SEXP klass, const char* name) {
  // S7 classes are typically at the tail of the class vector.
  if (TYPEOF(klass) == STRSXP) {
    for (int i = Rf_length(klass)-1; i >= 0; i--) {
      if (strcmp(CHAR(STRING_ELT(klass, i)), name) == 0)
        return TRUE;
    }
  }
  return FALSE;
}

static inline
Rboolean inherits2(SEXP object, const char* name) {
  if (class_contains(Rf_getAttrib(object, R_ClassSymbol), name))
    return TRUE;

  if (Rf_isS4(object)) {
    // Formal S4 subclasses store their inherited S7 classes in .S3Class.
    return class_contains(Rf_getAttrib(object, sym_dot_S3Class), name);
  }
  return FALSE;
}

static inline
Rboolean is_s7_object(SEXP object) {
  return inherits2(object, "S7_object");
}

static inline
Rboolean is_s7_class(SEXP object) {
  return inherits2(object, "S7_class");
}

static inline
void check_is_S7(SEXP object) {
  if (is_s7_object(object))
    return;
  signal_is_not_S7(object);
}

static inline
SEXP pseudo_null(void) {
  static SEXP pseudo_NULL = NULL;
  if (pseudo_NULL == NULL)
    pseudo_NULL = Rf_install("\001NULL\001");
  return pseudo_NULL;
}

static inline
SEXP prop_get_storage(SEXP object, SEXP name_sym) {
  SEXP value = Rf_getAttrib(object, name_sym);
  return value == pseudo_null() ? R_NilValue : value;
}

static inline
SEXP prop_set_storage(SEXP object, SEXP name_sym, SEXP value) {
  if (value == R_NilValue)
    value = pseudo_null();
  Rf_setAttrib(object, name_sym, value);
  return object;
}


// Each callback puts a guard on its own copy of the representation version.
// S7_data() strips the version, and S7_data<- carries it across replacement.
// The pointer holds an interned property symbol (R_NilValue for validation)
// until the call ends. Copies share the pointer, and R clears it on deserialization.
// Its protected field links to the version that was active before this call.
static SEXP sym_guard;

static inline
SEXP version_guard(SEXP version) {
  SEXP guard = Rf_getAttrib(version, sym_guard);
  return TYPEOF(guard) == EXTPTRSXP ? guard : R_NilValue;
}

enum guard_match { NO_GUARD, OTHER_PROPERTY, SAME_PROPERTY };

static enum guard_match find_guard(SEXP object, SEXP kind, SEXP property) {
  SEXP version = Rf_getAttrib(object, sym_S7_version);
  enum guard_match match = NO_GUARD;
  for (SEXP guard = version_guard(version); guard != R_NilValue;
       guard = version_guard(R_ExternalPtrProtected(guard))) {
    void* active = R_ExternalPtrAddr(guard);
    if (active != NULL && R_ExternalPtrTag(guard) == kind) {
      if (active == (void*) property)
        return SAME_PROPERTY;
      match = OTHER_PROPERTY;
    }
  }
  return match;
}

SEXP validation_deferred_(SEXP object) {
  return find_guard(object, sym_u_should_validate, R_NilValue) == SAME_PROPERTY ?
      R_TRUE : R_FALSE;
}

static SEXP prop_call_env = NULL;

void prop_init(void) {
  if (prop_call_env != NULL)
    Rf_error("Internal error: property call environment is already initialized");

  sym_guard = Rf_install("_S7_guard");
  SEXP call = PROTECT(Rf_lang3(Rf_install("new.env"), R_FALSE, ns_S7));
  prop_call_env = Rf_eval(call, R_BaseEnv);
  R_PreserveObject(prop_call_env);
  UNPROTECT(1);
}

static SEXP prop_call_symbol(SEXP S7_class, SEXP name) {
  SEXP class_name = Rf_getAttrib(S7_class, sym_name);
  if (TYPEOF(class_name) != STRSXP || Rf_length(class_name) != 1)
    Rf_error("Internal error: S7 class name must be a string");

  SEXP class_name_rchar = STRING_ELT(class_name, 0);
  SEXP name_rchar = STRING_ELT(name, 0);
  const char* class_name_char = CHAR(class_name_rchar);
  const char* name_char = CHAR(name_rchar);

  int class_name_len = LENGTH(class_name_rchar);
  int name_len = LENGTH(name_rchar);
  int call_name_len = class_name_len + name_len + 3;
  char* call_name = R_alloc(call_name_len + 1, sizeof(char));

  call_name[0] = '<';
  memcpy(call_name + 1, class_name_char, class_name_len);
  call_name[class_name_len + 1] = '>';
  call_name[class_name_len + 2] = '@';
  memcpy(call_name + class_name_len + 3, name_char, name_len + 1);

  SEXP call_name_rchar = PROTECT(
      Rf_mkCharLenCE(call_name, call_name_len, CE_NATIVE));
  SEXP call_sym = Rf_installTrChar(call_name_rchar);
  UNPROTECT(1);

  return call_sym;
}

struct guarded_call {
  SEXP call;
  SEXP env;
  SEXP object;
  SEXP version;
  SEXP guard;
};

static SEXP guarded_eval(void* data) {
  struct guarded_call* ctx = data;
  Rf_setAttrib(ctx->object, sym_S7_version, ctx->version);
  return Rf_eval(ctx->call, ctx->env);
}

static void guarded_cleanup(void* data, Rboolean jump) {
  struct guarded_call* ctx = data;
  SEXP previous = R_ExternalPtrProtected(ctx->guard);
  R_ClearExternalPtr(ctx->guard);
  if (Rf_getAttrib(ctx->object, sym_S7_version) == ctx->version)
    Rf_setAttrib(ctx->object, sym_S7_version, previous);
  // Shallow copies share this private version. Restore its enclosing guard;
  // deep copies can still recognize an expired guard by its cleared pointer.
  Rf_setAttrib(ctx->version, sym_guard, version_guard(previous));
  if (ctx->env == prop_call_env)
    s7_clear_var_in_frame(prop_call_env, CAR(ctx->call));
}

static SEXP eval_with_guard(SEXP call, SEXP env, SEXP object, SEXP kind,
                            SEXP property) {
  // A retained or deserialized copy can carry an expired enclosing guard.
  SEXP previous = Rf_getAttrib(object, sym_S7_version);
  SEXP parent = version_guard(previous);
  while (parent != R_NilValue && R_ExternalPtrAddr(parent) == NULL) {
    previous = R_ExternalPtrProtected(parent);
    parent = version_guard(previous);
  }
  SEXP guard = PROTECT(R_MakeExternalPtr((void*) property, kind, previous));
  SEXP version = PROTECT(previous == R_NilValue ?
      Rf_allocVector(INTSXP, 0) : Rf_shallow_duplicate(previous));
  Rf_setAttrib(version, sym_guard, guard);

  struct guarded_call ctx = {call, env, object, version, guard};
  SEXP result = PROTECT(R_UnwindProtect(
      guarded_eval, &ctx, guarded_cleanup, &ctx, NULL));
  if (result != object && Rf_getAttrib(result, sym_S7_version) == version)
    Rf_setAttrib(result, sym_S7_version, previous);
  UNPROTECT(3);
  return result;
}

SEXP with_validation_guard_(SEXP object, SEXP env) {
  // Evaluate fun(object) in the R wrapper's frame with ordinary value semantics.
  SEXP self = PROTECT(Rf_shallow_duplicate(object));
  SEXP object_sym = Rf_install("object");
  Rf_defineVar(object_sym, self, env);
  SEXP call = PROTECT(Rf_lang2(Rf_install("fun"), object_sym));
  SEXP result = eval_with_guard(
      call, env, self, sym_u_should_validate, R_NilValue);
  UNPROTECT(2);
  return result;
}

static inline
SEXP do_getter_call(SEXP getter, SEXP S7_class, SEXP name, SEXP object,
                    SEXP name_sym) {
  int n_protected = 0;
  SEXP fn_sym = prop_call_symbol(S7_class, name);

  Rf_defineVar(fn_sym, getter, prop_call_env);

  SEXP self = object;
  object = protect_quote_if_needed(object, &n_protected);

  // Support both function(self) and function(self, name) signatures.
  // `name` is a string, so it self-evaluates and needs no quoting.
  SEXP call;
  if (Rf_length(getClosureFormals(getter)) >= 2) {
    call = PROTECT(Rf_lang3(fn_sym, object, name));
  } else {
    call = PROTECT(Rf_lang2(fn_sym, object));
  }
  ++n_protected;
  SEXP result = eval_with_guard(
      call, prop_call_env, self, sym_u_getting_prop, name_sym);

  UNPROTECT(n_protected);
  return result;
}

static inline
SEXP do_setter_call(SEXP setter, SEXP S7_class, SEXP name, SEXP object,
                    SEXP name_sym, SEXP value) {
  int n_protected = 0;
  SEXP fn_sym = prop_call_symbol(S7_class, name);

  Rf_defineVar(fn_sym, setter, prop_call_env);

  SEXP self = object;
  object = protect_quote_if_needed(object, &n_protected);
  value = protect_quote_if_needed(value, &n_protected);

  // Support both function(self, value) and function(self, name, value)
  // signatures. `name` is a string, so it self-evaluates and needs no quoting.
  SEXP call;
  if (Rf_length(getClosureFormals(setter)) >= 3) {
    call = PROTECT(Rf_lang4(fn_sym, object, name, value));
  } else {
    call = PROTECT(Rf_lang3(fn_sym, object, value));
  }
  ++n_protected;
  SEXP result = eval_with_guard(
      call, prop_call_env, self, sym_u_setting_prop, name_sym);

  UNPROTECT(n_protected);
  return result;
}

static inline
void prop_validate(SEXP property, SEXP value, SEXP object, SEXP name) {

  static SEXP prop_validate = NULL;
  if (prop_validate == NULL)
    prop_validate = ns_get("prop_validate");

  int n_protected = 0;
  SEXP value_arg = protect_quote_if_needed(value, &n_protected);
  SEXP object_arg = protect_quote_if_needed(object, &n_protected);
  SEXP errmsg = eval_here(Rf_lang4(prop_validate, property, value_arg, object_arg));
  if (errmsg != R_NilValue) {
    PROTECT(errmsg);
    signal_prop_error(CHAR(STRING_ELT(errmsg, 0)), object, name);
  }
  UNPROTECT(n_protected);
}

static inline
void obj_validate(SEXP object) {
  static SEXP validate = NULL;
  if (validate == NULL)
    validate = ns_get("validate");

  int n_protected = 0;
  // Wrap the call or symbol in quote(), so it doesn't evaluate in Rf_eval().
  object = protect_quote_if_needed(object, &n_protected);
  eval_here(Rf_lang4(
      validate, object,
      /* recursive = */ R_TRUE,
      /* properties = */ R_FALSE));
  UNPROTECT(n_protected);
}

enum property_field {
  PROPERTY_NAME = 0,
  PROPERTY_CLASS = 1,
  PROPERTY_GETTER = 2,
  PROPERTY_SETTER = 3,
  PROPERTY_VALIDATOR = 4,
  PROPERTY_DEFAULT = 5
};

static inline
SEXP property_get_field(SEXP property, enum property_field field) {
  return property == R_NilValue ? R_NilValue : VECTOR_ELT(property, field);
}

SEXP prop_(SEXP object, SEXP name) {
  check_is_S7(object);

  SEXP name_rchar = STRING_ELT(name, 0);
  SEXP name_sym = Rf_installTrChar(name_rchar);

  SEXP S7_class = get_S7_class(object);
  SEXP properties = Rf_getAttrib(S7_class, sym_properties);

  // try getter() if appropriate
  SEXP property = extract_name(properties, name_rchar);
  SEXP getter = property_get_field(property, PROPERTY_GETTER);
  if (TYPEOF(getter) == CLOSXP &&
      find_guard(object, sym_u_getting_prop, name_sym) != SAME_PROPERTY) {

    SEXP value = PROTECT(
        do_getter_call(getter, S7_class, name, object, name_sym));
    UNPROTECT(1); // value
    return value;
  }

  // try to resolve property from the object attributes
  SEXP value = prop_get_storage(object, prop_storage_sym(name_sym));

  // This is commented out because we currently have no way to distinguish between
  // a prop with a value of NULL, and a prop value that is unset/missing.
  // // fall back to fetching the default property value from the object class
  // if (value == R_NilValue)
  //   value = property_get_field(property, PROPERTY_DEFAULT);

  // validate that we're accessing a valid property
  if (property != R_NilValue)
    return value;

  if (S7_class == R_NilValue &&
      is_s7_class(object) && (
          name_sym == sym_name  ||
          name_sym == sym_parent  ||
          name_sym == sym_package  ||
          name_sym == sym_properties  ||
          name_sym == sym_abstract  ||
          name_sym == sym_constructor  ||
          name_sym == sym_validator))
      return value;

  // R's tracing initializer reads the data slot of registered S7 functions.
  // Declared properties above take precedence over this implicit S4 slot.
  if (name_sym == Rf_install(".Data") &&
      (Rf_isS4(object) || Rf_inherits(object, "S7_generic") ||
       Rf_inherits(object, "S7_method")))
    return R_do_slot(object, name_sym);

  signal_prop_error_unknown(object, name);
  return R_NilValue; // unreachable, for compiler
}


static __attribute__((noreturn))
void signal_setter_error(SEXP value, SEXP object, SEXP name) {
  static SEXP signal_setter_error = NULL;
  if (signal_setter_error == NULL)
    signal_setter_error = ns_get("signal_setter_error");

  int n_protected = 0;
  // Quote so they don't evaluate in Rf_eval(): `value` is the setter's
  // (non-S7) return value, `object` the instance passed to the setter.
  value = protect_quote_if_needed(value, &n_protected);
  object = protect_quote_if_needed(object, &n_protected);
  eval_here(Rf_lang4(signal_setter_error, value, object, name));
  UNPROTECT(n_protected);
  Rf_error("Internal error: signal_setter_error() returned");
}

SEXP prop_set_(SEXP object, SEXP name, SEXP check_sexp, SEXP value) {

  check_is_S7(object);

  SEXP name_rchar = STRING_ELT(name, 0);
  SEXP name_sym = Rf_installTrChar(name_rchar);

  Rboolean check = Rf_asLogical(check_sexp);
  Rboolean should_validate_obj = check;
  Rboolean should_validate_prop = check;

  SEXP S7_class = get_S7_class(object);
  SEXP properties = Rf_getAttrib(S7_class, sym_properties);
  SEXP property = extract_name(properties, name_rchar);

  if (property == R_NilValue)
    signal_prop_error_unknown(object, name);

  SEXP setter = property_get_field(property, PROPERTY_SETTER);
  SEXP getter = property_get_field(property, PROPERTY_GETTER);

  if (getter != R_NilValue && setter == R_NilValue)
    signal_prop_error("Can't set read-only property.", object, name);

  int n_protected = 0;
  // maybe use R_shallow_duplicate_attr() here instead
  // once it becomes API or S7 becomes part of R
  object = PROTECT(Rf_shallow_duplicate(object));
  n_protected++;

  enum guard_match setting = find_guard(object, sym_u_setting_prop, name_sym);
  if (setting != NO_GUARD)
    should_validate_obj = FALSE; // the outermost setter validates the object
  if (TYPEOF(setter) == CLOSXP && setting != SAME_PROPERTY) {
    // use setter()
    SEXP self = object;
    object = PROTECT(do_setter_call(setter, S7_class, name, object, name_sym, value));
    n_protected++;
    if (!is_s7_object(object))
      signal_setter_error(object, self, name);
  } else {
    // don't use setter()
    if (should_validate_prop)
      prop_validate(property, value, object, name);
    object = PROTECT(prop_set_storage(object, prop_storage_sym(name_sym), value));
    n_protected++;
  }

  if (should_validate_obj)
    obj_validate(object);

  UNPROTECT(n_protected);
  return object;
}
