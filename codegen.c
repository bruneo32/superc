#include "superc.h"

static FILE  *output_file;
static Obj   *current_fn;
static Node  *current_loop;
static Label *current_label;
static ListLLVM *current_fn_all_labels;

static LLVM *gen_expr(Node *node);
static LLVM *gen_fnum(Type *ty, flt_number val);
static LLVM *gen_inum(Type *ty, int64_t val);
static LLVM *gen_num(Type *ty, Node *node);
static LLVM *gen_cast(Type *from, Type *to, LLVM *ref);
static LLVM *gen_add(Type *ty, LLVM *lhs, LLVM *rhs);
static LLVM *gen_sub(Type *ty, LLVM *lhs, LLVM *rhs);
static LLVM *gen_mul(Type *ty, LLVM *lhs, LLVM *rhs);
static LLVM *gen_div(Type *ty, LLVM *lhs, LLVM *rhs);
static LLVM *gen_icmp(LLCmpOp op, LLVM *lhs, LLVM *rhs);
static LLVM *gen_fcmp(LLCmpOp op, LLVM *lhs, LLVM *rhs);
static LLVM *gen_alloca(Type *ty, LLVM *size);
static LLVM *gen_store(Type *ty, LLVM *src, LLVM *dst);
static void  gen_stmt(Node *node, bool is_root_block);

static count_t emit_llvm(LLVM *llvm);

Label *fn_label_ret = NULL;

static bool _is_reachable_code;
static count_t ssa_id;
#define new_ssa ssa_id++

#define advance_emit(llvm_) ({ _emit_cur = _emit_cur->next = (llvm_); _emit_cur; })
static LLVM *_emit_cur;

/* Structs and union tracking */
static HashMap mp_unions_structs = {0};

void store_union_struct_decl(Type *ty) {
  assert(ty->tagname);
  if (!hashmap_get2(&mp_unions_structs, ty->tagname->loc, ty->tagname->len))
    hashmap_put2(&mp_unions_structs, ty->tagname->loc, ty->tagname->len, ty);
}

static Member *bitfield_first(Type *owner, Member *target) {
  Member *first = target;
  for (Member *m = owner->members; m != target; m = m->next) {
    if (!m->is_bitfield || !m->bit_width || m->offset != target->offset)
      first = target;
    else if (first == target)
      first = m;
  }
  return first;
}

static Member *bitfield_last(Member *first) {
  while (first->next && first->next->is_bitfield && first->next->bit_width &&
         first->next->offset == first->offset)
    first = first->next;
  return first;
}

static uint64_t bitfield_storage_bytes(Type *owner, Member *mem) {
  if (owner->kind == TY_UNION) {
    uint64_t n = mem->ty->size;
    return n <= 1 ? 1 : n <= 2 ? 2 : n <= 4 ? 4 : 8;
  }

  Member *first = bitfield_first(owner, mem);
  Member *last = bitfield_last(first);
  uint64_t bits = 0;
  for (Member *m = first;; m = m->next) {
    uint64_t end = m->bit_offset - first->bit_offset + m->bit_width;
    if (end > bits)
      bits = end;
    if (m == last)
      break;
  }

  uint64_t bytes = (bits + 7) / 8;
  return bytes <= 1 ? 1 :
         bytes <= 2 ? 2 :
         bytes <= 4 ? 4 :
         bytes <= 8 ? 8 :
         bytes;
}

inline static uint64_t llvm_member_size(Type *owner, Member *mem) {
  return mem->is_bitfield ? bitfield_storage_bytes(owner, mem) : mem->ty->size;
}

static Type *member_storage_type(Type *owner, Member *mem) {
  if (!mem->is_bitfield)
    return mem->ty;

  uint64_t n = bitfield_storage_bytes(owner, mem);
  assert(n <= 8); // bit-field storage wider than 64 bits is unsupported

  Type *ty = copy_type(n == 1 ? ty_char :
                       n == 2 ? ty_short :
                       n == 4 ? ty_int :
                      ty_long);
  ty->is_unsigned = true;
  ty->align = 1;
  return ty;
}

inline static uint64_t align_member_offset(uint64_t offset, int align) {
  return align > 1 ? (offset + align - 1) / align * align : offset;
}

static int llvm_member_alignment(Type *owner, Member *mem) {
  if (owner->is_packed)
    return 1;
  if (!mem->is_bitfield)
    return mem->ty->align;

  uint64_t n = bitfield_storage_bytes(owner, mem);
  switch (n) {
    case 1:
      return ty_char->align;
    case 2:
      return ty_short->align;
    case 4:
      return ty_int->align;
    case 8:
      return ty_long->align;
    default:
      return 1;
  }
}

inline static uint64_t llvm_member_base(Type *owner, Member *mem, uint64_t offset) {
  if (mem->pad > 0)
    offset += mem->pad;
  return align_member_offset(offset, llvm_member_alignment(owner, mem));
}

static int64_t llvm_member_offset(Type *owner, Member *target) {
  if (owner->kind == TY_UNION)
    return target->offset;

  uint64_t offset = 0;
  for (Member *mem = owner->members; mem;) {
    if (mem->is_bitfield && !mem->bit_width) {
      mem = mem->next;
      continue;
    }

    offset = llvm_member_base(owner, mem, offset);

    if (!mem->is_bitfield) {
      if (mem == target)
        return offset;
      offset += mem->ty->size;
      mem = mem->next;
      continue;
    }

    Member *last = bitfield_last(mem);
    for (Member *m = mem; m != last->next; m = m->next)
      if (m == target)
        return offset;

    offset += llvm_member_size(owner, mem);
    mem = last->next;
  }

  assert(0); // member not found in containing struct
  return 0;
}

static int bitfield_bit_offset(Type *owner, Member *mem) {
  if (owner->kind == TY_UNION)
    return mem->bit_offset;

  int offset = mem->bit_offset - bitfield_first(owner, mem)->bit_offset;
  assert(offset >= 0); // invalid bit-field offset
  assert((uint64_t)offset + mem->bit_width <=
         bitfield_storage_bytes(owner, mem) * 8);
  return offset;
}

inline static uint64_t bitfield_mask(Member *mem) {
  return (mem->bit_width >= 64)
          ? UINT64_MAX
          : (UINT64_C(1) << mem->bit_width) - 1;
}

// Round up `n` to the nearest multiple of `align`. For instance,
// align_to(5, 8) returns 8 and align_to(11, 8) returns 16.
int align_to(int n, int align) {
  return (n + align - 1) / align * align;
}

int align_down(int n, int align) {
  return align_to(n - align + 1, align);
}

LLVM *llvm_align_to(LLVM *n, LLVM *align) {
  n = gen_add(n->ty, n, align);
  n = gen_sub(n->ty, n, gen_inum(n->ty, 1));
  n = gen_div(n->ty, n, align);
  return gen_mul(n->ty, n, align);
}

uint64_t wrap_bits(Type *ty, uint64_t v) {
  uint64_t w;
  switch (ty->kind) {
    case TY_BOOL:
    case TY_CHAR:
      w = 8;
      break;
    case TY_SHORT:
      w = 16;
      break;
    case TY_INT:
      w = 32;
      break;
    case TY_LONG:
      return v;
    default:
      assert(0); // Not integer
  }

  uint64_t mask = ((uint64_t)1 << w) - 1;
  uint64_t u = v & mask;
  // sign-extend if signed
  if (!ty->is_unsigned && (u >> (w - 1)) & 1)
    u |= ~mask;
  return u;
}

static bool is_llvm_ident_ok(const char *name) {
  if (!name[0])
    return false;
  for (int i = 0; name[i]; i++) {
    const uint8_t c  = name[i];
    const uint8_t cl = c | 32;
    const bool is_letter = cl >= 'a' && cl <= 'z';
    const bool is_punct  = c == '-' || c == '$' || c == '.' || c == '_';
    const bool is_digit  = c >= '0' && c <= '9';

    if (is_letter || is_punct)
      continue;
    if (is_digit && i != 0)
      continue;
    return false;
  }
  return true;
}

const char *get_symbol(Obj *var) {
  const char *sym = (var->symbol) ? var->symbol : var->name;

  if (is_llvm_ident_ok(sym))
    return sym;

  /* If symbol is invalid, use LLVM escape quote
   * Example:
   * - Invalid: @π = dso_local global i32 3, align 4
   * - Valid:   @"\CF\80" = dso_local global i32 3, align 4
   */
  StringBuilder sb;
  sb_init(&sb);
  sb_append(&sb, "\"");
  for (const uint8_t *p = (const uint8_t *)sym; *p; p++) {
    uint8_t c = *p;
    if (c >= ' ' && c < 127 && c != '"' && c != '\\')
      sb_appendf(&sb, "%c", c);
    else
      sb_appendf(&sb, "\\%02X", c);
  }
  sb_append(&sb, "\"");

  const char *res = strndup(sb.buf, sb.len);
  sb_free(&sb);
  return res;
}

static inline bool ty_is_pointer(Type *ty) {
  return ty->kind == TY_PTR || ty->kind == TY_ARRAY || ty->kind == TY_VLA;
}

enum { I1, I8, I16, I32, I64, U8, U16, U32, U64, F32, F64, F80 };
#define USIZE U64

static int getTypeId(Type *ty) {
  switch (ty->kind) {
  case TY_BOOL:
    return I1;
  case TY_CHAR:
    return ty->is_unsigned ? U8 : I8;
  case TY_SHORT:
    return ty->is_unsigned ? U16 : I16;
  case TY_INT:
    return ty->is_unsigned ? U32 : I32;
  case TY_LONG:
    return ty->is_unsigned ? U64 : I64;
  case TY_FLOAT:
    return F32;
  case TY_DOUBLE:
    return F64;
  case TY_LDOUBLE:
    return F80;
  }
  return USIZE;
}

static inline bool is_float_tid(int tid) {
  return tid == F32 || tid == F64 || tid == F80;
}

static const char *llvm_type_for_size(uint64_t bytes, bool is_flo) {
  if (bytes <= 1)      return "i8";
  else if (bytes <= 2) return "i16";
  else if (bytes <= 4) return !is_flo ? "i32" : "float";
  else if (bytes <= 8) return !is_flo ? "i64" : "double";
  else return format("[%ld x i8]", bytes);
}

static const char *llvmty_usize;

/* Scale a positive value by an exact power of two without depending on
 * the host long-double representation or on libm's frexpl/ldexpl ABI. */
static long double scale_pow2(long double value, int exponent) {
  while (exponent > 0) {
    value *= 2.0L;
    exponent--;
  }
  while (exponent < 0) {
    value *= 0.5L;
    exponent++;
  }
  return value;
}

/**
 * Round a non-negative value below 2^64 to uint64_t.
 * Returns true when rounding carries into bit 64.
 */
static bool round_to_u64(long double value, uint64_t *result) {
  long double two64 = 1.0L;
  for (int i = 0; i < 64; i++)
    two64 *= 2.0L;

  if (value >= two64)
    return true;

  uint64_t integer = (uint64_t)value;
  long double fraction = value - (long double)integer;
  if (fraction > 0.5L || (fraction == 0.5L && (integer & 1))) {
    if (integer == UINT64_MAX)
      return true;
    integer++;
  }

  *result = integer;
  return false;
}

/* Convert the host floating-point value to LLVM x86_fp80 literal format */
static const char *get_x86_fp80_lit(flt_number value) {
  bool negative = signbit(value);
  long double x = negative ? -value : value;
  uint16_t sign_exp = negative ? 0x8000 : 0;
  uint64_t significand = 0;

  if (x != x) {
    // NaN
    sign_exp |= 0x7fff;
    significand = 0xC000000000000000;
  } else if (x != 0.0L && x + x == x) {
    // Infinity
    sign_exp |= 0x7fff;
    significand = 0x8000000000000000;
  } else if (x != 0.0L) {
    // Normalize x to [0.5, 1.0) * 2^exponent
    int exponent = 0;
    while (x >= 1.0L) {
      x *= 0.5L;
      exponent++;
    }
    while (x < 0.5L) {
      x *= 2.0L;
      exponent--;
    }

    if (exponent >= -16381) {
      // Normal binary80: exponent field = exponent + bias - 1
      int exp_field = exponent + 16382;
      long double scaled = scale_pow2(x, 64);
      bool carry = round_to_u64(scaled, &significand);
      if (carry) {
        significand = 0x8000000000000000;
        exp_field++;
      }

      if (exp_field >= 0x7fff) {
        sign_exp |= 0x7fff;
        significand = 0x8000000000000000;
      } else {
        sign_exp |= (uint16_t)exp_field;
      }
    } else {
      // Subnormal binary80 values have an exponent field of zero
      // and are scaled in units of 2^-16445.
      // Rounding may produce the min normal
      long double scaled = scale_pow2(x, exponent + 16445);
      round_to_u64(scaled, &significand);
      if (significand >= UINT64_C(0x8000000000000000))
        sign_exp |= 1;
    }
  }

  unsigned char bytes[10];
  bytes[0] = (unsigned char)(sign_exp >> 8);
  bytes[1] = (unsigned char)sign_exp;
  for (char i = 0; i < 8; i++)
    bytes[i + 2] = (unsigned char)(significand >> (56 - 8 * i));

  StringBuilder sb;
  sb_init(&sb);
  sb_append(&sb, "0xK");
  for (int i = 0; i < 10; i++)
    sb_appendf(&sb, "%02X", bytes[i]);

  const char *result = strndup(sb.buf, sb.len);
  sb_free(&sb);
  return result;
}

static const char *get_float_lit(TypeKind kind, flt_number fval) {
  switch (kind) {
    case TY_FLOAT:
    case TY_DOUBLE: {
      union {
        double f64;
        uint64_t bits;
      } f = { .f64 = ((kind == TY_FLOAT) ? (float)fval : (double)fval) };
      return format("0x%016lX", f.bits);
    }
    case TY_LDOUBLE:
      return get_x86_fp80_lit(fval);
  }
  unreachable();
}

static const char *get_symvar(LLVM *llvm) {
  switch (llvm->kind) {
  case LL_NUM:
    // NOTE: Maybe use "true" instead of "1" for i1 type
    return format("%ld", llvm->val);
  case LL_NUMF:
    return get_float_lit(llvm->ty->kind, llvm->fval);
  case LL_VAR:
    assert(llvm->var);
    Obj *var = llvm->var;
    if (var->is_local)
      return format("%%%ld", var->llvm->ssa);
    else
      return format("@%s", get_symbol(var));
  case LL_BLKADDR:
    return format("blockaddress(@%s, %%%ld)", get_symbol(llvm->var), llvm->label->ssa);
  default:
    return format("%%%ld", llvm->ssa);
  }
}

static inline bool is_numlit_ll(LLVM *ll) {
  switch (ll->kind) {
  /* List of instructions that don't emit an SSA */
  case LL_NUM:
  case LL_NUMF:
    return true;
  default:
    return false;
  }
}

static inline bool is_assignable_ll(LLVM *ll) {
  switch (ll->kind) {
  /* List of instructions that don't emit an SSA */
  case LL_JMP:
  case LL_BR:
  case LL_IND_BR:
  case LL_STORE:
  case LL_STORE_PARAM:
    return false;
  case LL_LABEL:
    return ll->label->is_live;
  case LL_FUNCALL:
    return !ll->sret && ll->ty->kind != TY_VOID;
  default:
    return true;
  }
}

static inline bool is_block_terminator_ll(LLVM *ll) {
  switch (ll->kind) {
  /* List of instructions LLVM block terminators */
  case LL_JMP:
  case LL_BR:
  case LL_IND_BR:
    return true;
  default:
    return false;
  }
}

static bool is_noundef(Type *ty) {
  switch (ty->kind) {
    case TY_BOOL:
    case TY_CHAR:
    case TY_SHORT:
    case TY_INT:
    case TY_LONG:
    case TY_FLOAT:
    case TY_DOUBLE:
    case TY_LDOUBLE:
      return true;
    case TY_PTR:
      /* TODO: Check if has __attribute__((nonnull)) to return true */
      return true;
    default:
      return false;
  }
}

static LLVM *gen_jmp(Label *label) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_JMP;
  llvm->label = label;
  label->is_live = true;

  // The code will only be reachable at a label
  _is_reachable_code = false;
  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_label(Label *label) {
  if (!label->is_live)
    return NULL;

  /* Recover reachability */
  _is_reachable_code = true;

  // Insert explicit jmp if the previous block wasn't terminated
  if (_emit_cur && !is_block_terminator_ll(_emit_cur)) {
    gen_jmp(label);
    // gen_jmp disables reachability
    _is_reachable_code = true;
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_LABEL;
  llvm->label = label;

  current_label = label;
  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_ind_br(LLVM *addr, ListLLVM *labels) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_IND_BR;
  llvm->dst = addr;
  llvm->args = labels;

  // The code will only be reachable at a label
  _is_reachable_code = false;
  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_branch(LLVM *cond, Label *then, Label *els) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_BR;
  llvm->src = cond;
  llvm->label = then;
  llvm->label2 = els;

  if (then)
    then->is_live = true;
  if (els)
    els->is_live = true;

  // The code will only be reachable at a label
  _is_reachable_code = false;
  advance_emit(llvm);
  return llvm;
}

static Obj *make_ssa_var(count_t ssa, Type *ty) {
  Obj *var = calloc(1, sizeof(Obj));
  var->ty = ty;
  var->is_local = true;
  var->llvm = calloc(1, sizeof(LLVM));
  var->llvm->kind = LL_VAR;
  var->llvm->ssa = ssa;
  var->llvm->ty = ty;
  return var;
}

static LLVM *gen_addr_var(Type *ty, Obj *var) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_VAR;
  llvm->ty   = ty;
  llvm->var  = var;
  return llvm;
}

static LLVM *gen_blockaddress(Type *ty, Label *label, Obj *fn) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm  = calloc(1, sizeof(LLVM));
  llvm->kind  = LL_BLKADDR;
  llvm->ty    = ty;
  llvm->var   = fn;
  llvm->label = label;

  return llvm;
}

static LLVM *gen_addr(Node *node) {
  switch (node->kind) {
  case ND_CAST:
  case ND_DEREF:
    return gen_expr(node->lhs);
  case ND_ADDR:
  case ND_FUNCALL:
    return gen_addr(node->lhs);
  case ND_COMMA:
    gen_expr(node->lhs); // discard value, keep side effects
    return gen_addr(node->rhs);
  case ND_VAR:
  case ND_VLA_PTR:
    return gen_addr_var(node->ty, node->var);
  case ND_MEMBER: {
    Type *mem_ty = member_storage_type(node->lhs->ty, node->member);
    int64_t offset = llvm_member_offset(node->lhs->ty, node->member);
    LLVM *base = gen_cast(pointer_to(node->lhs->ty), ty_ssize, gen_addr(node->lhs));
    LLVM *m_offset = gen_inum(ty_ssize, offset);
    LLVM *m_addr = gen_add(ty_ssize, base, m_offset);
    return gen_cast(ty_ssize, pointer_to(mem_ty), m_addr);
  }
  case ND_LABEL_VAL:
    return gen_blockaddress(node->ty, node->label, node->var);
  case ND_ASSIGN:
    //(x = y) yields an lvalue for x.
    gen_expr(node);
    return gen_addr(node->lhs);
  case ND_COND: {
    // (cond ? a : b) is an rvalue so spill it
    // to a temp so we can take its address
    LLVM *val = gen_expr(node);
    LLVM *ptr = gen_alloca(node->ty, gen_inum(ty_usize, 1));
    gen_store(node->ty, val, ptr);
    return ptr;
  }
  default:
    unreachable();
  }
}

static LLVM *gen_inum(Type *ty, int64_t val) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_NUM;
  llvm->ty = ty;
  llvm->val  = wrap_bits(ty, val);
  return llvm;
};

static LLVM *gen_fnum(Type *ty, flt_number val) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_NUMF;
  llvm->ty = ty;
  llvm->fval = val;
  return llvm;
}

static LLVM *gen_num(Type *ty, Node *node) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;
  if (is_flonum(ty))
    return gen_fnum(ty, eval_double(node));
  return gen_inum(ty, eval2(node, NULL));
}

static LLVM *gen_alloca(Type *ty, LLVM *size) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_ALLOCA;
  llvm->lhs = gen_cast(size->ty, ty_usize, size);

  // 'alloca' itself returns a pointer to the allocated type
  llvm->ty = pointer_to(ty);

  advance_emit(llvm);
  return llvm;
}

static LLVM *builtin_alloca(LLVM *size) {
  Type *ty = copy_type(ty_char);
  ty->align = 16;
  size = llvm_align_to(size, gen_inum(size->ty, ty->align));
  return gen_alloca(ty, size);
}

static LLVM *gen_load(Type *ty, LLVM *src) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  assert(src);

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_LOAD;
  llvm->ty = ty;
  llvm->src = src;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_store(Type *ty, LLVM *src, LLVM *dst) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_STORE;
  llvm->ty = ty;
  llvm->src = src;
  llvm->dst = dst;

  advance_emit(llvm);
  return src;
}

static LLVM *gen_store_param(count_t ssa, Type *ty, Obj *param, LLVM *dst) {
  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_STORE_PARAM;
  llvm->ty = ty;
  llvm->var = param;
  llvm->dst = dst;
  llvm->ssa = ssa;

  advance_emit(llvm);
  return llvm;
}

static const char *llcmp_op_table[] = {
  // Integer
  "eq", "ne",
  "ugt", "uge", "ult", "ule",
  "sgt", "sge", "slt", "sle",
  // Floating-point
  "false",
  "oeq", "ogt", "oge", "olt", "ole", "one", "ord",
  "ueq", "ugt", "uge", "ult", "ule", "une", "uno",
  "true",
};

static LLKind cast_table[][12] = {
// i1     i8       i16      i32      i64      u8       u16      u32      u64      f32      f64      f80
{LL_NOOP, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_UI_F, LL_UI_F, LL_UI_F}, // i1
{LL_ICMP, LL_NOOP, LL_SEXT, LL_SEXT, LL_SEXT, LL_NOOP, LL_SEXT, LL_SEXT, LL_SEXT, LL_SI_F, LL_SI_F, LL_SI_F}, // i8
{LL_ICMP, LL_TRUN, LL_NOOP, LL_SEXT, LL_SEXT, LL_TRUN, LL_NOOP, LL_SEXT, LL_SEXT, LL_SI_F, LL_SI_F, LL_SI_F}, // i16
{LL_ICMP, LL_TRUN, LL_TRUN, LL_NOOP, LL_SEXT, LL_TRUN, LL_TRUN, LL_NOOP, LL_SEXT, LL_SI_F, LL_SI_F, LL_SI_F}, // i32
{LL_ICMP, LL_TRUN, LL_TRUN, LL_TRUN, LL_NOOP, LL_TRUN, LL_TRUN, LL_TRUN, LL_NOOP, LL_SI_F, LL_SI_F, LL_SI_F}, // i64
{LL_ICMP, LL_NOOP, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_NOOP, LL_ZEXT, LL_ZEXT, LL_ZEXT, LL_UI_F, LL_UI_F, LL_UI_F}, // u8
{LL_ICMP, LL_TRUN, LL_NOOP, LL_ZEXT, LL_ZEXT, LL_TRUN, LL_NOOP, LL_ZEXT, LL_ZEXT, LL_UI_F, LL_UI_F, LL_UI_F}, // u16
{LL_ICMP, LL_TRUN, LL_TRUN, LL_NOOP, LL_ZEXT, LL_TRUN, LL_TRUN, LL_NOOP, LL_ZEXT, LL_UI_F, LL_UI_F, LL_UI_F}, // u32
{LL_ICMP, LL_TRUN, LL_TRUN, LL_TRUN, LL_NOOP, LL_TRUN, LL_TRUN, LL_TRUN, LL_NOOP, LL_UI_F, LL_UI_F, LL_UI_F}, // u64
{LL_FCMP, LL_F_SI, LL_F_SI, LL_F_SI, LL_F_SI, LL_F_UI, LL_F_UI, LL_F_UI, LL_F_UI, LL_NOOP, LL_FEXT, LL_FEXT}, // f32
{LL_FCMP, LL_F_SI, LL_F_SI, LL_F_SI, LL_F_SI, LL_F_UI, LL_F_UI, LL_F_UI, LL_F_UI, LL_FTRN, LL_NOOP, LL_FEXT}, // f64
{LL_FCMP, LL_F_SI, LL_F_SI, LL_F_SI, LL_F_SI, LL_F_UI, LL_F_UI, LL_F_UI, LL_F_UI, LL_FTRN, LL_FTRN, LL_NOOP}, // f80
};

static LLVM *gen_cast(Type *from, Type *to, LLVM *ref) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (to->kind == TY_VOID || same_type(from, to))
    return ref;

  /* A function designator is converted to a pointer to that function.
   * It is not inttoptr/bitcast. */
  if (from->kind == TY_FUNC && to->kind == TY_PTR &&
      to->base->kind == TY_FUNC) {
    ref->ty = to;
    return ref;
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));

  bool from_is_ptr = ty_is_pointer(from);
  bool to_is_ptr   = ty_is_pointer(to);

  if (from_is_ptr && to_is_ptr) {
    // cast ptr to ptr
    llvm->kind = LL_BITCAST;
  } else if (from_is_ptr || to_is_ptr) {
    // cast int->ptr or ptr->int
    llvm->kind = (from_is_ptr) ? LL_PTR2INT : LL_INT2PTR;
  } else {
    // Use table lookup
    switch (from->kind) {
    case TY_BOOL:
    case TY_CHAR:
    case TY_SHORT:
    case TY_INT:
    case TY_LONG:
    case TY_FLOAT:
    case TY_DOUBLE:
    case TY_LDOUBLE:
      // Do not do "%9 = sext i32 1 to i64", just return "i64 1"
      if (ref->kind == LL_NUM && is_integer(to) && to->kind > from->kind)
        return gen_inum(to, ref->val);
      else if (ref->kind == LL_NUMF && is_flonum(to) && to->kind > from->kind)
        return gen_fnum(to, ref->fval);

      // Use table lookup for now
      int t1 = getTypeId(from);
      int t2 = getTypeId(to);
      llvm->kind = cast_table[t1][t2];
      if (llvm->kind == LL_ICMP) {
        free(llvm);
        return gen_icmp(LLICMP_NE, ref, gen_inum(from, 0));
      }
      if (llvm->kind == LL_FCMP) {
        free(llvm);
        return gen_fcmp(LLFCMP_UNE, ref, gen_fnum(from, 0.0));
      }
      break;
    default:
      unreachable();
    }
  }

  if (llvm->kind == LL_NOOP) {
    free(llvm);
    ref->ty = to;
    return ref;
  }

  llvm->ty = to;
  llvm->src = ref;

  // Reuse func_ty as a "dst_ty"
  // for some extra cases
  llvm->func_ty = from;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_icmp(LLCmpOp op, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_ICMP;
  llvm->cmp_op = op;
  llvm->lhs = lhs;
  llvm->rhs = gen_cast(rhs->ty, lhs->ty, rhs);
  llvm->ty = ty_bool; // icmp returns i1

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_fcmp(LLCmpOp op, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_FCMP;
  llvm->cmp_op = op;
  llvm->lhs = lhs;
  llvm->rhs = gen_cast(rhs->ty, lhs->ty, rhs);
  llvm->ty = ty_bool; // fcmp returns i1

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_phi_node(Type *ty, LLVM *lhs, Label *lfrom, LLVM *rhs, Label *rfrom) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_PHI;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;
  llvm->label = lfrom;
  llvm->label2 = rfrom;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_switch(LLVM *cond, Label *ldefault, ListLLVM *cases) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_SWITCH;
  llvm->lhs = cond;
  llvm->label = ldefault;
  llvm->args = cases;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_add(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
      if (lhs->kind == LL_NUMF)
        return gen_fnum(ty, lhs->fval + rhs->fval);
      return gen_inum(ty, lhs->val + rhs->val);
    }
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = is_flonum(ty) ? LL_FADD : LL_ADD;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_sub(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
      if (lhs->kind == LL_NUMF)
        return gen_fnum(ty, lhs->fval - rhs->fval);
      return gen_inum(ty, lhs->val - rhs->val);
    }
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = is_flonum(ty) ? LL_FSUB : LL_SUB;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_mul(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
      if (lhs->kind == LL_NUMF)
        return gen_fnum(ty, lhs->fval * rhs->fval);
      return gen_inum(ty, lhs->val * rhs->val);
    }
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = is_flonum(ty) ? LL_FMUL : LL_MUL;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_div(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
      if (lhs->kind == LL_NUMF)
        return gen_fnum(ty, lhs->fval / rhs->fval);
      return gen_inum(ty, lhs->val / rhs->val);
    }
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = is_flonum(ty) ? LL_FDIV : LL_DIV;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_mod(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (lhs->kind == LL_NUM && rhs->kind == LL_NUM)
      return gen_inum(ty, lhs->val % rhs->val);
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_REM;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_neg(Type *ty, LLVM *src) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (is_numlit_ll(src)) {
      if (src->kind == LL_NUMF)
        return gen_fnum(ty, -src->fval);
      return gen_inum(ty, -src->val);
    }
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = is_flonum(ty) ? LL_FNEG : LL_NEG;
  llvm->ty = ty;
  llvm->src = src;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_bitand(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (lhs->kind == LL_NUM && rhs->kind == LL_NUM)
      return gen_inum(ty, lhs->val & rhs->val);
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_BITAND;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_bitor(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (lhs->kind == LL_NUM && rhs->kind == LL_NUM)
      return gen_inum(ty, lhs->val | rhs->val);
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_BITOR;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_bitxor(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (lhs->kind == LL_NUM && rhs->kind == LL_NUM)
      return gen_inum(ty, lhs->val ^ rhs->val);
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_BITXOR;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_shl(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (lhs->kind == LL_NUM && rhs->kind == LL_NUM)
      return gen_inum(ty, lhs->val << rhs->val);
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_SHL;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_shr(Type *ty, LLVM *lhs, LLVM *rhs) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  if (opt_constant_folding) {
    if (lhs->kind == LL_NUM && rhs->kind == LL_NUM) {
      if (ty->is_unsigned && ty->size == 8)
        return gen_inum(ty, (uint64_t)lhs->val >> rhs->val);
      return gen_inum(ty, lhs->val >> rhs->val);
    }
  }

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = (ty->is_unsigned) ? LL_LSHR : LL_ASHR;
  llvm->ty = ty;
  llvm->lhs = lhs;
  llvm->rhs = rhs;

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_bitfield_value(Type *owner, Member *mem, Type *storage_ty, LLVM *raw) {
  int offset = bitfield_bit_offset(owner, mem);
  if (offset)
    raw = gen_shr(storage_ty, raw, gen_inum(storage_ty, offset));
  raw = gen_bitand(storage_ty, raw, gen_inum(storage_ty, bitfield_mask(mem)));

  if (mem->ty->is_unsigned)
    return gen_cast(storage_ty, mem->ty, raw);

  Type *signed_ty = copy_type(storage_ty);
  signed_ty->is_unsigned = false;
  raw = gen_cast(storage_ty, signed_ty, raw);

  int shift = storage_ty->size * 8 - mem->bit_width;
  if (shift) {
    LLVM *n = gen_inum(signed_ty, shift);
    raw = gen_shr(signed_ty, gen_shl(signed_ty, raw, n), n);
  }

  return gen_cast(signed_ty, mem->ty, raw);
}

static LLVM *gen_bitfield_load(Node *node) {
  Member *mem = node->member;
  Type *owner = node->lhs->ty;
  Type *storage_ty = member_storage_type(owner, mem);
  return gen_bitfield_value(owner, mem, storage_ty,
                            gen_load(storage_ty, gen_addr(node)));
}

static LLVM *gen_bitfield_store(Node *node) {
  Member *mem = node->lhs->member;
  Type *owner = node->lhs->lhs->ty;
  Type *storage_ty = member_storage_type(owner, mem);

  int offset = bitfield_bit_offset(owner, mem);
  uint64_t mask = bitfield_mask(mem);
  uint64_t field_mask = mask << offset;

  LLVM *ptr = gen_addr(node->lhs);
  LLVM *value = gen_cast(node->rhs->ty, node->ty, gen_expr(node->rhs));
  LLVM *old = gen_load(storage_ty, ptr);

  old = gen_bitand(storage_ty, old, gen_inum(storage_ty, (int64_t)~field_mask));
  value = gen_cast(node->ty, storage_ty, value);
  value = gen_bitand(storage_ty, value, gen_inum(storage_ty, (int64_t)mask));
  if (offset)
    value = gen_shl(storage_ty, value, gen_inum(storage_ty, offset));

  LLVM *result = gen_bitor(storage_ty, old, value);
  gen_store(storage_ty, result, ptr);
  return gen_bitfield_value(owner, mem, storage_ty, result);
}

static LLVM *gen_funcall(Node *fn, ListLLVM *args) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  LLVM *llvm = calloc(1, sizeof(LLVM));
  llvm->kind = LL_FUNCALL;
  llvm->func_ty = fn->func_ty;
  llvm->ty = fn->ty;
  llvm->args = args;
  llvm->lhs = gen_expr(fn->lhs);

  advance_emit(llvm);
  return llvm;
}

static LLVM *gen_expr(Node *node) {
  /* Don't emit if unreachable */
  if (!_is_reachable_code)
    return NULL;

  switch (node->kind) {
    case ND_NULL_EXPR:
      return NULL;
    case ND_COMMA:
      gen_expr(node->lhs);
      return gen_expr(node->rhs);
    case ND_STMT_EXPR:
      LLVM *ret = _emit_cur;
      for (Node *n = node->body; n; n = n->next) {
        if (n->kind == ND_EXPR_STMT) {
          ret = gen_expr(n->lhs);
          continue;
        }
        gen_stmt(n, false);
        ret = _emit_cur;
      }
      return ret;
    case ND_NUM:
      return gen_num(node->ty, node);
    case ND_ADDR:
    case ND_LABEL_VAL:
      return gen_addr(node);
    case ND_CAST:
      return gen_cast(node->lhs->ty, node->ty, gen_expr(node->lhs));
    case ND_VAR:
    case ND_DEREF:
    case ND_MEMBER: {
      if (node->kind == ND_MEMBER && node->member->is_bitfield)
        return gen_bitfield_load(node);

      if ( node->ty->kind == TY_ARRAY || node->ty->kind == TY_FUNC)
        return gen_addr(node);

      if (node->ty->kind == TY_VLA) {
        if (node->kind == ND_VAR)
          return gen_load(node->ty, gen_addr(node));
        /* For ND_DEREF/ND_MEMBER, the address of the VLA region IS its value */
        return gen_cast(pointer_to(node->ty), node->ty, gen_addr(node));
      }

      return gen_load(node->ty, gen_addr(node));
    }
    case ND_ASSIGN: {
      if (node->lhs->kind == ND_MEMBER && node->lhs->member->is_bitfield)
        return gen_bitfield_store(node);

      LLVM *ptr = gen_addr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);
      if (rhs->func_ty && rhs->func_ty->sret_ty) {
        /* If a function returns a struct, don't gen_store,
         * pass the ptr of the struct to the function */
        rhs->sret = ptr;
        return rhs;
      }
      // Guarantee type alignment
      rhs = gen_cast(node->rhs->ty, node->ty, rhs);
      return gen_store(node->ty, rhs, ptr);
    }
    case ND_FUNCALL: {
      if (node->lhs->kind == ND_VAR &&
        !strcmp(get_symbol(node->lhs->var), "__builtin_alloca")) {
        return builtin_alloca(gen_expr(node->args));
      }

      ListLLVM head = {};
      ListLLVM *cur = &head;
      for (Node *arg = node->args; arg; arg = arg->next) {
        ListLLVM *argw = calloc(1, sizeof(ListLLVM));
        argw->llvm = gen_expr(arg);
        cur = cur->next = argw;
      }

      return gen_funcall(node, head.next);
    }
    case ND_ADD: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      // LLVM arithmetic operates on integers, not pointers
      Type *ty = ty_is_pointer(node->ty) ? ty_ssize : node->ty;
      if (ty_is_pointer(node->lhs->ty))
        lhs = gen_cast(node->lhs->ty, ty, lhs);
      if (ty_is_pointer(node->rhs->ty))
        rhs = gen_cast(node->rhs->ty, ty, rhs);

      return gen_cast(ty, node->ty, gen_add(ty, lhs, rhs));
    }
    case ND_SUB: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      // LLVM arithmetic operates on integers, not pointers
      Type *ty = ty_is_pointer(node->ty) ? ty_ssize : node->ty;
      if (ty_is_pointer(node->lhs->ty))
        lhs = gen_cast(node->lhs->ty, ty, lhs);
      if (ty_is_pointer(node->rhs->ty))
        rhs = gen_cast(node->rhs->ty, ty, rhs);

      return gen_cast(ty, node->ty, gen_sub(ty, lhs, rhs));
    }
    case ND_MUL: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      // LLVM arithmetic operates on integers, not pointers
      Type *ty = ty_is_pointer(node->ty) ? ty_ssize : node->ty;
      if (ty_is_pointer(node->lhs->ty))
        lhs = gen_cast(node->lhs->ty, ty, lhs);
      if (ty_is_pointer(node->rhs->ty))
        rhs = gen_cast(node->rhs->ty, ty, rhs);

      return gen_cast(ty, node->ty, gen_mul(ty, lhs, rhs));
    }
    case ND_DIV: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      // LLVM arithmetic operates on integers, not pointers
      Type *ty = ty_is_pointer(node->ty) ? ty_ssize : node->ty;
      if (ty_is_pointer(node->lhs->ty))
        lhs = gen_cast(node->lhs->ty, ty, lhs);
      if (ty_is_pointer(node->rhs->ty))
        rhs = gen_cast(node->rhs->ty, ty, rhs);

      return gen_cast(ty, node->ty, gen_div(ty, lhs, rhs));
    }

    case ND_MOD: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      // LLVM arithmetic operates on integers, not pointers
      Type *ty = ty_is_pointer(node->ty) ? ty_ssize : node->ty;
      if (ty_is_pointer(node->lhs->ty))
        lhs = gen_cast(node->lhs->ty, ty, lhs);
      if (ty_is_pointer(node->rhs->ty))
        rhs = gen_cast(node->rhs->ty, ty, rhs);

      return gen_cast(ty, node->ty, gen_mod(ty, lhs, rhs));
    }

    case ND_NEG: {
      LLVM *lhs = gen_expr(node->lhs);

      // LLVM arithmetic operates on integers, not pointers
      Type *ty = ty_is_pointer(node->ty) ? ty_ssize : node->ty;
      if (ty_is_pointer(node->lhs->ty))
        lhs = gen_cast(node->lhs->ty, ty, lhs);

      return gen_cast(ty, node->ty, gen_neg(ty, lhs));
    }

    case ND_BITNOT: {
      LLVM *lhs = gen_expr(node->lhs);
      return gen_bitxor(node->ty, lhs, gen_inum(node->ty, -1));
    }

    case ND_BITAND: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);
      return gen_bitand(node->ty, lhs, rhs);
    }

    case ND_BITOR: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);
      return gen_bitor(node->ty, lhs, rhs);
    }

    case ND_BITXOR: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);
      return gen_bitxor(node->ty, lhs, rhs);
    }

    case ND_SHL: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);
      return gen_shl(node->ty, lhs, rhs);
    }

    case ND_SHR: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);
      return gen_shr(node->ty, lhs, rhs);
    }

    case ND_NOT: {
      LLVM *lhs = gen_expr(node->lhs);

      /* If lhs is a number literal, evaluate it and return the number */
      if (opt_constant_folding) {
        if (lhs->kind == LL_NUM)
          return gen_inum(node->ty, eval2(node, NULL));
        else if (lhs->kind == LL_NUMF)
          return gen_fnum(node->ty, eval_double(node));
      }

      LLVM *cmp = is_flonum(lhs->ty)
        ? gen_fcmp(LLFCMP_OEQ, lhs, gen_fnum(lhs->ty, 0))
        : gen_icmp(LLICMP_EQ,  lhs, gen_inum(lhs->ty, 0));

      return gen_cast(cmp->ty, ty_int, cmp);
    }

    case ND_EQ: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      /* If both sides are number literals, evaluate them and return the number */
      if (opt_constant_folding) {
        if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
          if (is_flonum(node->ty))
            return gen_fnum(node->ty, eval_double(node));
          return gen_inum(node->ty, eval2(node, NULL));
        }
      }

      LLVM *cmp = is_flonum(lhs->ty)
        ? gen_fcmp(LLFCMP_OEQ, lhs, rhs)
        : gen_icmp(LLICMP_EQ, lhs, rhs);

      return gen_cast(cmp->ty, ty_int, cmp);
    }

    case ND_NE: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      /* If both sides are number literals, evaluate them and return the number */
      if (opt_constant_folding) {
        if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
          if (is_flonum(node->ty))
            return gen_fnum(node->ty, eval_double(node));
          return gen_inum(node->ty, eval2(node, NULL));
        }
      }

      LLVM *cmp = is_flonum(lhs->ty)
        ? gen_fcmp(LLFCMP_UNE, lhs, rhs)
        : gen_icmp(LLICMP_NE,  lhs, rhs);

      return gen_cast(cmp->ty, ty_int, cmp);
    }

    case ND_LT: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      /* If both sides are number literals, evaluate them and return the number */
      if (opt_constant_folding) {
        if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
          if (is_flonum(node->ty))
            return gen_fnum(node->ty, eval_double(node));
          return gen_inum(node->ty, eval2(node, NULL));
        }
      }

      bool is_unsigned = lhs->ty->is_unsigned || rhs->ty->is_unsigned;

      LLVM *cmp = is_flonum(lhs->ty)
        ? gen_fcmp(LLFCMP_OLT, lhs, rhs)
        : gen_icmp(is_unsigned ? LLICMP_ULT : LLICMP_SLT, lhs, rhs);

      return gen_cast(cmp->ty, ty_int, cmp);
    }

    case ND_LE: {
      LLVM *lhs = gen_expr(node->lhs);
      LLVM *rhs = gen_expr(node->rhs);

      /* If both sides are number literals, evaluate them and return the number */
      if (opt_constant_folding) {
        if (is_numlit_ll(lhs) && rhs->kind == lhs->kind) {
          if (is_flonum(node->ty))
            return gen_fnum(node->ty, eval_double(node));
          return gen_inum(node->ty, eval2(node, NULL));
        }
      }

      bool is_unsigned = lhs->ty->is_unsigned || rhs->ty->is_unsigned;;

      LLVM *cmp = is_flonum(lhs->ty)
        ? gen_fcmp(LLFCMP_OLE, lhs, rhs)
        : gen_icmp(is_unsigned ? LLICMP_ULE : LLICMP_SLE, lhs, rhs);

      return gen_cast(cmp->ty, ty_int, cmp);
    }

    case ND_COND: {
      // Prepare the out label
      const bool is_next_node_out = node->next && node->next->kind == ND_LABEL;
      Label *lout = is_next_node_out ? node->next->label : calloc(1, sizeof(Label));
      lout->is_live = true;

      // Prepare the then and else labels
      Label *lbl_then = calloc(1, sizeof(Label));
      lbl_then->is_live = true;
      Label *lbl_els = calloc(1, sizeof(Label));
      lbl_els->is_live = true;

      // Ensure there is a label for the current block
      if (!current_label) {
        Label *lbl_cond = calloc(1, sizeof(Label));
        lbl_cond->is_live = true;
        gen_label(lbl_cond);
      }

      // Evaluate the condition
      LLVM *cond = gen_expr(node->cond);

      // Convert the condition to a boolean if necessary
      LLVM *cmp = cond;
      if (cmp->kind != LL_ICMP && cmp->kind != LL_FCMP) {
        if (is_flonum(cmp->ty))
          /* False if either is NaN */
          cmp = gen_fcmp(LLFCMP_ONE, cmp, gen_fnum(cmp->ty, 0));
        else
          cmp = gen_icmp(LLICMP_NE, cmp, gen_inum(cmp->ty, 0));
      }

      // Branch to the then or else block
      gen_branch(cmp, lbl_then, lbl_els);

      // Generate the then branch
      gen_label(lbl_then);
      LLVM *then_val = gen_expr(node->then);
      then_val = gen_cast(then_val->ty, node->ty, then_val);
      Label *lbl_then_end = current_label;
      gen_jmp(lout);

      // Generate the else branch
      gen_label(lbl_els);
      LLVM *els_val = gen_expr(node->els);
      els_val = gen_cast(els_val->ty, node->ty, els_val);
      Label *lbl_els_end = current_label;
      gen_jmp(lout);

      // Generate the out label if not
      if (!is_next_node_out)
        gen_label(lout);

      return gen_phi_node(then_val->ty,
          then_val, lbl_then_end,
          els_val,  lbl_els_end
        );
    }

    case ND_LOGOR:
    case ND_LOGAND: {
      // Prepare out label
      const bool is_next_node_out = node->next && node->next->kind == ND_LABEL;
      Label *lout = (is_next_node_out) ? node->next->label : calloc(1, sizeof(Label));
      lout->is_live = true;

      // Generate the left side
      Label *lbl_lhs = current_label;
      if (!lbl_lhs) {
        lbl_lhs = calloc(1, sizeof(Label));
        lbl_lhs->is_live = true;
        gen_label(lbl_lhs);
      }

      // Evaluate the condition (lhs)
      LLVM *cond = gen_expr(node->lhs);
      // If the condition is already an LLVM comparison, use it
      LLVM *cmp = cond;
      if (cmp->kind != LL_ICMP && cmp->kind != LL_FCMP) {
        if (is_flonum(cmp->ty))
          /* False if either is NaN */
          cmp = gen_fcmp(LLFCMP_ONE, cmp, gen_fnum(cmp->ty, 0));
        else
          cmp = gen_icmp(LLICMP_NE, cmp, gen_inum(cmp->ty, 0));
      }

      Label *lbl_lhs_end = current_label;
      LLVM *br = gen_branch(cmp, NULL, NULL); // filled later

      // We save one branch by storing and passing the result
      // of rhs_cmp to the phi node
      LLVM *rhs_cmp;
      // Generate the right side
      Label *lbl_rhs = calloc(1, sizeof(Label));
      lbl_rhs->is_live = true;
      gen_label(lbl_rhs);
      {
        // Evaluate the condition (rhs)
        LLVM *cond = gen_expr(node->rhs);
        // If the condition is already an LLVM comparison, use it
        rhs_cmp = cond;
        if (rhs_cmp->kind != LL_ICMP && rhs_cmp->kind != LL_FCMP) {
          if (is_flonum(rhs_cmp->ty))
            /* False if either is NaN */
            rhs_cmp = gen_fcmp(LLFCMP_ONE, rhs_cmp, gen_fnum(rhs_cmp->ty, 0));
          else
            rhs_cmp = gen_icmp(LLICMP_NE, rhs_cmp, gen_inum(rhs_cmp->ty, 0));
        }
        rhs_cmp = gen_cast(rhs_cmp->ty, ty_bool, rhs_cmp);
      }
      Label *lbl_rhs_end = current_label;
      gen_jmp(lout);

      // Generate the out label if not
      if (!is_next_node_out)
        gen_label(lout);

      // Generate the epilogue for LOGOR and LOGAND
      LLVM *lhs_val;
      if (node->kind == ND_LOGOR) {
        // LOGOR goes to label if the lhs is true
        // so lhs_val is true
        lhs_val = gen_inum(ty_bool, 1);
        br->label = lout;
        br->label2 = lbl_rhs;
      } else {
        // LOGAND goes to label2 if the lhs is true
        // so lhs_val is false
        lhs_val = gen_inum(ty_bool, 0);
        br->label = lbl_rhs;
        br->label2 = lout;
      }
      lhs_val = gen_cast(lhs_val->ty, ty_bool, lhs_val);

      LLVM *phi = gen_phi_node(ty_bool,
          lhs_val, lbl_lhs_end,
          rhs_cmp, lbl_rhs_end
        );

      return gen_cast(phi->ty, ty_int, phi);
    }

    default:
      error_tok(node->tok, "unsupported rvalue kind in minimal IR");
  }
  unreachable();
}

static void gen_stmt(Node *node, bool is_root_block) {
  /* Don't emit if unreachable (except for LABELS that recover the reachability) */
  if (!_is_reachable_code && node->kind != ND_LABEL && node->kind != ND_CASE)
    return;

  switch (node->kind) {
    case ND_BLOCK: {
      size_t count = 0;

      for (Node *m = node->body; m; m = m->next) {
        gen_stmt(m, false);
        count++;
      }

      if (count > 1 && !is_block_terminator_ll(_emit_cur)) {
        /* Emit terminator for this block */
        Label *label = calloc(1, sizeof(Label));
        gen_jmp(label);
        gen_label(label);
      }
    } break;

    case ND_CASE:
    case ND_LABEL: {
      // Generate label and get its SSA to save in the list
      node->label->is_live = true;
      LLVM *ssa_label = gen_label(node->label);

      /* Add named label to the list of labels in the current function */
      // Find the tail of the list to insert the new label
      ListLLVM *llabel = current_fn_all_labels;
      for (; llabel && llabel->next; llabel = llabel->next)
        continue;
      // The first one is already allocated, but nexts must be allocated
      if (llabel->llvm)
        llabel = llabel->next = calloc(1, sizeof(ListLLVM));

      llabel->llvm = ssa_label;
      gen_stmt(node->lhs, is_root_block);
    } break;

    case ND_GOTO:
    case ND_BREAK:
    case ND_CONTINUE:
      gen_jmp(node->label);
      break;

    case ND_GOTO_EXPR: {
      LLVM *target = gen_expr(node->lhs);
      gen_ind_br(target, current_fn_all_labels);
    } break;

    case ND_EXPR_STMT:
      gen_expr(node->lhs);
      break;

    case ND_RETURN: {
      if (node->lhs)
        gen_store(current_fn->ty->return_ty, gen_expr(node->lhs), current_fn->retvar);
      gen_jmp(fn_label_ret);
    } break;

    case ND_IF: {
      assert(node->then);

      // Evaluate the condition
      LLVM *cond = gen_expr(node->cond);
      // If the condition is already an LLVM comparison, use it
      LLVM *cmp = cond;
      if (cmp->kind != LL_ICMP && cmp->kind != LL_FCMP) {
        if (is_flonum(cmp->ty))
          /* False if either is NaN */
          cmp = gen_fcmp(LLFCMP_ONE, cmp, gen_fnum(cmp->ty, 0));
        else
          cmp = gen_icmp(LLICMP_NE, cmp, gen_inum(cmp->ty, 0));
      }
      LLVM *br = gen_branch(cmp, NULL, NULL); // filled later

      // Prepare labels
      const bool is_next_node_out = node->next && node->next->kind == ND_LABEL;
      Label *lout = (is_next_node_out) ? node->next->label : calloc(1, sizeof(Label));
      Label *lthen = calloc(1, sizeof(Label));
      Label *lels;
      lthen->is_live = true;
      lout->is_live = true;

      // Then statement
      {
        gen_label(lthen);
        gen_stmt(node->then, false);
        gen_jmp(lout);
      }

      // Else statement
      if (node->els) {
        lels = calloc(1, sizeof(Label));
        lels->is_live = true;

        gen_label(lels);
        gen_stmt(node->els, false);
        gen_jmp(lout);
      }

      // Generate the out label if not
      if (!is_next_node_out)
        gen_label(lout);

      br->label = lthen;
      br->label2 = (node->els) ? lels : lout;
    } break;

    case ND_FOR: {
      if (node->init)
        gen_stmt(node->init, false);

      /* Labels: cond, body + continue/break */
      Label *lcond = calloc(1, sizeof(Label));
      Label *lbody = calloc(1, sizeof(Label));
      Label *lcont = node->cont_label ?: calloc(1, sizeof(Label));
      Label *lbrk  = node->brk_label ?: calloc(1, sizeof(Label));

      /* Evaluate condition */
      if (node->cond) {
        lcond->is_live = true;
        gen_label(lcond);
        LLVM *cond = gen_expr(node->cond);
        LLVM *cmp = cond;
        if (cmp->kind != LL_ICMP && cmp->kind != LL_FCMP) {
          if (is_flonum(cmp->ty))
            /* False if either is NaN */
            cmp = gen_fcmp(LLFCMP_ONE, cmp, gen_fnum(cmp->ty, 0));
          else
            cmp = gen_icmp(LLICMP_NE, cmp, gen_inum(cmp->ty, 0));
        }
        gen_branch(cmp, lbody, lbrk);
      }

      /* Generate body */
      lbody->is_live = true;
      gen_label(lbody);
      gen_stmt(node->then, false);
      // If there's no increment statement, just jump to the condition,
      // if none, loop to body
      gen_jmp((node->inc) ? lcont :
              ((node->cond) ? lcond : lbody));

      /* Continue label + increment */
      lcont->is_live = true;
      gen_label(lcont);
      if (node->inc)
        gen_expr(node->inc);
      gen_jmp((node->cond) ? lcond : lbody);

      /* Break label (loop exit) */
      lbrk->is_live = true;
      gen_label(lbrk);
    } break;

    case ND_DO: {
      Label *lcond = calloc(1, sizeof(Label));

      // Generate body
      node->cont_label->is_live = true;
      gen_label(node->cont_label);
      gen_stmt(node->then, false);

      // Generate condition
      lcond->is_live = true;
      gen_label(lcond);
      LLVM *cond = gen_expr(node->cond);
      LLVM *cmp = cond;
      if (cmp->kind != LL_ICMP && cmp->kind != LL_FCMP) {
        if (is_flonum(cmp->ty))
          /* False if either is NaN */
          cmp = gen_fcmp(LLFCMP_ONE, cmp, gen_fnum(cmp->ty, 0));
        else
          cmp = gen_icmp(LLICMP_NE, cmp, gen_inum(cmp->ty, 0));
      }
      gen_branch(cmp, node->cont_label, node->brk_label);

      // Break label (loop exit)
      node->brk_label->is_live = true;
      gen_label(node->brk_label);
    } break;

    case ND_SWITCH: {
      // Generate exit label if no default case is provided
      Label *ldefault = node->default_case
                          ? node->default_case->label
                          : node->brk_label;
      ldefault->is_live = true;

      // Get cases from the linked list
      size_t ncases = 0;
      for (Node *c = node->case_next; c; c = c->case_next)
        ncases++;

      Node *cases[ncases];
      size_t ci = ncases;
      for (Node *c = node->case_next; c; c = c->case_next)
        cases[--ci] = c;

      // Prepare labels for each case
      ListLLVM llbl_cases = {};
      ListLLVM *cur = &llbl_cases;
      for (size_t ci = 0; ci < ncases; ci++) {
        Node *nd_case = cases[ci];
        nd_case->label->is_live = true;

        // Create a label for each case range
        for (long cr = nd_case->begin; cr <= nd_case->end; cr++) {
          ListLLVM *casew = calloc(1, sizeof(ListLLVM));
          casew->llvm = calloc(1, sizeof(LLVM));
          casew->llvm->label = nd_case->label;
          casew->llvm->val = cr;
          cur = cur->next = casew;
        }
      }

      // Evaluate the expression
      LLVM *cond = gen_expr(node->cond);

      // Generate the switch
      gen_switch(cond, ldefault, llbl_cases.next);

      // Generate the cases
      gen_stmt(node->then, false);

      // Break label (switch exit)
      node->brk_label->is_live = true;
      gen_label(node->brk_label);
    } break;

    default:
      error_tok(node->tok, "unsupported stmt in minimal IR");
  }
}

#define emitc(ch) ({ putc((ch), output_file); })
#define emitln    emitc('\n')

__attribute__((format(printf, 1, 2)))
static void emitf(char *fmt, ...) {
  va_list ap;
  va_start(ap, fmt);
  vfprintf(output_file, fmt, ap);
  va_end(ap);
}

__attribute__((format(printf, 1, 2)))
static void emitfln(char *fmt, ...) {
  va_list ap;
  va_start(ap, fmt);
  vfprintf(output_file, fmt, ap);
  va_end(ap);
  emitln; // same as emitf but a newline at the end
}

static count_t emit_alloca(count_t ssa, LLVM *ll) {
  assert(ll);
  if (!ssa)
    ssa = ll->ssa;

  // Alloca is always a pointer
  Type *ty = ll->ty->base;

  // %9 = alloca i8, i64 7, align 16
  emitf("  %%%ld = alloca %s", ssa, llvm_type(ty));
  // Do not emit sentinel value "0"
  if (ll->lhs && !(ll->lhs->kind == LL_NUM && ll->lhs->val == 0))
    emitf(", %s %s", llvm_type(ll->lhs->ty), get_symvar(ll->lhs));
  emitfln(", align %d", ty->align);
  return ssa;
}

static count_t emit_load(count_t ssa, LLVM *ll) {
  assert(ll);
  assert(ll->src);

  if (!ssa) ssa = ll->ssa;
  const char *llty = llvm_type(ll->ty);
  emitfln("  %%%ld = load %s, %s* %s, align %d", ssa,
          llty, llty, get_symvar(ll->src), ll->ty->align);

  return ssa;
}

static count_t emit_bitcast(count_t ssa, LLVM *ll) {
  assert(ll);
  assert(ll->src);
  if (!ssa) ssa = ll->ssa;

  emitfln("  %%%ld = bitcast %s* %s to %s", ssa,
          llvm_type(ll->func_ty), get_symvar(ll->src),
          llvm_type(ll->ty));

  return ssa;
}

static count_t emit_ptrtoint(count_t ssa, LLVM *ll) {
  assert(ll->src);
  if (!ssa) ssa = ll->ssa;

  emitfln("  %%%ld = ptrtoint %s %s to %s", ssa,
          llvm_type(ll->func_ty), get_symvar(ll->src),
          llvm_type(ll->ty));

  return ssa;
}

static count_t emit_inttoptr(count_t ssa, LLVM *ll) {
  assert(ll->src);
  if (!ssa) ssa = ll->ssa;

  emitfln("  %%%ld = inttoptr %s %s to %s", ssa,
          llvm_type(ll->src->ty), get_symvar(ll->src),
          llvm_type(ll->ty));

  return ssa;
}

static count_t emit_label(Label *label) {
  assert(label);
  emitfln("%ld:", label->ssa);
  return label->ssa;
}

static count_t emit_store(Type *ty, LLVM *src, LLVM *dst) {
  assert(src);
  assert(dst);
  const char *llty = llvm_type(ty);
  emitfln("  store %s %s, %s* %s, align %d",
          llty, get_symvar(src),
          llty, get_symvar(dst),
          ty->align);
  return 0;
}

static count_t emit_llvm(LLVM *llvm) {
  switch (llvm->kind) {
  case LL_LABEL:
    return emit_label(llvm->label);
  case LL_JMP:
    emitfln("  br label %%%ld", llvm->label->ssa);
    return llvm->ssa;
  case LL_BR:
    emitfln("  br i1 %%%ld, label %%%ld, label %%%ld",
            llvm->src->ssa, llvm->label->ssa, llvm->label2->ssa);
    return llvm->ssa;
  case LL_IND_BR:
    // indirectbr ptr %18, [label %7, label %7, label %10, label %13]
    emitf("  indirectbr %s %s, [", llvm_type(llvm->dst->ty), get_symvar(llvm->dst));
    for (ListLLVM *llabel = llvm->args; llabel; llabel = llabel->next) {
      emitf("label %%%ld", llabel->llvm->label->ssa);
      if (llabel->next) {
        emitc(',');
        emitc(' ');
      }
    }
    emitc(']');
    emitln;
    return llvm->ssa;
  case LL_FCMP:
  case LL_ICMP:
    emitfln("  %%%ld = %s %s %s %s, %s", llvm->ssa,
            (llvm->kind == LL_FCMP) ? "fcmp" : "icmp",
            llcmp_op_table[llvm->cmp_op],
            llvm_type(llvm->lhs->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_PHI:
    emitfln("  %%%ld = phi %s [ %s, %%%ld ], [ %s, %%%ld ]", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            llvm->label->ssa,
            get_symvar(llvm->rhs),
            llvm->label2->ssa);
    return llvm->ssa;

  case LL_SWITCH: {
    emitfln("  switch %s %s, label %%%ld [",
      llvm_type(llvm->lhs->ty), get_symvar(llvm->lhs),
      llvm->label->ssa);

    for (ListLLVM *llabel = llvm->args; llabel; llabel = llabel->next)
      emitfln("    i32 %ld, label %%%ld", llabel->llvm->val, llabel->llvm->label->ssa);

    emitfln("  ]");
    return llvm->ssa;
  }

  case LL_ALLOCA:
    return emit_alloca(0, llvm);
  case LL_LOAD:
    return emit_load(0, llvm);
  case LL_BLKADDR:
    emitfln("  %%%ld = phi %s [ blockaddress(@%s, %%%ld), %%%ld ]",
            llvm->ssa, llvm_type(llvm->ty),
            get_symbol(llvm->var), llvm->label->ssa,
            current_label->ssa);
    return llvm->ssa;
  case LL_STORE:
    return emit_store(llvm->ty, llvm->src, llvm->dst);
  case LL_BITCAST:
    return emit_bitcast(0, llvm);
  case LL_PTR2INT:
    return emit_ptrtoint(0, llvm);
  case LL_INT2PTR:
    return emit_inttoptr(0, llvm);

  case LL_STORE_PARAM: {
    emitfln("  store %s %%%ld, %s %s, align %d",
            llvm_type(llvm->var->ty), llvm->ssa,
            llvm_type(llvm->dst->ty), get_symvar(llvm->dst),
            llvm->var->ty->align);
    break;
  }

  case LL_FUNCALL:
    /* Identation */
    emitc(' ');
    emitc(' ');

    /* If return ty is void don't have ssa */
    if (llvm->ssa)
      emitf("%%%ld = ", llvm->ssa);

    emitf("call %s %s(",
      (llvm->sret || llvm->ty->kind == TY_VOID) ? "void" : llvm_type(llvm->ty),
      get_symvar(llvm->lhs));

    /* The callee may be a function pointer rather than a global function symbol,
     * so obtain the signature from the call type. */
    assert(llvm->func_ty && llvm->func_ty->kind == TY_FUNC);
    Type *param = llvm->func_ty->params;

    if (llvm->sret) {
      const char *llvmty_sret = llvm_type(llvm->sret->ty);
      emitf("%s* sret(%s) align %d %s", llvmty_sret, llvmty_sret,
            llvm->sret->ty->align, get_symvar(llvm->sret));
      if (param)
        emitf(", ");
    }

    for (ListLLVM *argw = llvm->args; argw && param; argw = argw->next, param = param->next) {
      if (argw != llvm->args)
        emitf(", ");

      LLVM *arg = argw->llvm;
      emitf("%s%s %s", llvm_type(arg->ty), is_noundef(param) ? " noundef" : "", get_symvar(arg));
    }

    emitc(')');
    emitln;
    break;

  /* INT cast */
  case LL_TRUN:
    emitfln("  %%%ld = trunc %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty), get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;
  case LL_ZEXT:
    emitfln("  %%%ld = zext %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty), get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;
  case LL_SEXT:
    emitfln("  %%%ld = sext %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty), get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;
  case LL_SI_F:
    emitfln("  %%%ld = sitofp %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty),
            get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;
  case LL_UI_F:
    emitfln("  %%%ld = uitofp %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty),
            get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;

  /* FLOAT cast */
  case LL_FTRN:
    emitfln("  %%%ld = fptrunc %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty),
            get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;
  case LL_FEXT:
    emitfln("  %%%ld = fpext %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty),
            get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;
  case LL_F_SI:
    emitfln("  %%%ld = fptosi %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty),
            get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;
  case LL_F_UI:
    emitfln("  %%%ld = fptoui %s %s to %s", llvm->ssa,
            llvm_type(llvm->src->ty),
            get_symvar(llvm->src),
            llvm_type(llvm->ty));
    return llvm->ssa;

  /* INT binops */
  case LL_ADD:
    emitfln("  %%%ld = add %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_SUB:
    emitfln("  %%%ld = sub %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_MUL:
    emitfln("  %%%ld = mul %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_DIV:
    emitfln("  %%%ld = %s %s %s, %s", llvm->ssa,
            (llvm->lhs->ty->is_unsigned || llvm->rhs->ty->is_unsigned)
              ? "udiv" : "sdiv",
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_REM:
    emitfln("  %%%ld = %s %s %s, %s", llvm->ssa,
            (llvm->lhs->ty->is_unsigned || llvm->rhs->ty->is_unsigned)
              ? "urem" : "srem",
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;

  /* FLOAT binops */
  case LL_FADD:
    emitfln("  %%%ld = fadd %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_FSUB:
    emitfln("  %%%ld = fsub %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_FMUL:
    emitfln("  %%%ld = fmul %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_FDIV:
    emitfln("  %%%ld = fdiv %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;

  /* INT unops */
  case LL_NEG:
    emitfln("  %%%ld = sub %s 0, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->src));
    return llvm->ssa;

  /* FLOAT unops */
  case LL_FNEG:
    emitfln("  %%%ld = fneg %s %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->src));
    return llvm->ssa;

  /* BITWISE binops */
  case LL_BITAND:
    emitfln("  %%%ld = and %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_BITOR:
    emitfln("  %%%ld = or %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_BITXOR:
    emitfln("  %%%ld = xor %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_SHL:
    emitfln("  %%%ld = shl %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_ASHR:
    emitfln("  %%%ld = ashr %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;
  case LL_LSHR:
    emitfln("  %%%ld = lshr %s %s, %s", llvm->ssa,
            llvm_type(llvm->ty),
            get_symvar(llvm->lhs),
            get_symvar(llvm->rhs));
    return llvm->ssa;

  default:
    unreachable();
  }
  return 0;
}

static void emitd_initializer(Initializer *init);

static Node *get_const_expr_di(Node *node, Type *cast_ty) {
  node->ty = cast_ty;
  switch (node->kind) {
    case ND_NUM:
    case ND_VAR:
      return node;
    case ND_CAST: {
      /* If lhs is a primitive, don't need to cast,
       * just return it as the other kind */
      if (node->lhs->kind == ND_NUM)
        return node->lhs;
      return node;
    }
    default:
      error_tok(node->tok, "expression is not constant");
  }
  unreachable();
}

static void emitd_array_comptime_elem(Node *expr) {
  /* Get index & symbol */
  Obj *var;
  uint64_t idx = eval2(expr->lhs, &var);

  /* Get initializer */
  Initializer *vinit = var->init;

  if (!vinit || vinit->ty->kind != TY_ARRAY)
    error_tok(expr->tok,
      "invalid initializer for compile time dereferencing");

  if (idx >= vinit->ty->array_len)
    error_tok(expr->tok,
      "index out of bounds for compile time dereferencing");

  /* Emit initializer */
  emitd_initializer(vinit->children[idx]);
  return;
}

static void emitd_initializer(Initializer *init) {
  if (!init || init->is_flexible) {
    emitf("zeroinitializer");
    return;
  }

  // Rare case like `char l = "hello"[3];`
  // We cannot dereference the expression,
  // so make a copy of the element
  if (init->ty->kind != TY_PTR && init->expr && init->expr->kind == ND_DEREF) {
    emitd_array_comptime_elem(init->expr);
    return;
  }

  switch (init->ty->kind) {
  case TY_ARRAY: {
    /* Special case for strings */
    if (init->ty->base->kind == TY_CHAR &&
        init->ty->base->size == 1 &&
        init->ty->base->align == 1) {
      emitc('c');
      emitc('"');

      for (size_t i = 0; i < init->ty->array_len; ++i) {
        Initializer *child = init->children[i];
        unsigned char ch = child->expr->val;

        /* Emit normal letter character.
         * NB: " and \ must be escaped in LLVM IR string literals,
         * otherwise the IR parser terminates the c"..." token early */
        if (ch >= ' ' && ch < 127 && ch != '"' && ch != '\\')
          emitf("%c", ch);
        else
          emitf("\\%02X", ch);
      }

      emitc('"');
      return;
    }
    /* Regular arrays */
    emitc('[');
    for (int i = 0; i < init->ty->array_len; i++) {
      if (i > 0)
        emitf(", ");
      Initializer *child = init->children[i];
      emitf("%s ", llvm_type(child->ty));
      emitd_initializer(child);
    }
    emitc(']');
  } break;

  case TY_STRUCT: {
    emitc('{');
    bool first = true;
    uint64_t emitted_bytes = 0;

    for (Member *mem = init->ty->members; mem;) {
      if (mem->is_bitfield && mem->bit_width == 0) {
        mem = mem->next;
        continue;
      }

      uint64_t offset = llvm_member_base(init->ty, mem, emitted_bytes);
      if (offset > emitted_bytes) {
        if (!first)
          emitf(", ");
        first = false;
        emitf("[%ld x i8] zeroinitializer", offset - emitted_bytes);
        emitted_bytes = offset;
      }

      if (!first)
        emitf(", ");
      first = false;

      if (!mem->is_bitfield) {
        /* Emit normal struct member */
        Initializer *child = init->children[mem->idx];
        emitf("%s ", llvm_type(child->ty));
        emitd_initializer(child);
        emitted_bytes += llvm_member_size(init->ty, mem);
        mem = mem->next;
        continue;
      }

      /* Handle bitfields */
      Member *end = bitfield_last(mem);
      uint64_t bf_bytes = llvm_member_size(init->ty, mem);
      const char *bfty = llvm_type_for_size(bf_bytes, false);

      int64_t databits = 0;

      for (Member *m = mem;; m = m->next) {
        if (!m->bit_width)
          continue;
        Initializer *child = init->children[m->idx];

        /* Evaluate initializer to an unsigned 64-bit value and mask to width.
         * Casting to uint64_t preserves two's-complement low bits for negatives. */
        uint64_t raw  = child->expr ? (uint64_t)eval2(child->expr, NULL) : 0;
        databits |= ((raw & bitfield_mask(m)) << bitfield_bit_offset(init->ty, m));
        if (m == end)
          break;
      }
      emitf("%s %ld", bfty, databits);
      emitted_bytes += bf_bytes;
      mem = end->next;
    }

    uint64_t trail = (init->ty->size > (int64_t)emitted_bytes)
                      ? init->ty->size - emitted_bytes
                      : 0;
    if (trail > 0) {
      if (!first)
        emitf(", ");
      emitf("[%ld x i8] zeroinitializer", trail);
    }
    emitc('}');
  } break;

  case TY_UNION: {
    if (init->mem)
      emitd_initializer(init->children[0]);
    else
      emitf("zeroinitializer");
  } break;

  default:
    Node *expr = init->expr;
    lbl_new_expr_init:

    if (!expr) {
      // Unspecified, zero-initializer for a scalar leaf
      if (init->ty->kind == TY_PTR)
        emitf("null");
      else if (is_flonum(init->ty))
        emitf("%s", get_float_lit(init->ty->kind, 0.0));
      else
        emitf("0");
      return;
    }

    switch (expr->kind) {
      case ND_ADD:
      case ND_NUM: {
        if (is_flonum(expr->ty)) {
          emitf("%s", get_float_lit(expr->ty->kind, eval_double(expr)));
          return;
        }

        int64_t val = eval2(expr, NULL);
        if (init->ty->kind == TY_PTR) {
          if (!val)
            emitf("null");
          else
            emitf("inttoptr (i64 %ld to %s)", val, llvm_type(expr->ty));
          return;
        }
        emitf("%ld", val);
      } break;

      case ND_CAST: {
        if (expr->ty->kind == TY_PTR) {
          if (expr->lhs->kind == ND_ADDR)
            expr->lhs = expr->lhs->lhs;

          if (expr->lhs->kind == ND_VAR) {
            Obj *rel = expr->lhs->var;
            emitf("bitcast (%s* @%s to %s)", llvm_type(rel->ty),
                  get_symbol(rel), llvm_type(expr->ty));
            return;
          }

          int64_t val = eval2(expr, NULL);
          if (!val)
            emitf("null");
          else
            emitf("inttoptr (i64 %ld to %s)", val, llvm_type(expr->ty));
          return;
        }

        if (is_flonum(expr->ty))
          emitf("%s", get_float_lit(expr->ty->kind, eval_double(expr)));
        else
          emitf("%ld", eval2(expr, NULL));
      } break;

      case ND_ADDR: {
        Obj *rel = expr->lhs->var;
        emitf("bitcast (%s* @%s to %s)",
              llvm_type(expr->lhs->ty),
              get_symbol(rel),
              llvm_type(init->ty));
      } break;

      case ND_LABEL_VAL: {
        emitf("blockaddress(@%s, %%%ld)",
          get_symbol(expr->var),
          expr->label->ssa);
      } break;

      case ND_VAR: {
        bool is_arr = expr->ty->kind == TY_ARRAY;
        uint64_t offset = 0;
        const char *llty = llvm_type(expr->ty);
        emitf("getelementptr %s(%s, %s* ", is_arr ? "inbounds " : "", llty, llty);
        emitf("@%s", get_symbol(expr->var));
        if (is_arr) emitf(", %s 0", llvmty_usize);
        emitf(", %s %ld)", llvmty_usize, offset);
      } break;

      case ND_DEREF: {
        uint64_t offset = 0;

        bool do_bitcast = expr->ty->kind != TY_PTR || expr->ty->base->kind != TY_CHAR;
        if (do_bitcast)
          emitf("bitcast (i8* ");

        emitf("getelementptr (i8, i8* ");

        if (expr->lhs->kind == ND_ADD) {
          Node *nd_add = expr->lhs;
          offset = eval2(nd_add->rhs, NULL);

          Type* type_to = pointer_to(ty_char);

          Initializer *ninit = calloc(1, sizeof(Initializer));
          ninit->expr = get_const_expr_di(nd_add->lhs, type_to);
          ninit->ty = ninit->expr->ty;

          emitd_initializer(ninit);
          free(ninit);
          free(type_to);
        }

        emitf(", %s %ld)", llvmty_usize, offset);

        if (do_bitcast)
          emitf(" to %s)", llvm_type(expr->ty));
      } break;

      case ND_COND: {
        // TODO: Enforce it is constexpr at compile time
        if (is_flonum(expr->ty))
          expr = eval_double(expr->cond) ? expr->then : expr->els;
        else
          expr = eval2(expr->cond, NULL) ? expr->then : expr->els;
        goto lbl_new_expr_init;
      } break;

      default:
        error_tok(expr->tok, "Unsupported yet");
    }
  }

}

static void emit_union_structs_decl() {
  for (size_t i = 0; i < mp_unions_structs.capacity; ++i) {
    HashEntry *ent = &mp_unions_structs.buckets[i];
    if (!ent || !ent->val)
      continue;

    Type *ty = ent->val;
    if (ty->size < 0) {
      emitfln("%s = type opaque", llvm_type(ty));
      continue;
    }

    emitf("%s = type ", llvm_type(ty));

    /* == Unions == */
    if (ty->kind == TY_UNION) {
      Member *mem = ty->members;
      int max_align = mem->align;
      bool is_flo = is_flonum(mem->ty);

      while (mem->next) {
        Member *mem_next = mem->next;
        if (mem_next->align > max_align) {
          max_align = mem_next->align;
          is_flo = is_flonum(mem_next->ty);
        }
        mem = mem_next;
      }

      int head_size = MIN(max_align, 8);
      const char *head_ty = llvm_type_for_size(head_size, is_flo);

      int tail_size = ty->size - head_size;
      assert(tail_size >= 0);

      if (tail_size > 0)
        emitfln("{ %s, [%d x i8] }", head_ty, tail_size);
      else
        emitfln("{ %s }", head_ty);

      continue;
    }

    /* == Structs == */

    // %struct.color = type { i8, i8, i8, i8 }
    // %struct.Car = type { i8*, %struct.color, i32 }
    // %struct.mypacked = type <{ i8, i64 }>
    // %struct.saligned = type { i8, [15 x i8], i8, [15 x i8] }

    if (ty->is_packed)
      emitc('<');
    emitc('{');

    bool first = true;
    uint64_t emitted_bytes = 0;

    for (Member *mem = ty->members; mem;) {
      if (mem->is_bitfield && mem->bit_width == 0) {
        mem = mem->next;
        continue;
      }

      uint64_t offset = llvm_member_base(ty, mem, emitted_bytes);
      if (offset > emitted_bytes) {
        if (!first)
          emitc(',');
        first = false;
        emitf(" [%ld x i8]", offset - emitted_bytes);
        emitted_bytes = offset;
      }

      if (!first)
        emitc(',');
      first = false;

      if (!mem->is_bitfield) {
        emitf(" %s", llvm_type(mem->ty));
        emitted_bytes += llvm_member_size(ty, mem);
        mem = mem->next;
        continue;
      }

      Member *end = bitfield_last(mem);
      uint64_t bf_bytes = llvm_member_size(ty, mem);
      emitf(" %s", llvm_type_for_size(bf_bytes, false));
      emitted_bytes += bf_bytes;
      mem = end->next;
    }

    uint64_t trail = (ty->size > (int64_t)emitted_bytes)
                       ? ty->size - emitted_bytes : 0;
    if (trail > 0) {
      if (!first)
        emitc(',');
      emitf(" [%ld x i8]", trail);
    }

    emitf(" }");
    if (ty->is_packed)
      emitc('>');
    emitln;
  }
}

static void emit_data(Obj *prog) {
  for (Obj *var = prog; var; var = var->next) {
    if (var->is_function)
      continue;

    if (var->body && var->body->kind == ND_ASM) {
      /* Global assembly statement */
      emitfln("%s", var->body->asm_str);
      continue;
    }

    const char *symbol = get_symbol(var);
    const char *llty = llvm_type(var->ty);
    const bool is_external = !var->is_definition;
    emitf("@%s = ", symbol);

    if (var->is_puc_addr) {
      emitf("private unnamed_addr constant ");
    } else {
      if (is_external) {
        emitf("external ");
      } else {
        if (var->is_static) {
          emitf("internal ");
        } else {
          if (var->is_tentative)
            emitf("common ");
          emitf("dso_local ");
        }
      }

      if (var->ty->quals & Q_CONST)
        emitf("constant ");
      else
        emitf("global ");
    }

    emitf("%s ", llty);
    if (!is_external)
      emitd_initializer(var->init);

    /* C Convention: align arrays >= 16 bytes to 16 for SSE-friendly layout */
    int align = (var->ty->kind == TY_ARRAY && var->ty->size >= 16)
      ? MAX(16, var->align) : var->align;

    emitf(", align %d", align);
    emitln;
  }
}

static void gen_text(Obj *prog) {
  for (Obj *fn = prog; fn; fn = fn->next) {
    if (!fn->is_function || is_builtin_fn(fn))
      continue;

    // No code is emitted for "static inline" functions
    // if no one is referencing them.
    if (!fn->is_live)
    skip_emitfn:
      continue;

    if (!fn->is_definition) {
      // If this is a forward declaration instead of an
      // extern function, we don't need to emit anything.
      const char *fnsym = get_symbol(fn);
      for (Obj *fw = fn->next; fw; fw = fw->next) {
        if (!strcmp(fnsym, get_symbol(fw)))
          goto skip_emitfn;
      }
      // If is not a forward declaration, emit a declaration
      // normally, because this is an extern function.
    }

    /* Reset LLVM cursor */
    LLVM ll_head;
    memset(&ll_head, 0, sizeof(LLVM));
    _emit_cur = &ll_head;

    /* Reset labels */
    current_label = NULL;
    for (ListLLVM *llabel = current_fn_all_labels; llabel;) {
      ListLLVM *l = llabel;
      llabel = llabel->next; // advance before free!
      free(l);
    }
    current_fn_all_labels = calloc(1, sizeof(ListLLVM));

    _is_reachable_code = true;

    current_fn = fn;
    const char *symbol = get_symbol(fn);

    Type *ret_ty = fn->ty->sret_ty ? ty_void : fn->ty->return_ty;

    /* Allocate return value and label */
    fn_label_ret = calloc(1, sizeof(Label));

    if (ret_ty->kind != TY_VOID)
      fn->retvar = gen_alloca(ret_ty, gen_inum(ty_usize, 0));
    else
      fn->retvar = NULL;

    /* ==== Function header ==== */
    ssa_id = 0;

    // A buffer for a struct/union return value is passed
    // as the hidden first parameter.
    if (fn->ty->sret_ty)
      /* Refer to the sret when returning */
      fn->retvar = gen_addr_var(fn->ty->sret_ty, make_ssa_var(new_ssa, fn->ty->sret_ty));

    if (fn->is_definition) { // fn declarations do: fn->params = 0x0
      // Reserve the ssa of the parameter declaration
      for (Type *param = fn->ty->params; param; param = param->next)
        new_ssa;

      Obj *param_var = fn->params;
      for (Type *param = fn->ty->params; param; param = param->next) {
        param_var->llvm = gen_alloca(param, gen_inum(ty_usize, 0));
        param_var = param_var->next;
      }
    }

    /* ==== Prologue ==== */

    /* Allocate local variables */
    for (Obj *local = fn->locals; local; local = local->next) {
      /* C Convention: align arrays >= 16 bytes to 16 for SSE-friendly layout */
      if (local->ty->kind == TY_ARRAY && local->ty->size >= 16)
        local->align = MAX(16, local->align);

      // Preserve object-specific alignment without modifying shared types
      if (local->align > local->ty->align) {
        local->ty = copy_type(local->ty);
        local->ty->align = local->align;
      }

      local->llvm = gen_alloca(local->ty, gen_inum(ty_usize, 0));
    }

    // [https://www.sigbus.info/n1570#5.1.2.2.3p1] The C spec defines
    // a special rule for the main function. Reaching the end of the
    // main function is equivalent to returning 0, even though the
    // behavior is undefined for the other functions.
    if (strcmp(symbol, "main") == 0)
      gen_store(ret_ty, gen_inum(ret_ty, 0), fn->retvar);

    /* Generate stores for parameters */
    count_t pssa = 0;
    for (Obj *param = fn->params; param; param = param->next)
      gen_store_param(pssa++, param->ty, param, param->llvm);

    /* ==== BODY ==== */
    /* Generate LLVM IR AST */
    if (fn->body)
      gen_stmt(fn->body, true);
    // Return label receive the last SSA
    gen_label(fn_label_ret);

    /* ==== Epilogue ==== */
    // TODO: Defers
    if (ret_ty->kind != TY_VOID)
      gen_load(ret_ty, fn->retvar);

    /* Reset SSA indexes.
    * > Note that if the first instruction is a label,
    *   then ssa shall start at 0: instead of 1:
    *   (if there was no params) */
    fn->llvm = ll_head.next; /* Skip dummy head */
    if (fn->llvm && fn->llvm->kind != LL_LABEL)
      new_ssa;

    /* Enumerate instructions before emitting */
    for (LLVM *ll = fn->llvm; ll; ll = ll->next) {
      if (is_assignable_ll(ll)) {
        ll->ssa = new_ssa;
        /* Propagate ssa to label */
        if (ll->kind == LL_LABEL)
          ll->label->ssa = ll->ssa;
      }
    }
  }
}

static void emit_text(Obj *prog) {
  for (Obj *fn = prog; fn; fn = fn->next) {
    if (!fn->is_function || is_builtin_fn(fn))
      continue;

    // No code is emitted for "static inline" functions
    // if no one is referencing them.
    if (!fn->is_live)
    skip_emitfn:
      continue;

    if (!fn->is_definition) {
      // If this is a forward declaration instead of an
      // extern function, we don't need to emit anything.
      const char *fnsym = get_symbol(fn);
      for (Obj *fw = fn->next; fw; fw = fw->next) {
        if (!strcmp(fnsym, get_symbol(fw)))
          goto skip_emitfn;
      }
      // If is not a forward declaration, emit a declaration
      // normally, because this is an extern function.
    }

    const char *symbol = get_symbol(fn);
    Type *ret_ty = fn->ty->sret_ty ? ty_void : fn->ty->return_ty;
    const char *ll_ret_ty = (ret_ty == ty_void) ? "void" : llvm_type(ret_ty);

    /* ==== Function header ==== */
    if (!fn->is_definition) {
      emitf("declare");
    } else {
      emitf("define");
      if (fn->is_static)
        emitf(" internal");
      else
        emitf(" dso_local");
    }

    count_t attr_num = 0; // TODO: emit attributes
    emitf(" %s @%s(", ll_ret_ty, symbol);

    /* Emit arguments */
    ssa_id = 0;

    // A buffer for a struct/union return value is passed
    // as the hidden first parameter.
    if (fn->ty->sret_ty) {
      const char *llvmty_sret = llvm_type(fn->ty->sret_ty);
      emitf("%s* noalias sret(%s) align %d %%%ld",
            llvmty_sret, llvmty_sret,
            fn->ty->sret_ty->align, new_ssa);
    }

    for (Type *param = fn->ty->params; param; param = param->next) {
      if (param != fn->ty->params)
        emitf(", ");
      emitf("%s%s %%%ld", llvm_type(param), is_noundef(param) ? " noundef" : "",
            new_ssa);
    }

    emitf(") #%ld", attr_num);

    if (fn->is_definition) {
      emitfln(" {");
    } else {
      /* If is fndecl, stop here */
      emitln;
      emitln;
      continue;
    }

    /* ==== BODY ==== */
    LLVM *ll_body = fn->llvm;
    count_t last_ssa;
    while (ll_body) {
      emit_llvm(ll_body);
      last_ssa = ll_body->ssa;
      ll_body = ll_body->next;
    }

    /* ==== Epilogue ==== */
    // TODO: Defers
    if (ret_ty->kind == TY_VOID)
      emitf("  ret void");
    else
      emitf("  ret %s %%%ld", llvm_type(ret_ty), last_ssa);
    emitln;

    emitc('}');
    emitln;
    emitln;
  }
}

void codegen(Obj *prog, FILE *out) {
  output_file = out;

  char *mtriple = "x86_64-pc-linux-gnu";
  char *dlayout_mangle = "m:e";
  char *dlayout_processor = "p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128";

  /* LLVM TEST */
  File **files = get_input_files();
  assert(files[0]); // Must have at least one input file
  char *filename = files[0]->name;
  emitfln("; ModuleID = '%s'", filename);
  emitfln("source_filename = \"%s\"", filename);
  emitfln("target datalayout = \"e-%s-%s\"", dlayout_mangle, dlayout_processor);
  emitfln("target triple = \"%s\"", mtriple);
  emitln;

  llvmty_usize = llvm_type(ty_usize);

  _is_reachable_code = true;
  gen_text(prog);

  emit_union_structs_decl();
  emitln;

  emit_data(prog);
  emitln;

  emit_text(prog);
}
