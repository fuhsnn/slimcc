#include "slimcc.h"

static int32_t eval_bitint_digit_cnt(int32_t bits, BitBuf *op) {
  int32_t idx = (bits - 1) / 64;

  int clr_shft = 63 - (bits - 1) % 64;
  (&op->as64)[idx] = ((&op->as64)[idx] << clr_shft) >> clr_shft;

  for (; idx >= 0; idx--) {
    uint64_t limb = (&op->as64)[idx];
    if (limb)
      return idx * 64 + (64 - Clz64(limb));
  }
  return 0;
}

static int32_t eval_bitint_ctz(int32_t bits, BitBuf *op) {
  int32_t top = (bits - 1) / 64;

  int clr_shft = 63 - (bits - 1) % 64;
  (&op->as64)[top] = ((&op->as64)[top] << clr_shft) >> clr_shft;

  for (int32_t idx = 0; idx <= top; idx++) {
    uint64_t limb = (&op->as64)[idx];
    if (limb)
      return idx * 64 + Ctz64(limb);
  }
  return bits;
}

bool eval_bitint_overflow(int32_t bits, BitBuf *src, int32_t chk_bits, bool is_unsigned) {
  int32_t idx = (chk_bits - 1) / 64;
  int shft = (chk_bits - 1) % 64;

  int64_t chk = (int64_t)(&src->as64)[idx++] >> shft;
  if (chk != 0)
    if (is_unsigned || chk != -1)
      return true;

  int32_t top = (bits - 1) / 64;
  while (idx <= top)
    if ((&src->as64)[idx++] != chk)
      return true;

  return false;
}

bool eval_bitint_to_bool(int32_t bits, BitBuf *op) {
  int32_t idx = (bits - 1) / 64;

  int clr_shft = 63 - (bits - 1) % 64;
  (&op->as64)[idx] = ((&op->as64)[idx] << clr_shft) >> clr_shft;

  while (idx >= 0)
    if ((&op->as64)[idx--])
      return true;
  return false;
}

int eval_bitint_cmp(int32_t bits, BitBuf *lh, BitBuf *rh, bool is_unsigned) {
  int32_t idx = (bits - 1) / 64;

  int clr_shft = 63 - (bits - 1) % 64;
  uint64_t signbit = is_unsigned ? 0 : 1ULL << 63;
  uint64_t lv = ((&lh->as64)[idx] << clr_shft) + signbit;
  uint64_t rv = ((&rh->as64)[idx] << clr_shft) + signbit;

  for (;;) {
    if (lv > rv)
      return 2;
    else if (lv < rv)
      return 1;

    if (--idx < 0)
      break;
    lv = (&lh->as64)[idx];
    rv = (&rh->as64)[idx];
  }
  return 0;
}

void eval_bitint_sign_ext(int32_t bits, BitBuf *op, int32_t bits2, bool is_unsigned) {
  int32_t idx = (bits - 1) / 64;

  uint64_t fill = (&op->as64)[idx];
  int shft = bits % 64;
  if (shft) {
    fill <<= 64 - shft;
    if (is_unsigned)
      (&op->as64)[idx] = (uint64_t)fill >> (64 - shft);
    else
      (&op->as64)[idx] = (int64_t)fill >> (64 - shft);
  }
  fill = is_unsigned ? 0 : (int64_t)fill >> 63;

  int32_t top = (bits2 - 1) / 64;
  while (++idx <= top)
    (&op->as64)[idx] = fill;
}

void eval_bitint_neg(int32_t bits, BitBuf *op) {
  int32_t cnt = (bits + 63) / 64;

  uint64_t borrow = 0;
  for (int32_t i = 0; i < cnt; i++) {
    uint64_t tmp;
    borrow = (tmp = (&op->as64)[i] + borrow) < borrow;
    borrow |= ((&op->as64)[i] = 0 - tmp) > 0;
  }
}

void eval_bitint_bitnot(int32_t bits, BitBuf *op) {
  int32_t cnt = (bits + 63) / 64;

  for (int32_t i = 0; i < cnt; i++)
    (&op->as64)[i] = ~(&op->as64)[i];
}

void eval_bitint_bitand(int32_t bits, BitBuf *lh, BitBuf *rh) {
  int32_t cnt = (bits + 63) / 64;

  for (int32_t i = 0; i < cnt; i++)
    (&rh->as64)[i] &= (&lh->as64)[i];
}

void eval_bitint_bitor(int32_t bits, BitBuf *lh, BitBuf *rh) {
  int32_t cnt = (bits + 63) / 64;

  for (int32_t i = 0; i < cnt; i++)
    (&rh->as64)[i] |= (&lh->as64)[i];
}

void eval_bitint_bitxor(int32_t bits, BitBuf *lh, BitBuf *rh) {
  int32_t cnt = (bits + 63) / 64;

  for (int32_t i = 0; i < cnt; i++)
    (&rh->as64)[i] ^= (&lh->as64)[i];
}

void eval_bitint_shl(int32_t bits, BitBuf *src, BitBuf *dst, int32_t amount) {
  if (amount < 0 || amount >= bits)
    return;

  int32_t idx = (bits - 1) / 64;
  int32_t src_idx = idx - amount / 64;
  int32_t shft = amount % 64;

  uint64_t hi = (&src->as64)[src_idx--];
  for (; idx >= 0; idx--) {
    uint64_t lo = src_idx >= 0 ? (&src->as64)[src_idx--] : 0;
    (&dst->as64)[idx] = !shft ? hi : (hi << shft) | (lo >> (64 - shft));
    hi = lo;
  }
}

void eval_bitint_shr(int32_t bits, BitBuf *src, BitBuf *dst, int32_t amount,
                     bool is_unsigned) {
  if (amount < 0 || amount >= bits)
    return;

  int32_t src_idx = amount / 64;
  int32_t src_top = (bits - 1) / 64;
  int32_t top = (bits - 1 - amount) / 64;
  int32_t shft = amount % 64;

  uint64_t lo = (&src->as64)[src_idx++];
  for (int32_t idx = 0; idx <= top; idx++) {
    uint64_t hi = src_idx <= src_top ? (&src->as64)[src_idx++] : 0;
    (&dst->as64)[idx] = !shft ? lo : (hi << (64 - shft)) | (lo >> shft);
    lo = hi;
  }
  eval_bitint_sign_ext(bits - amount, dst, bits, is_unsigned);
}

void *eval_bitint_bitfield_load(int32_t bits, BitBuf *src, BitBuf *dst, int32_t width,
                                int32_t ofs, bool is_unsigned) {
  int32_t sz = (bits + 7) / 8;

  for (int32_t i = 0; i < sz; i++)
    (&dst->as8)[i] = (&src->as8)[i];

  eval_bitint_shl(bits, dst, dst, bits - width - ofs);
  eval_bitint_shr(bits, dst, dst, bits - width, is_unsigned);
  return src;
}

void eval_bitint_bitfield_save(int32_t bits, BitBuf *src, BitBuf *dst, int32_t width,
                               int32_t ofs) {
#ifndef BOOTSTRAP_NO_VLA
  int32_t cnt = (bits + 63) / 64;
  int32_t full_bits = cnt * 64;

  BitBuf mb[cnt], sb[cnt];
  for (int32_t i = 0; i < cnt; i++)
    (&mb->as64)[i] = -1;

  eval_bitint_shl(full_bits, mb, mb, full_bits - width);
  eval_bitint_shl(full_bits, src, sb, full_bits - width);

  eval_bitint_shr(full_bits, mb, mb, full_bits - width - ofs, true);
  eval_bitint_shr(full_bits, sb, sb, full_bits - width - ofs, true);

  eval_bitint_bitnot(full_bits, mb);

  int32_t top = (width + ofs - 1) / 8;

  for (int32_t j = ofs / 8; j <= top; j++)
    (&dst->as8)[j] = ((&dst->as8)[j] & (&mb->as8)[j]) | (&sb->as8)[j];
#endif
}

void eval_bitint_add(int32_t bits, BitBuf *lh, BitBuf *rh) {
  int32_t cnt = (bits + 63) / 64;

  uint64_t carry = 0;
  for (int32_t i = 0; i < cnt; i++) {
    uint64_t tmp;
    carry = (tmp = (&rh->as64)[i] + carry) < carry;
    carry |= ((&rh->as64)[i] = (&lh->as64)[i] + tmp) < tmp;
  }
}

void eval_bitint_sub(int32_t bits, BitBuf *lh, BitBuf *rh) {
  int32_t cnt = (bits + 63) / 64;

  uint64_t borrow = 0;
  for (int32_t i = 0; i < cnt; i++) {
    uint64_t tmp;
    borrow = (tmp = (&rh->as64)[i] + borrow) < borrow;
    borrow |= ((&rh->as64)[i] = (&lh->as64)[i] - tmp) > (&lh->as64)[i];
  }
}

void eval_bitint_mul(int32_t bits, BitBuf *lh, BitBuf *rh) {
#ifndef BOOTSTRAP_NO_VLA
  int32_t cnt = (bits + 31) / 32;

  uint32_t buf[cnt];

  uint64_t accum = 0;
  for (int32_t i = 0; i < cnt; i++) {
    uint64_t ovf_cnt = 0;
    for (int32_t j = 0; j <= i; j++) {
      uint64_t prod = (uint64_t)(&lh->as32)[j] * (&rh->as32)[i - j];
      ovf_cnt += (accum += prod) < prod;
    }
    buf[i] = (uint32_t)accum;
    accum = ovf_cnt << 32 | accum >> 32;
  }
  for (int32_t j = 0; j < cnt; j++)
    (&rh->as32)[j] = buf[j];
#endif
}

static bool eval_bitint_neg2pos(int32_t bits, BitBuf *op) {
  int32_t idx = (bits - 1) / 64;
  int32_t shft = 64 - (bits - idx * 64);

  if ((int64_t)((&op->as64)[idx] << shft) < 0) {
    eval_bitint_neg(bits, op);
    return true;
  }
  return false;
}

void eval_bitint_div(int32_t bits, BitBuf *lh, BitBuf *rh, bool is_unsigned, bool is_div) {
#ifndef BOOTSTRAP_NO_VLA
  int32_t cnt64 = (bits + 63) / 64;

  BitBuf lb[cnt64 + 1];

  for (int32_t i = 0; i < cnt64; i++) {
    (&lb->as64)[i] = (&lh->as64)[i];
    (&lh->as64)[i] = 0;
  }
  (&lb->as64)[cnt64] = 0;

  bool l_neg = is_unsigned ? false : eval_bitint_neg2pos(bits, lb);
  bool r_neg = is_unsigned ? false : eval_bitint_neg2pos(bits, rh);

  int32_t l_fsb = eval_bitint_digit_cnt(bits, lb);
  int32_t r_fsb = eval_bitint_digit_cnt(bits, rh);

  int32_t r_ofs = r_fsb % 32;
  int32_t r_shft = r_ofs ? 32 - r_ofs : 0;
  int32_t ln = (l_fsb + 31) / 32;
  int32_t rn = (r_fsb + 31) / 32;

  if (r_shft) {
    eval_bitint_shl(bits + 64, lb, lb, r_shft);
    eval_bitint_shl(rn * 32, rh, rh, r_shft);
  }

  for (int32_t qi = ln - rn; qi >= 0; qi--) {
    uint32_t quo;
    if ((&lb->as32)[qi + rn] == (&rh->as32)[rn - 1]) {
      quo = -1;
    } else {
      uint64_t top = (uint64_t)(&lb->as32)[qi + rn] << 32 | (&lb->as32)[qi + rn - 1];
      uint64_t q = top / (&rh->as32)[rn - 1];
      uint64_t r = top % (&rh->as32)[rn - 1];

      if (rn > 1) {
        r = r << 32 | (&lb->as32)[qi + rn - 2];
        uint64_t r_inc = (uint64_t)(&rh->as32)[rn - 1] << 32;
        while (r < q * (&rh->as32)[rn - 2]) {
          q -= 1;
          if ((r += r_inc) < r_inc)
            break;
        }
      }
      quo = q;
    }

    uint32_t sub = 0;
    for (int32_t i = 0; i < rn; i++) {
      uint64_t prod = (uint64_t)quo * (&rh->as32)[i];

      uint32_t tmp = (uint32_t)prod + sub;
      sub = (tmp < sub) + ((&lb->as32)[qi + i] < tmp) + (prod >> 32);
      (&lb->as32)[qi + i] -= tmp;
    }

    uint32_t rem = (&lb->as32)[qi + rn] - sub;
    if (rem > (&lb->as32)[qi + rn]) {
      uint64_t carry = 0;
      for (int32_t i = 0; i < rn; i++) {
        uint64_t tmp;
        carry = (tmp = (&rh->as32)[i] + carry) < carry;
        carry |= ((&lb->as32)[qi + i] = (&lb->as32)[qi + i] + tmp) < tmp;
      }
      rem += carry;
      quo -= 1;
    }
    (&lb->as32)[qi + rn] = rem;
    (&lh->as32)[qi] = quo;
  }

  BitBuf *res;
  if (is_div) {
    if (l_neg + r_neg == 1)
      eval_bitint_neg(bits, lh);
    res = lh;
  } else {
    if (r_shft)
      eval_bitint_shr(bits + 64, lb, lb, r_shft, true);
    if (l_neg)
      eval_bitint_neg(bits, lb);
    res = lb;
  }
  for (int32_t j = 0; j < cnt64; j++)
    (&rh->as64)[j] = (&res->as64)[j];
#endif
}

static int eval_bitint_tof_shared(int32_t bits, BitBuf *op, int32_t scale, int32_t mantb,
                                  int32_t *d, int32_t *s, uint64_t *v, bool is_neg) {
  int32_t dig = *d;
  if (dig > scale) {
    feraiseexcept(FE_INEXACT | FE_OVERFLOW);

    int mode = fegetround();
    return 1 + (mode == FE_TONEAREST || mode == (is_neg ? FE_DOWNWARD : FE_UPWARD));
  }

  bool inc = false;
  int32_t span = dig - eval_bitint_ctz(bits, op);
  if (span > mantb + 1) {
    feraiseexcept(FE_INEXACT);

    int mode = fegetround();
    if (mode == FE_TONEAREST) {
      int32_t pos = dig - mantb - 2 + (span == mantb + 2);
      inc = (&op->as64)[pos / 64] & (1ULL << pos % 64);
    } else if (mode == (is_neg ? FE_DOWNWARD : FE_UPWARD)) {
      inc = true;
    }
    span = mantb + 1;
  }

  int32_t idx = (dig - 1) / 64;
  int32_t ofs = span - ((dig - 1) % 64 + 1);

  uint64_t mant = (&op->as64)[idx];
  if (ofs > 0)
    mant = (mant << ofs) | ((&op->as64)[idx - 1] >> (64 - ofs));
  else if (ofs < 0)
    mant = mant >> -ofs;

  if (inc) {
    if (!(++mant << (64 - mantb))) {
      span = 1;
      if (++dig > scale)
        feraiseexcept(FE_OVERFLOW);
      *d = dig;
    }
  }

  *v = mant;
  *s = span;
  return 0;
}

float eval_bitint_tof32(int32_t bits, BitBuf *op, bool is_unsigned) {
  bool is_neg = is_unsigned ? false : eval_bitint_neg2pos(bits, op);

  int32_t dig = eval_bitint_digit_cnt(bits, op);

  if (is_neg) {
    if (dig < 64)
      return -(int64_t)(&op->as64)[0];
  } else {
    if (dig <= 64)
      return (&op->as64)[0];
  }

  union {
    float f;
    int32_t i;
  } u = {.i = (int32_t)is_neg << 31};

  uint64_t mant;
  int32_t span;
  int res = eval_bitint_tof_shared(bits, op, 128, 23, &dig, &span, &mant, is_neg);

  if (res) {
    u.i |= 0x7F800000 - (res == 1);
    return u.f;
  }

  u.i |= ((dig + 126) << 23) | ((mant << (24 - span)) & ((1ULL << 23) - 1));
  return u.f;
}

double eval_bitint_tof64(int32_t bits, BitBuf *op, bool is_unsigned) {
  bool is_neg = is_unsigned ? false : eval_bitint_neg2pos(bits, op);

  int32_t dig = eval_bitint_digit_cnt(bits, op);

  if (is_neg) {
    if (dig < 64)
      return -(int64_t)(&op->as64)[0];
  } else {
    if (dig <= 64)
      return (&op->as64)[0];
  }

  union {
    double f;
    int64_t i;
  } u = {.i = (int64_t)is_neg << 63};

  uint64_t mant;
  int32_t span;
  int res = eval_bitint_tof_shared(bits, op, 1024, 52, &dig, &span, &mant, is_neg);

  if (res) {
    u.i |= 0x7FF0000000000000 - (res == 1);
    return u.f;
  }

  u.i |= (((int64_t)dig + 1022) << 52) | (((mant << (53 - span)) & ((1ULL << 52) - 1)));
  return u.f;
}

long_double_t eval_bitint_tof80(int32_t bits, BitBuf *op, bool is_unsigned) {
  bool is_neg = is_unsigned ? false : eval_bitint_neg2pos(bits, op);

  int32_t dig = eval_bitint_digit_cnt(bits, op);

  if (is_neg) {
    if (dig < 64)
      return -(int64_t)(&op->as64)[0];
  } else {
    if (dig <= 64)
      return (&op->as64)[0];
  }

  union {
    struct {
      uint64_t lo;
      uint64_t hi;
    } i;
    long_double_t f;
  } u = {.i = {.lo = 0x8000000000000000, .hi = is_neg << 15}};

  uint64_t mant;
  int32_t span;
  int res = eval_bitint_tof_shared(bits, op, 16384, 63, &dig, &span, &mant, is_neg);

  if (res) {
    u.i.lo |= 0ULL - (res == 1);
    u.i.hi |= 0x7FFF - (res == 1);
    return u.f;
  }

  u.i.lo |= mant << (64 - span);
  u.i.hi |= dig + 16382;
  return u.f;
}

static bool eval_bitint_fromf_s1(int32_t bits, int32_t *mantd, int32_t expo,
                                 int32_t scale, bool is_neg, bool is_unsigned) {
  int32_t dig = expo - scale + 2;
  if (dig < 1) {
    feraiseexcept(FE_INEXACT);
    return true;
  }
  if (dig > scale || (is_unsigned ? (is_neg || dig > bits) : (dig > bits - 1))) {
    feraiseexcept(FE_INVALID);
    return true;
  }
  *mantd = dig - 1;
  return false;
}

static void eval_bitint_fromf_s2(int32_t bits, BitBuf *dst, uint64_t mant, int32_t mantb,
                                 int32_t mantd, bool is_neg) {
  uint64_t fill = mant | (1ULL << mantb);

  int32_t trunc = mantb - mantd;
  if (trunc > 0)
    if (fill << (64 - trunc))
      feraiseexcept(FE_INEXACT);

  int32_t idx = mantd / 64;
  int32_t ofs = mantd % 64 - mantb;
  (&dst->as64)[idx] = ofs > 0 ? fill << ofs : fill >> -ofs;
  if (ofs < 0 && idx > 0)
    (&dst->as64)[idx - 1] = fill << (64 + ofs);

  if (is_neg)
    eval_bitint_neg(bits, dst);
}

void eval_bitint_fromf32(int32_t bits, BitBuf *dst, bool is_unsigned, float val) {
  int32_t cnt = (bits + 63) / 64;

  for (int32_t i = 0; i < cnt; i++)
    (&dst->as64)[i] = 0;

  if (!val)
    return;

  union {
    uint32_t i;
    float f;
  } u = {.f = val};

  bool is_neg = u.i >> 31;
  int32_t mantd;
  if (eval_bitint_fromf_s1(bits, &mantd, u.i >> 23 & 255, 128, is_neg, is_unsigned))
    return;
  eval_bitint_fromf_s2(bits, dst, u.i & ((1ULL << 23) - 1), 23, mantd, is_neg);
}

void eval_bitint_fromf64(int32_t bits, BitBuf *dst, bool is_unsigned, double val) {
  int32_t cnt = (bits + 63) / 64;

  for (int32_t i = 0; i < cnt; i++)
    (&dst->as64)[i] = 0;

  if (!val)
    return;

  union {
    uint64_t i;
    double f;
  } u = {.f = val};

  bool is_neg = u.i >> 63;
  int32_t mantd;
  if (eval_bitint_fromf_s1(bits, &mantd, u.i >> 52 & 2047, 1024, is_neg, is_unsigned))
    return;
  eval_bitint_fromf_s2(bits, dst, u.i & ((1ULL << 52) - 1), 52, mantd, is_neg);
}

void eval_bitint_fromf80(int32_t bits, BitBuf *dst, bool is_unsigned, long_double_t val) {
  int32_t cnt = (bits + 63) / 64;

  for (int32_t i = 0; i < cnt; i++)
    (&dst->as64)[i] = 0;

  if (!val)
    return;

  union {
    long_double_t f;
    struct {
      uint64_t lo;
      uint64_t hi;
    } i;
  } u = {.f = val};

  bool is_neg = u.i.hi >> 15 & 1;
  int32_t mantd;
  if (eval_bitint_fromf_s1(bits, &mantd, u.i.hi & 32767, 16384, is_neg, is_unsigned))
    return;
  eval_bitint_fromf_s2(bits, dst, u.i.lo & ((1ULL << 63) - 1), 63, mantd, is_neg);
}
