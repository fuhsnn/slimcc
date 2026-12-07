#include "test.h"

#if 0
7
#endif

#define AAA
#define MACRO_WITH_DEFINED_INSIDE   (defined(AAA) && !defined(BBB))

#if MACRO_WITH_DEFINED_INSIDE
#else
#error
#endif

#define CAT(x,y) x ## y
//SREJ CAT(/,/)

int main(void) {
#define H(...) #__VA_ARGS__
#define STR(x) H(x)

#define M1(X) H(X) H(X)
  ASSERT(0, strcmp("00", M1(__COUNTER__)) );

#define M2(A,B,...) H(__VA_OPT__(A##B))
  ASSERT(0, strcmp("XY", M2(X,Y,z)) );

#define M3(A,B,...) #__VA_OPT__(A##B)
  ASSERT(0, strcmp("XY", M3(X,Y,z)) );

#define EXPAND_PASTE(x,y) x + x##y
#define i 5
  ASSERT(107, ({ int i3=100; EXPAND_PASTE(1+i,3); }));
#undef i

#define M4(A,...) H((A,##__VA_ARGS__))
  ASSERT(0, strcmp("(X,)",  M4(X,) ));

#define M5(x,...) b ## __VA_OPT__(x)
  ASSERT(0, strcmp("bbz", STR(M5(M5(z,a),b)) ));

#define hash_hash # ## #
#define join(c, d) STR(c hash_hash d)
  ASSERT(0, strcmp("x ## y", join(x,y) ));

#define PRAG "bar"
#define Nested_Pragma _Pragma("foo") _Pragma(PRAG)
  ASSERT(0, strcmp("_Pragma(\"foo\") _Pragma(\"bar\")", STR(Nested_Pragma)));

#line 1
  int line1 = __LINE__;
#line 2
  int line23 = __\
LINE__;
#line 3
  int line4 = \
__LINE__;
#line 4
  int line\
7\
=\
__LINE__;

  ASSERT(1, line1);
  ASSERT(1, line23 == 2 || line23 == 3);
  ASSERT(4, line4);
  ASSERT(7, line7);

  #define AB(x,y) x##y
  ASSERT(0, strcmp("AB(c,d)", STR(AB(A,B(c,d)))));
  ASSERT(0, strcmp("AB(c,d)", STR(AB(,AB(c,d)))));

  #define ABC(x,y,z) x##y##z
  ASSERT(0, strcmp("ABC(d,e,f)", STR(ABC(A,B,C(d,e,f)))));
  ASSERT(0, strcmp("ABC(d,e,f)", STR(ABC(A,,BC(d,e,f)))));
  ASSERT(0, strcmp("ABC(d,e,f)", STR(ABC(,A,BC(d,e,f)))));
  ASSERT(0, strcmp("ABC(d,e,f)", STR(ABC(,,ABC(d,e,f)))));

#ifdef NOTCLANG
  #define GNU_COMMA_DUPE_HASH2(...) x,####__VA_ARGS__
  ASSERT(0, strcmp("x,y", STR(GNU_COMMA_DUPE_HASH2(y))));
#endif

  printf("OK\n");
}
