#include "test.h"

#define STR2(x) #x
#define STR(x) STR2(x)

#define R1 1 # enddef
#def T1
1
#
enddef
#enddef


#define R2(if, enddef) foo # enddef # if
#def T2(if, enddef)
foo
#
enddef
# if
#enddef


#def NOT_DIRECTIVE1
# if 0
# endif
#enddef
#def NOT_DIRECTIVE2
# if 1
# error
# endif
#enddef
//SREJ NOT_DIRECTIVE1
//SREJ NOT_DIRECTIVE2

int main() {
  ASSERT(0, strcmp(STR(R1), STR(T1)));
  ASSERT(0, strcmp(STR(R2(4,2)), STR(T2(4,2))));

  puts("OK");
}

//SREJ #enddef
//SREJ #def
