testcc=$1
refcc=$2

tmp=`mktemp -d /tmp/testcc-test-XXXXXX`
trap 'rm -rf $tmp' INT TERM HUP EXIT

check() {
    if [ $? -eq 0 ]; then
        echo "testing $1 ... passed"
    else
        echo "testing $1 ... failed"
        exit 1
    fi
}

# -o
rm -f $tmp/out
echo > $tmp/empty.c
$testcc -c -o $tmp/out $tmp/empty.c
[ -f $tmp/out ]
check -o

# -S
echo 'int main() {}' | $testcc -S -o- -xc - | grep -q 'main'
check -S

# Default output file
rm -f $tmp/out.o $tmp/out.s
echo 'int main() {}' > $tmp/out.c
(cd $tmp; $testcc -c out.c)
[ -f $tmp/out.o ]
check 'default output file'

(cd $tmp; $testcc -c -S out.c)
[ -f $tmp/out.s ]
check 'default output file'

# Multiple input files
rm -f $tmp/foo.o $tmp/bar.o
echo 'int x;' > $tmp/foo.c
echo 'int y;' > $tmp/bar.c
(cd $tmp; $testcc -c $tmp/foo.c $tmp/bar.c)
[ -f $tmp/foo.o ] && [ -f $tmp/bar.o ]
check 'multiple input files'

rm -f $tmp/foo.s $tmp/bar.s
echo 'int x;' > $tmp/foo.c
echo 'int y;' > $tmp/bar.c
(cd $tmp; $testcc -c -S $tmp/foo.c $tmp/bar.c)
[ -f $tmp/foo.s ] && [ -f $tmp/bar.s ]
check 'multiple input files'

# Run linker
rm -f $tmp/foo
echo 'int main() { return 0; }' | $testcc -o $tmp/foo -xc -xc -
$tmp/foo
check linker

rm -f $tmp/foo
echo 'int bar(); int main() { return bar(); }' > $tmp/foo.c
echo 'int bar() { return 42; }' > $tmp/bar.c
$testcc -o $tmp/foo $tmp/foo.c $tmp/bar.c
$tmp/foo
[ "$?" = 42 ]
check linker

# a.out
rm -f $tmp/a.out
echo 'int main() {}' > $tmp/foo.c
(cd $tmp; $testcc foo.c)
[ -f $tmp/a.out ]
check a.out

# -E
echo foo | $testcc -E - | grep -q foo
check -E

echo foo > $tmp/out
echo "#include \"$tmp/out\"" | $testcc -E -xc - | grep -q foo
check -E

echo foo > $tmp/out1
echo "#include \"$tmp/out1\"" | $testcc -E -o $tmp/out2 -xc -
grep -q foo $tmp/out2
check '-E and -o'

# -I
mkdir $tmp/dir
echo foo > $tmp/dir/i-option-test
echo "#include \"i-option-test\"" | $testcc -I$tmp/dir -E -xc - | grep -q foo
check -I

echo "#include \"i-option-test\"" | $testcc -I $tmp/dir -E -xc - | grep -q foo
check -I

# pragma once
printf "#pragma once\n#ifdef A\n#error\n#endif\n#define A\n" > $tmp/inc.h
printf "#include \"inc.h\"\n#include \"inc.h\"" | $testcc -xc - -E -I$tmp -o/dev/null
check "pragma once"

# -D
echo foo | $testcc -Dfoo -E -xc - | grep -q 1
check -D

# -D
echo foo | $testcc -Dfoo=bar -E -xc - | grep -q bar
check -D

# -D
echo foo | $testcc -D'foo=bar//' -E -xc - | grep -q ^bar$
check -D

# -U
echo foo | $testcc -Dfoo=bar -Ufoo -E -xc - | grep -q foo
check -U

# BOM marker
rm -f $tmp/foo
printf 'int printf(const char *,...);\nint main(){printf("%%c%%c%%cint i;\\n",0xEF,0xBB,0xBF);}\n' | $testcc -xc - -o $tmp/foo
$tmp/foo | $testcc -S -o/dev/null -xc -
check 'BOM marker'

# Inline functions
echo 'inline void foo() {}' > $tmp/inline1.c
echo 'inline void foo() {}' > $tmp/inline2.c
echo 'int main() { return 0; }' > $tmp/inline3.c
$testcc -o /dev/null $tmp/inline1.c $tmp/inline2.c $tmp/inline3.c
check inline

echo 'extern inline void foo() {}' > $tmp/inline1.c
echo 'int foo(); int main() { foo(); }' > $tmp/inline2.c
$testcc -o /dev/null $tmp/inline1.c $tmp/inline2.c
check inline

echo 'static inline void fn1() {}' | $testcc -o- -S -xc - | (! grep -q 'fn1')
check inline

echo 'static inline void fn1() {} void foo() { fn1(); }' | $testcc -o- -S -xc - | grep -q 'fn1'
check inline

echo 'static inline void fn1() {} static inline void fn2() { fn1(); } void foo() { fn1(); }' | $testcc -o- -S -xc - | grep -q 'fn1'
check inline

echo 'static inline void fn1() {} static inline void fn2() { fn1(); } void foo() { fn1(); }' | $testcc -o- -S -xc - | (! grep -q 'fn2')
check inline

echo 'static inline void fn1() {} static inline void fn2() { fn1(); } void foo() { fn2(); }' | $testcc -o- -S -xc - | grep -q 'fn1'
check inline

echo 'static inline void fn1() {} static inline void fn2() { fn1(); } void foo() { fn2(); }' | $testcc -o- -S -xc - | grep -q 'fn2'
check inline

echo 'static inline void fn2(); static inline void fn1() { fn2(); } static inline void fn2() { fn1(); } void foo() {}' | $testcc -o- -S -xc - | (! grep -q 'fn1')
check inline

echo 'static inline void fn2(); static inline void fn1() { fn2(); } static inline void fn2() { fn1(); } void foo() {}' | $testcc -o- -S -xc - | (! grep -q 'fn2')
check inline

echo 'static inline void fn2(); static inline void fn1() { fn2(); } static inline void fn2() { fn1(); } void foo() { fn1(); }' | $testcc -o- -S -xc - | grep -q 'fn1'
check inline

echo 'static inline void fn2(); static inline void fn1() { fn2(); } static inline void fn2() { fn1(); } void foo() { fn1(); }' | $testcc -o- -S -xc - | grep -q 'fn2'
check inline

echo 'static inline void fn2(); static inline void fn1() { fn2(); } static inline void fn2() { fn1(); } void foo() { fn2(); }' | $testcc -o- -S -xc - | grep -q 'fn1'
check inline

echo 'static inline void fn2(); static inline void fn1() { fn2(); } static inline void fn2() { fn1(); } void foo() { fn2(); }' | $testcc -o- -S -xc - | grep -q 'fn2'
check inline

# -isystem
mkdir -p $tmp/dir1 $tmp/dir2 $tmp/dir3
cat << EOF > $tmp/dir1/indir.h
#include "../dir2/is_sys1.h"
#include "../dir3/not_sys1.h"
#include "../dir3/not_sys2.h"
#include "is_sys2.h"
EOF
cat << EOF > $tmp/foo.c
#include "empty1.h"
#include "empty2.h"
#include "not_sys1.h"
#include "indir.h"
#include "not_sys2.h"
EOF
touch $tmp/dir1/empty1.h
touch $tmp/dir2/is_sys1.h
touch $tmp/dir3/is_sys2.h
touch $tmp/dir3/empty2.h
touch $tmp/dir3/not_sys1.h
touch $tmp/dir3/not_sys2.h
$testcc $tmp/foo.c -isystem $tmp/dir1 -I $tmp/dir3 -MM > $tmp/isystem
  grep -q 'foo.o:'   $tmp/isystem &&
! grep -q 'empty1'   $tmp/isystem &&
  grep -q 'empty2'   $tmp/isystem &&
! grep -q 'is_sys1'  $tmp/isystem &&
! grep -q 'is_sys2'  $tmp/isystem &&
  grep -q 'not_sys1' $tmp/isystem &&
  grep -q 'not_sys2' $tmp/isystem
check -isystem

# -idirafter
mkdir -p $tmp/dir1 $tmp/dir2 $tmp/dir3
echo foo > $tmp/dir1/idirafter
echo bar > $tmp/dir2/idirafter
echo "#include \"idirafter\"" | $testcc -I$tmp/dir1 -I$tmp/dir2 -E -xc - | grep -q foo
check -idirafter
echo "#include \"idirafter\"" | $testcc -idirafter $tmp/dir1 -I$tmp/dir2 -E -xc - | grep -q bar
check -idirafter
echo "#include \"idirafter\"" | $testcc -idirafter $tmp/dir1 -I$tmp/dir3 -E -xc - | grep -q foo
check -idirafter

# #include_next
mkdir -p $tmp/next1 $tmp/next2 $tmp/next3
echo '#include "file1.h"'      >  $tmp/file.c
echo '#include <stddef.h>'     >  $tmp/next1/file1.h
echo '#include_next "file1.h"' >> $tmp/next1/file1.h
echo '#include_next "file2.h"' >  $tmp/next2/file1.h
echo 'foo'                     >  $tmp/next3/file2.h
$testcc -I$tmp/next1 -I$tmp/next2 -I$tmp/next3 -Iinclude -E $tmp/file.c | grep -q foo
check '#include_next'

rm -f $tmp/inc.h
mkdir -p $tmp/inc $tmp/sys $tmp/dir
printf '"A"\n#include_next "inc.h"\n' > $tmp/inc/inc.h
printf '"B"\n#include_next "inc.h"\n' > $tmp/sys/inc.h
printf '"C"\n'                        > $tmp/dir/inc.h
cat << EOF > $tmp/foo.c
extern int strcmp(const char*, const char*);
int main() {
  return strcmp("ABC",
#include "inc.h"
  );
}
EOF
$testcc $tmp/foo.c -o $tmp/foo -I $tmp/sys -idirafter $tmp/dir -isystem $tmp/sys -I $tmp/inc && $tmp/foo &&
$testcc $tmp/foo.c -o $tmp/foo -idirafter $tmp/dir -I $tmp/sys -isystem $tmp/sys -I $tmp/inc && $tmp/foo &&
$testcc $tmp/foo.c -o $tmp/foo -idirafter $tmp/dir -isystem $tmp/sys -I $tmp/sys -I $tmp/inc && $tmp/foo &&
$testcc $tmp/foo.c -o $tmp/foo -idirafter $tmp/dir -isystem $tmp/sys -I $tmp/inc -I $tmp/sys && $tmp/foo
check '#include_next + -isystem -idirafter'

# -fcommon
echo 'int foo;' | $testcc -fcommon -S -o- -xc - | grep '\.comm' | grep -q 'foo'
check '-fcommon'

echo 'int var; int main(void) { return var; }' > $tmp/foo.c
echo 'int var = 3;' > $tmp/bar.c
$testcc -fcommon $tmp/foo.c $tmp/bar.c -o $tmp/foo
$tmp/foo
[ "$?" = 3 ]
check '-fcommon'

# -fno-common
echo 'int foo;' | $testcc -fno-common -S -o- -xc - | (! grep -q '\.comm')
check '-fno-common'

# -fsigned-char
echo '_Static_assert( (char)-1 == (signed char)-1, "");' | $testcc -xc - -S -o/dev/null -fsigned-char
check '-fsigned-char'

echo '_Static_assert( (char)-1 == (unsigned char)-1, "");' | $testcc -xc - -S -o/dev/null -funsigned-char
check '-funsigned-char'

echo "_Static_assert('\\x80' == -128,\"\");" | $testcc -xc - -S -o/dev/null -fsigned-char
check '-fsigned-char'

echo "_Static_assert('\\x80' == 128,\"\");" | $testcc -xc - -S -o/dev/null -funsigned-char
check '-funsigned-char'

# -ffunction-sections
echo 'void fn1() {}' | $testcc -xc - -S -o- -ffunction-sections | grep '\.text\.' | grep -q 'fn1'
check '-ffunction-sections'

# -fdata-sections
echo 'int var = 1;' | $testcc -xc - -S -o- -fdata-sections | grep '\.data\.' | grep -q 'var'
check '-fdata-sections'
echo 'void fn(void){static int var [[gnu::used]];}' | $testcc -xc - -S -o- -fdata-sections | grep -q '\.bss\.'
check '-fdata-sections'

# -include
echo foo > $tmp/foo.h
echo bar | $testcc -include $tmp/foo.h -xc - -E -P -o $tmp/out
printf 'foo\nbar\n' | diff - $tmp/out
check -include
echo NULL | $testcc -Iinclude -include stdio.h -E -o- -xc - | grep -q 0
check -include

# -imacros
cat << EOF > $tmp/foo.h
JUNK
#define FOO int
FOO
float
EOF
echo 'FOO main(){}' | $testcc -xc - -imacros $tmp/foo.h -o/dev/null
check -imacros

cat << EOF > $tmp/foo.h
#pragma once

#ifndef A
# define A B
#else
# undef A
# define A C
#endif
EOF
echo A | $testcc -xc - -E -imacros $tmp/foo.h -imacros $tmp/foo.h | grep -q ^B$
check '-imacros #pragma once'

cat << EOF > $tmp/foo.h
P

#ifndef X
# define X Y
#else
# undef X
# define X Z
#endif
EOF
echo X | $testcc -xc - -E -include $tmp/foo.h -include $tmp/foo.h -DP='_Pragma("once")' | grep -q ^Y$
check '-include _Pragma once'

# -x
echo 'int x;' | $testcc -c -xc -o $tmp/foo.o -
check -xc
echo 'x:' | $testcc -c -x assembler -o $tmp/foo.o -
check '-x assembler'

echo 'int x;' > $tmp/foo.c
$testcc -c -x assembler -x none -o $tmp/foo.o $tmp/foo.c
check '-x none'

$testcc -E -xassembler-with-cpp - << EOF | grep -q '^.OO foo.bar OO.$'
#define P(x,y,z) x##y##z
#define foobar OO
P(.,foo,bar) P(foo,.,bar) P(foo,bar,.)
EOF
check '-x assembler-with-cpp -E'

$testcc -E -xassembler-with-cpp - << EOF | grep -q '^".OO" "foo.bar" "OO."$'
#define S2(x) #x
#define S(x) S2(x)
#define P(x,y,z) x##y##z
#define foobar OO
S(P(.,foo,bar)) S(P(foo,.,bar)) S(P(foo,bar,.))
EOF
check '-x assembler-with-cpp -E'

$testcc -E -xassembler-with-cpp - << EOF | grep -q '^"//"$'
#define S2(x) #x
#define S(x) S2(x)
#define P(x,y) x##y
S(P(/,/))
EOF
check '-x assembler-with-cpp -E'

echo '"a  b"  c  d "e  f  g' | $testcc -x assembler-with-cpp - -E -P | grep -q '"a  b" c d "e  f  g' &&
echo "'a  b'  c  d 'e  f  g" | $testcc -x assembler-with-cpp - -E -P | grep -q "'a  b' c d 'e  f  g"
check '-x assembler-with-cpp -E'

echo '#"a  b"  c  d "e  f  g' | $testcc -x assembler-with-cpp - -E -P | grep -q '#"a  b" c d "e  f  g' &&
echo "#'a  b'  c  d 'e  f  g" | $testcc -x assembler-with-cpp - -E -P | grep -q "#'a  b' c d 'e  f  g"
check '-x assembler-with-cpp -E'

# .a file
echo 'void foo() {}' | $testcc -c -xc -o $tmp/foo.o -
echo 'void bar() {}' | $testcc -c -xc -o $tmp/bar.o -
ar rcs $tmp/foo.a $tmp/foo.o $tmp/bar.o
echo 'void foo(); void bar(); int main() { foo(); bar(); }' > $tmp/main.c
$testcc -o $tmp/foo $tmp/main.c $tmp/foo.a
check '.a'

# -M
echo '#include "out2.h"' > $tmp/out.c
echo '#include "out3.h"' >> $tmp/out.c
touch $tmp/out2.h $tmp/out3.h
$testcc -M -I$tmp $tmp/out.c > $tmp/m
grep -q '^out\.o:' $tmp/m &&
grep -q 'out\.c' $tmp/m &&
grep -q 'out2\.h' $tmp/m &&
grep -q 'out3\.h' $tmp/m
check -M

# -MF
$testcc -MF $tmp/mf -M -I$tmp $tmp/out.c
diff $tmp/m $tmp/mf
check -MF

# -MP
$testcc -MF $tmp/mp -MP -M -I$tmp $tmp/out.c
grep -q '^out\.o:' $tmp/mp &&
grep -q '^.*/out\.c' $tmp/mp &&
(! grep -q '^.*/out\.c:' $tmp/mp) &&
grep -q '^.*/out2\.h:' $tmp/mp &&
grep -q '^.*/out3\.h:' $tmp/mp
check -MP

# -MT
$testcc -MT foo -M -I$tmp $tmp/out.c | grep -q '^foo:'
check -MT
$testcc -MT foo -MT bar -M -I$tmp $tmp/out.c | grep -q '^foo bar:'
check -MT

# -MD
echo '#include "out2.h"' > $tmp/md2.c
echo '#include "out3.h"' > $tmp/md3.c
(cd $tmp; $testcc -c -MD -I. md2.c md3.c)
grep -q '^md2\.o:' $tmp/md2.d &&
grep -q 'md2\.c' $tmp/md2.d &&
grep -q 'out2\.h' $tmp/md2.d
check -MD

grep -q '^md3\.o:' $tmp/md3.d &&
grep -q 'md3\.c' $tmp/md3.d &&
grep -q 'out3\.h' $tmp/md3.d
check -MD

(cd $tmp; $testcc -c -MD -MF $tmp/md-mf.d -I. md2.c)
grep -q '^md2\.o:' $tmp/md-mf.d &&
grep -q 'md2\.c' $tmp/md-mf.d &&
grep -q 'out2\.h' $tmp/md-mf.d
check '-MD -MF'

(cd $tmp; $testcc -c -MD -MF $tmp/md-mf.d -I. md3.c -o out.o)
grep -q '^out\.o:' $tmp/md-mf.d &&
grep -q 'md3\.c' $tmp/md-mf.d &&
grep -q 'out3\.h' $tmp/md-mf.d
check '-MD -MF -o'

echo '#include "miss_h"' > $tmp/foo.c
(cd $tmp && $testcc foo.c -include miss_i -imacros miss_m -MM -MG -MP -MF mg)
grep -q '^foo\.o:' $tmp/mg &&
grep -q ' foo\.c ' $tmp/mg &&
grep -q ' miss_m ' $tmp/mg &&
grep -q ' miss_i ' $tmp/mg &&
grep -q ' miss_h$' $tmp/mg &&
grep -q '^miss_m:$' $tmp/mg &&
grep -q '^miss_i:$' $tmp/mg &&
grep -q '^miss_h:$' $tmp/mg
check '-MG -MP'

echo 'extern int bar; int foo() { return bar; }' > $tmp/foo.c
echo 'int foo(); int bar=3; int main() { foo(); }' > $tmp/bar.c

test_exec() {
    $testcc $1 -o $tmp/foo $tmp/foo.c $tmp/bar.c
    check "$1 build"
    $tmp/foo
    check "$1 exec"
}

# -static / -pie
test_exec '-static'

test_exec '-fPIE -pie'

test_exec '-fno-PIE -no-pie'

# -L
$testcc -fPIC -shared -o $tmp/libfoobar.so $tmp/foo.c
$testcc -o $tmp/foo $tmp/bar.c -L$tmp -lfoobar
check -L

# -Wl,
echo 'void foo() {}' | $testcc -c -o $tmp/foo.o -xc -
echo 'void foo() {}' | $testcc -c -o $tmp/bar.o -xc -
echo 'int main() {}' | $testcc -c -o $tmp/baz.o -xc -
$testcc -Wl,-z,muldefs,--gc-sections -o $tmp/foo $tmp/foo.o $tmp/bar.o $tmp/baz.o
check -Wl,

# -Xlinker
echo 'void foo() {}' | $testcc -c -o $tmp/foo.o -xc -
echo 'void foo() {}' | $testcc -c -o $tmp/bar.o -xc -
echo 'int main() {}' | $testcc -c -o $tmp/baz.o -xc -
$testcc -Xlinker -z -Xlinker muldefs -Xlinker --gc-sections -o $tmp/foo $tmp/foo.o $tmp/bar.o $tmp/baz.o
check -Xlinker

# constructor/destructor attribute
cat << EOF > $tmp/foo.c
int putchar(int);
__attribute__((constructor,destructor(333)))void z(void){putchar('z');}
int main(){putchar('m');}
void x(void)__attribute__((constructor(111)));
void __attribute__((destructor)) x(void){putchar('x');}
EOF
$testcc $tmp/foo.c -o $tmp/foo

if [ `uname` = 'NetBSD' ]; then
  $tmp/foo | grep -q '^xzmzx$'
else
  $tmp/foo | grep -q '^xzmxz$'
fi
check '__attribute__((constructor,destructor))'

echo OK
