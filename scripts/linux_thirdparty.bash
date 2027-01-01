set -eu
set -o pipefail

if [ "$CC" = /work/slimcc/slimcc ]; then
 is_CI=
 SRC_DIR=`dirname $CC`
 MUON=muon
fi

if `sed --version 2>/dev/null | grep -q 'GNU sed'`; then
  GSED=sed
else
  GSED=gsed
fi

test_ag() {
 git_fetch https://github.com/aswild/the_silver_searcher 7b571a8a94d0e22a06e3313cb0d9672b416fb2c1 ag
 sh autogen.sh
 ./configure && make test
}

test_apexmarkdown() {
 github_clone ApexMarkdown apex v1.1.65
 cmake_init
 make VERBOSE=1
 ctest --verbose > test.log || true
 cat test.log | grep Results | grep '0;31m5 failed' || (cat test.log | grep Results; false)
}

test_apk() {
 github_tar alpinelinux apk-tools v3.0.8
 rm test/user/mkpkg.sh # permission
 muon_init -Dpython=disabled -Dhelp=enabled -Dlua_bin=luajit
 muon_build
 muon_test
}

test_argtable3() {
 github_tar argtable argtable3 v3.3.1
 cmake_init
 make && ctest
}

test_asn1c() {
 github_tar vlm asn1c v0.9.29
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_bash() {
 url_tar https://ftpmirror.gnu.org/gnu/bash/bash-5.3.tar.gz bash
 fix_and_configure
 make test
}

test_bcgh() {
 git_fetch https://github.com/gavinhoward/bc b4adae35e48df3cd530bdf7a877bfd339e357f12 bcgh
 ./configure
 make && make test_serial
}

test_bearssl() {
 url_tar https://bearssl.org/bearssl-0.6.tar.gz bearssl
 make CC=$CC LDDLL=$CC LD=$CC
 build/testcrypto all
 build/testx509
}

test_bfs() {
 github_tar tavianator bfs 4.1.7
 ./configure
 make check
}

test_binn() {
 git_fetch https://github.com/liteserver/binn 3d7f0e87ec529e1a77b0d8436379a2dedbe1ecfa binn
 make test
}

test_binutils() {
 shared_binutils

 (cd ld/testsuite && find . -name '*.c' -exec sed -i 's|^#pragma weak.*|__attribute__((weak))|g' {} +)
 sed -i 's|\[at_least_gcc_version 5 1\]|1|g' ld/testsuite/ld-elf/linux-x86.exp
 sed -i 's|__builtin_abort ();|{void abort();abort();}|g' ld/testsuite/ld-x86-64/plt-main3.c
 sed -i 's|__builtin_abort ();|{void abort();abort();}|g' ld/testsuite/ld-x86-64/plt-main4.c
 # tests depend on printf() being converted to puts
 sed -i 's|printf (\"PASS\\n\")|puts(\"PASS\")|g' ld/testsuite/ld-elf/pr25617-1a.c
 # tests depend on asm name NOT being double quoted (which we always do)
 sed -i 's|(long) &size_of_bar|({long v;__asm(\"lea bar@SIZE(%%rip),%0\":\"=r\"(v)); v;})|g' ld/testsuite/ld-size/size-7a.c
 sed -i 's|(long) &size_of_bar|({long v;__asm(\"lea bar@SIZE(%%rip),%0\":\"=r\"(v)); v;})|g' ld/testsuite/ld-size/size-8a.c
 # tests depend on -fasynchronous-unwind-tables
 sed -i 's|3f|..|g' ld/testsuite/ld-x86-64/plt-main-ibt.dd
 # tests depend on GCC's instruction selection behavior
 sed -i 's|{error_output \"pr22001-1b.err\"}||g' ld/testsuite/ld-x86-64/x86-64.exp
 # tests depend on debug info
 rm ld/testsuite/ld-elf/compress.exp
 rm binutils/testsuite/binutils-all/addr2line.exp
 replace_line "test_objdump_S" "" binutils/testsuite/binutils-all/objdump.exp
 replace_line "readelf_wi_test" "" binutils/testsuite/binutils-all/readelf.exp
 sed -i 's|beginwarn.c:7:|beginwarn.o:|g' ld/testsuite/ld-elf/shared.exp

 # this one passes '-Bsymbolic' to cc, not sure if intended
 sed -i 's|symbolic \"-Bsymbolic\"|symbolic \"-Wl,-Bsymbolic\"|g' ld/testsuite/ld-shared/shared.exp

 fix_and_configure --disable-gprofng
 make && make check
}

test_binutils_gccverify() {
 shared_binutils

 echo "$CC \"\$@\"" > $PWD/cc
 chmod +x $PWD/cc

 CC=$PWD/cc fix_and_configure --disable-gprofng
 make

 echo "gcc \"\$@\"" > $PWD/cc
 make check
}

test_bison() {
 url_lz https://ftpmirror.gnu.org/gnu/bison/bison-3.8.2.tar.lz bison
 ./configure
 make check
}

test_blake2() {
 git_fetch https://github.com/BLAKE2/BLAKE2 ed1974ea83433eba7b2d95c5dcd9ac33cb847913 blake2
 cd ref
 make CC=$CC check
}

test_blake3() {
 github_tar BLAKE3-team BLAKE3 1.8.9
 sed -i 's|C CXX ASM|C ASM|g' c/CMakeLists.txt
 sed -i 's|#undef IS_X86||g' c/blake3_dispatch.c
 sed -i 's|-fstack-protector-strong||g' c/cmake/BLAKE3/ContinuousIntegration.cmake
 sed -i 's|-fsanitize=address,undefined||g' c/cmake/BLAKE3/ContinuousIntegration.cmake
 sed -i 's|--fresh||g' c/cmake/BLAKE3/ContinuousIntegration.cmake

 cd c/
 cmake_init -DBLAKE3_SIMD_TYPE=none -DBLAKE3_TESTING=ON -DBLAKE3_TESTING_CI=ON
 ctest
}

test_blosc2() {
 github_tar Blosc c-blosc2 v3.10.1
 replace_line "  #elif (defined(__GNUC__) && __GNUC__ >= 4) || defined(__clang__)" "#elif 1" include/blosc2/blosc2-export.h
 replace_line "#ifdef __GNUC__" "#if 1" tests/b2nd/test_b2nd_persistency.c
 replace_line "#ifdef __GNUC__" "#if 1" tests/b2nd/test_b2nd_save.c
 replace_line "#ifdef __GNUC__" "#if 1" tests/b2nd/test_b2nd_save_append.c
 use_stdatomic '#include <stdio.h>' blosc/blosc2.c
 use_stdatomic '#include <stdio.h>' tests/test_shared_pool.c
 sed -i 's|__atomic_compare_exchange_n(&job->giveup_code, &expected, code, false,|atomic_compare_exchange_strong_explicit(\&job->giveup_code,\&expected,code,|g' blosc/blosc2.c
 sed -i 's|__atomic_compare_exchange_n(&job->wait_state, &expected, 1, false,|atomic_compare_exchange_strong_explicit(\&job->wait_state,\&expected,1,|g' blosc/blosc2.c
 sed -i 's|__atomic_compare_exchange_n(&pool->fast_in_use, &expected_free, 1, false,|atomic_compare_exchange_strong_explicit(\&pool->fast_in_use,\&expected_free,1,|g' blosc/blosc2.c
 sed -i 's|__atomic_compare_exchange_n(&pool->fast_remaining, &rem, rem - 1, false,|atomic_compare_exchange_strong_explicit(\&pool->fast_remaining,\&rem,rem-1,|g' blosc/blosc2.c
 sed -i 's|defined(__x86_64__)|0|g' blosc/blosclz.c
 cmake_init -DPREFER_EXTERNAL_LZ4=ON -DPREFER_EXTERNAL_ZLIB=ON -DPREFER_EXTERNAL_ZSTD=ON
 make && ctest ${is_CI+ -E 'b2nd_prefetch' }
}

test_box2d() {
 github_tar erincatto box2d v3.2.0
 use_stdbit '#include <stdint.h>' src/platform.h

 replace_line '#include <xmmintrin.h>' '' src/platform.h
 sed -i 's|uint32_t csr = _mm_getcsr();|uint32_t csr; __asm("push %%rdx;stmxcsr (%%rsp);movl (%%rsp),%0;pop %%rdx;":"=r"(csr)::"rdx");|g' src/platform.h

 perl -i -p0e 's/#elif defined\( __GNUC__ \) \|\| defined\( __clang__ \)(\n#define b2Prefetch)/#elif 0\1/g' src/platform.h
 replace_line "#elif defined( __GNUC__ ) || defined( __clang__ )" "#elif 1" src/platform.h
 use_stdatomic '#include <stdint.h>' src/platform.h
 sed -i 's|__atomic_compare_exchange_n( &a->value, &expected, desired, false,|atomic_compare_exchange_strong_explicit(\&a->value,\&expected,desired,|g' src/platform.h

 cmake_init -DBOX2D_DISABLE_SIMD=ON
 make
 ./bin/test
}

test_box3d() {
 git_fetch https://github.com/erincatto/box3d 804557eb957ae77454c33f09b34a23bd4ffb0708 box3d
 use_stdbit '#include <stdint.h>' src/ctz.h

 perl -i -p0e 's/#elif defined\( __GNUC__ \) \|\| defined\( __clang__ \)(\n#define b3Prefetch)/#elif 0\1/g' src/platform.h
 replace_line "#elif defined( __GNUC__ ) || defined( __clang__ )" "#elif 1" src/platform.h
 use_stdatomic '#include <stdint.h>' src/platform.h
 sed -i 's|__atomic_compare_exchange_n( &a->value, &expected, desired, false,|atomic_compare_exchange_strong_explicit(\&a->value,\&expected,desired,|g' src/platform.h

 cmake_init -DBOX3D_DISABLE_SIMD=ON
 make
 ./bin/test
}

test_boxfort() {
 github_tar Snaipe BoxFort v0.1.9
 replace_line '#elif defined (__GNUC__)' '#elif 1' src/sandbox.h
 muon_init
 muon_build
 muon_test
}

test_brieflz() {
 github_tar jibsen brieflz v1.3.0
 # they have functional fallback, this is just to speed up test
 use_stdbit '#include <stdint.h>' src/brieflz.c
 replace_line "#elif defined(BLZ_BUILTIN_GCC)" "#elif 1" src/brieflz.c

 cmake_init
 make && ctest
}

test_brotli() {
 github_tar google brotli v1.2.1
 cmake_init
 make && ctest
}

test_bubblewrap() {
 github_tar containers bubblewrap v0.13.1
 sed -i "s|'test-run.sh',||g" tests/meson.build # permission
 muon_init -Dbash_completion=disabled
 muon_build
 muon_test
}

test_busybox() {
 github_tar vda-linux busybox_mirror 1_38_0
 sed -i 's|LDLIBS += rt|LDLIBS += rt resolv|g' Makefile.flags
 sed -i 's|&& defined(__GNUC__)||g' libbb/hash_sha1_hwaccel_x86-64.S
 sed -i 's|&& defined(__GNUC__)||g' libbb/hash_sha256_hwaccel_x86-64.S
 sed -i 's|\tgcc |$CC |g' testsuite/testing.sh
 replace_line "# if defined(__GNUC__) && (defined(__i386__) || defined(__x86_64__))" "#if 1" libbb/hash_md5_sha.c
 sed -i 's|`printf |`$ECHO -ne |g' testsuite/ls.tests # https://lists.busybox.net/pipermail/busybox/2026-June/092340.html
 make CC=$CC HOSTCC=$CC defconfig
 make CC=$CC HOSTCC=$CC
 make CC=$CC HOSTCC=$CC SKIP_KNOWN_BUGS=1 test
}

test_byacc() {
 github_tar ThomasDickey byacc-snapshots t20260126
 ./configure
 make check
}

test_bzip2() {
 url_tar https://sourceware.org/pub/bzip2/bzip2-1.0.8.tar.gz bzip2
 make CC=$CC test
}

test_bzip3() {
 github_tar iczelia bzip3 1.5.5
 echo '1' > .tarball-version
 libtoolize
 sh ./bootstrap.sh
 fix_and_configure --disable-arch-native
 sed -i 's|#include <intrin.h>||g' include/common.h
 sed -i 's|_mm_prefetch((const void \*)(address), _MM_HINT_NTA)||g' include/common.h
 sed -i 's|_m_prefetchw((const void \*)(address))||g' include/common.h
 make roundtrip test
}

test_c2() {
 git_fetch https://github.com/c2lang/c2compiler fd24270c49d83d4d7ab643bef487faca9e3966a7 c2compiler
 replace_line 'export CC=clang' '' env.sh
 . env.sh
 make CC="$CC" all test
}

test_c23doku() {
 git_fetch https://github.com/fuhsnn/c23doku 9c84d5229e16af9e58deca7322dc79751d7474b0 c23doku
 sh test.sh
 sh test_c2y.sh
}

test_c3() {
 github_tar c3lang c3c v0.8.7
 cmake_init
 make
 cd ../test
 ../cmakebuild/c3c compile-test unit
 ../cmakebuild/c3c compile-run -O1 src/test_suite_runner.c3 -- ../cmakebuild/c3c test_suite/
}

test_c4() {
 git_fetch https://github.com/rswier/c4 2feb8c0a142b2e513be69442c24af82dbaf41a25 c4
 $CC c4.c && ./a.out c4.c hello.c | grep '^hello, world$'
}

test_calc() {
 github_tar lcn2 calc v3.0.1.0
 make CC=$CC LCC=$CC MAN=true check
}

test_camgunz_cmp() {
 git_fetch https://github.com/camgunz/cmp e564b7a06bd39e7ab2f19f9a616a3d268638a88d camgunz_cmp
 sed -i 's|-fprofile-arcs -ftest-coverage||g' Makefile
 make unittest
}

test_cares() {
 github_tar c-ares c-ares v1.34.9
 cmake_init -DCARES_BUILD_TESTS=ON
 # https://github.com/c-ares/c-ares/blob/f4156c12c8b36f5cb8f8a53658d44b24263c6ad1/.github/workflows/ubuntu-latest.yml#L16
 export GTEST_FILTER='-*LiveSearchTXT*:*LiveSearchANY*'
 make && ctest
}

test_cc65() {
 git_fetch https://github.com/cc65/cc65 568b49d4794efd9e65b376452a2ea2883dde4363 cc65
 make QUIET=1 CC=$CC
 make QUIET=1 CC=gcc test
}

test_ccc() {
 github_clone SkeletOSS ccc v0.82.0
 replace_line 'if (CMAKE_C_COMPILER_ID STREQUAL "Clang")' 'if (TRUE)' utility/CMakeLists.txt #enable defer
 cmake_run --preset=clang-release
 make -C build/ ccc tests samples
 make test
}

test_cdb() {
 url_tar https://cdn.NetBSD.org/pub/pkgsrc/distfiles/cdb-20251021.tar.gz cdb
 sed -i 's|^gcc |$CC |g' conf-cc
 sed -i 's|^gcc |$CC |g' conf-ld
 sed -i "s|/usr/local|$PWD/install|g" conf-home
 make install
 ./rts > rts.out
 diff rts.exp rts.out
}

test_cello() {
 git_fetch https://github.com/orangeduck/Cello 61ee5c3d9bca98fd68af575e9704f5f02533ae26 cello
 make check
}

test_cfitsio() {
 github_tar HEASARC cfitsio cfitsio-4.8.0
 fix_and_configure
 make check
}

test_cgif() {
 github_tar dloebl cgif v0.5.4
 muon_init
 muon_build
 muon_test
}

test_cgit() {
 github_tar zx2c4 cgit v1.3.1
 make get-git
 make CC=$CC test
}

test_cgltf() {
 github_tar jkuhlmann cgltf v1.15
 cd test
 sed -i 's|-fsanitize=address||g' CMakeLists.txt
 python3 test_all.py
}

test_chibischeme() {
 git_fetch https://github.com/ashinn/chibi-scheme 56295fae015e25f790f6a71b8ae64643ec663df0 chibischeme
 sed -i "s|\"cc\"|\"`realpath $CC`\"|g" tools/chibi-ffi
 make && make test-all
}

test_chips() {
 git_fetch https://github.com/floooh/chips 7ef8776f637a6424ac615da64de6b968b06de791 chips
 git_fetch https://github.com/floooh/chips-test 66e33887371ef7b2e4daa21e8e0902f676d0b72a chipstest
 cd tests

 for f in *-test.c; do
  if [ $f != z80-test.c ]; then
   if [ $f = chips-test.c ]; then
    continue
   fi
   f+=' chips-test.c'
  fi
  rm -f test.exe
  $CC $f -I ../../ -o test.exe
  ./test.exe
 done
}

test_cjson() {
 github_tar DaveGamble cJSON v1.7.19
 replace_line "#if (defined(__GNUC__) || defined(__SUNPRO_CC) || defined (__SUNPRO_C)) && defined(CJSON_API_VISIBILITY)" "#if 1" cJSON.h
 sed -i 's/if defined(__GNUC__) || defined(__ghs__)/if 1/g' tests/unity/src/unity_internals.h
 cmake_init
 make check
}

test_ckdl() {
 github_tar tjol ckdl 1.0
 cmake_init '-DCMAKE_C_FLAGS=-DKDL_DEPRECATED\(...\)= -D_DEFAULT_SOURCE'
 make && ctest
}

test_cmark() {
 github_tar commonmark cmark 0.31.2
 cmake_init
 make VERBOSE=1 && ctest
}

test_cmarkgfm() {
 github_tar github cmark-gfm 0.29.0.gfm.13
 cmake_init
 make VERBOSE=1 && ctest
}

test_cmc() {
 git_fetch https://github.com/LeoVen/C-Macro-Collections 99f08e2b6e446e03fa3c7321b58e40ff3796d747 cmc
 cmake_init
 make && ./cmc
}

test_cmocka() {
 gitlab_tar gitlab.com/cmocka cmocka cmocka-2.0.5
 cmake_init
 make && ctest
}

test_cmph() {
 url_tar https://sourceforge.net/projects/cmph/files/v2.0.2/cmph-2.0.2.tar.gz/download cmph
 replace_line "#ifndef __GNUC__" "#if 0" src/debug.h
 fix_and_configure
 make && make -C tests/ check
}

test_cnbt() {
 git_fetch https://github.com/chmod222/cNBT 3ff982eff62b01f7a67079a365b8fbf8a4b47423 cnbt
 sed -i 's|valgrind||g' Makefile
 make test
}

test_collectionsc() {
 git_fetch https://github.com/srdja/Collections-C dbedaf9599716c9aa16c6e955fdc3ef76d5c5cca collectionsc
 sed -i 's| FORCE_INLINE inline |&static |g' src/include/cc_common.h
 cmake_init
 make VERBOSE=1 && ctest
}

test_convenientcontainers() {
 github_tar JacksonAllan CC v1.4.4
 cd tests
 $CC unit_tests.c -std=c23 && ./a.out
}

test_coremark() {
 git_fetch https://github.com/eembc/coremark 96a71e474305e2ba177bcc5427a46f5429582bc8 coremark
 make
 cat run1.log run2.log | grep '^Correct operation validated' | wc -l | grep ^2$
 cat run1.log run2.log | grep crc | grep -v crcfinal | md5sum | grep cb180b3a8bf8cd7cff3bf3ee9c0654c3
}

test_coremarkpro() {
 git_fetch https://github.com/eembc/coremark-pro 4832cc67b0926c7a80a4b7ce0ce00f4640ea6bec coremarkpro
 make CC=$CC LD=$CC TARGET=linux64 XCMD='-c2' certify-all | (! grep ERROR)
}

test_coreutils() {
 url_xz https://ftpmirror.gnu.org/gnu/coreutils/coreutils-9.13.tar.xz coreutils
 ${is_CI+ replace_line "skip_if_root_" "skip_" tests/rm/deep-2.sh }
 ./configure
 make check
}

test_cpio() {
 url_bz https://ftpmirror.gnu.org/gnu/cpio/cpio-2.15.tar.bz2 cpio
 ./configure
 make check
}

test_cproc() {
 local CCTESTSCRIPT=$(dirname $(realpath $0))/cctest_cproc.bash

 git_fetch https://github.com/michaelforney/cproc d1c53ddf56571573a7025324c8dd5c6d547a4d1f cproc
 ./configure --host=x86_64-linux-gnu
 make CFLAGS=-std=c99 check

 bash $CCTESTSCRIPT
}

test_croaring() {
 github_tar RoaringBitmap CRoaring v5.8.2
 sed -i 's|^#include <x86intrin.h>|//&|g' include/roaring/portability.h
 use_stdbit '#include <stdint.h>' include/roaring/portability.h
 cmake_init -DROARING_DISABLE_X64=ON -DCMAKE_C_FLAGS=-DROARING_DISABLE_X64=1 -DCMAKE_CXX_FLAGS=-DROARING_DISABLE_X64=1
 make && ctest
}

test_curl() {
 github_tar curl curl curl-8_24_0
 libtoolize
 autoreconf -fi
 fix_and_configure --with-openssl
 make && make test-nonflaky
}

test_cwalk() {
 github_tar likle cwalk v1.2.9
 cmake_init -DENABLE_TESTS=ON
 make && ctest
}

test_cwpack() {
 github_tar clwi CWPack 1.4
 cd test
 sed -i 's|clang|$CC|g' runModuleTest.sh
 bash runModuleTest.sh
}

test_darkhttpd() {
 github_tar emikulic darkhttpd v1.17
 sed -i 's|-fsanitize=address | |g' devel/run-tests
 sed -i 's|-fsanitize=undefined | |g' devel/run-tests
 sed -i 's|-fprofile-arcs -ftest-coverage | |g' devel/run-tests
 make CC=$CC test
}

test_diffutils() {
 url_xz https://ftpmirror.gnu.org/gnu/diffutils/diffutils-3.12.tar.xz diffutils
 ./configure
 make && make check SUBDIRS=./tests
}

test_discount() {
 github_tar Orc discount v3.0.2.0
 sed -i 's|(( $res > 0 ))|[ $res -gt 0 ]|g' tests/limits.t # https://github.com/Orc/discount/pull/309/
 sh configure.sh
 make test
}

test_doom() {
 git_fetch https://github.com/Daivuk/PureDOOM 355cfbd16fac119718879239336ee2ea408886bd puredoom
 mkdir -p examples/Tests/build && cd "$_"
 replace_line "project(pd_tests)" "project(pd_tests C)" ../CMakeLists.txt
 cmake_run ../
 make
 cd ../../../ && examples/Tests/build/pd_tests
}

test_elk() {
 git_fetch https://github.com/cesanta/elk 71a86fa2fef146696be9ae66715bf3f91d0a5f2c elk
 CFLAGS='-O -ffunction-sections -fdata-sections' make -C test test elk
}

test_emacs() {
 url_xz https://ftpmirror.gnu.org/gnu/emacs/emacs-31.1.tar.xz emacs
 rm test/lisp/calendar/diary-icalendar-tests.el
 rm test/src/process-tests.el # flaky
 ./configure
 make check -j2
}

test_espruino() {
 # build process needs .git/
 github_clone espruino Espruino RELEASE_2V29
 rm -r tests/manual/ tests/*_FAIL.js tests/test_tensorflow.js tests/test_packet_*.js
 sed -i 's|-lstdc++|-lc|g' make/family/LINUX.make
 BOARD=LINUX PYTHON=python3 USE_TENSORFLOW=0 make CC=$CC LD=$CC V=1 -j1
 ./bin/espruino --test-all
}

test_fastlz() {
 git_fetch https://github.com/ariya/FastLZ b1342dabcf5257ab303743c9332fe75e9147a011 fastlz
 git_fetch https://github.com/ariya/compression-corpus 1658609888c9e60e50dc791097d15703745b9720 compression-corpus
 (cd enwik && unzip enwik8.zip)
 cd ../tests
 make roundtrip
}

test_femtolisp() {
 git_fetch https://github.com/JeffBezanson/femtolisp ec7601076a976f845bc05ad6bd3ed5b8cde58a97 femtolisp
 make CC=$CC CFLAGS=-D_GNU_SOURCE
}

test_ffc() {
 github_tar kolemannix ffc.h v26.09.01
 use_stdbit ' #include <stdbool.h>' test_src/sonicsv.h
 cmake_init
 make && ctest
}

test_fftw() {
 url_tar https://fftw.org/fftw-3.3.10.tar.gz fftw
 fix_and_configure
 make check
}

test_file() {
 github_tar file file FILE5_48
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_findutils() {
 url_xz https://ftpmirror.gnu.org/gnu/findutils/findutils-4.11.0.tar.xz findutils
 ./configure
 make && make check-TESTS
}

test_flatcc() {
 github_tar dvidelabs flatcc v0.6.4
 cmake_init -DCMAKE_C_FLAGS=-DPORTABLE_USE_ISINF
 make && ctest
}

test_flex() {
 url_tar https://github.com/westes/flex/files/981163/flex-2.6.4.tar.gz flex
 fix_configure
 CC_FOR_BUILD=$CC ./configure
 make check
}

test_fribidi() {
 github_tar fribidi fribidi v1.0.18
 export CC_FOR_BUILD=$CC
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check
}

test_frozen() {
 github_tar cesanta frozen 1.7
 $CC unit_test.c -o unit_test
 ./unit_test
}

test_fse() {
 git_fetch https://github.com/Cyan4973/FiniteStateEntropy 9f30e0918f87bd835fa040d922a208d7b219e50b fse
 make check
}

test_fzy() {
 github_tar jhawthorn fzy 1.1
 make check
}

test_gawk() {
 url_lz https://ftpmirror.gnu.org/gnu/gawk/gawk-5.4.2.tar.lz gawk
 fix_and_configure ${is_CI+ --disable-pma } # pma segfault in docker
 make check
}

test_gdbm() {
 url_tar https://ftpmirror.gnu.org/gnu/gdbm/gdbm-1.26.tar.gz gdbm
 fix_and_configure
 make check
}

test_genann() {
 github_tar codeplea genann v1.1.1
 make check
}

test_gforth() {
 github_tar forthy42 gforth 1.0.2
 sed -i 's|inline Char ascii_toupper|static &|g' engine/support.c
 sed -i 's|test \"$GCC|# &|g' configure.ac
 sh autogen.sh
 ./configure
 sed -i 's|$(COMPILER) $(ENGINE1) -o $@ $<|sed -i '\''s/gforth_engine2/gforth_engine/g'\'' $< \&\& & \&\& sed -i '\''s/gforth_engine/gforth_engine2/g'\'' $<|g' engine/Makefile
 sed -i 's|$(COMPILER) $(ENGINE1) -o $@ -c $<|sed -i '\''s/gforth_engine2/gforth_engine/g'\'' $< \&\& & \&\& sed -i '\''s/gforth_engine/gforth_engine2/g'\'' $<|g' engine/Makefile
 make && make test
}

test_ggrep() {
 url_xz https://ftpmirror.gnu.org/gnu/grep/grep-3.12.tar.xz ggrep
 ./configure
 make && make check SUBDIRS=./tests
}

test_giflib() {
 url_tar https://sourceforge.net/projects/giflib/files/giflib-6.x/giflib-6.1.3.tar.gz/download giflib
 make check
}

test_git() {
 github_tar git git v2.98.0
 make CC="$CC" NO_RUST=1 NO_PRECOMPILED_HEADER=1 test -j2
}

test_glib() {
 github_branch fuhsnn glib main
 libtoolize
 sh autogen.sh
 fix_and_configure
 replace_line "#if (defined(__GNUC__)  && __GNUC__ >= 4) || defined (_MSC_VER)" "#if 1" glib/gmacros.h
 replace_line "#if  __GNUC__ > 2 || (__GNUC__ == 2 && __GNUC_MINOR__ >= 7)" "#if 1" glib/gconstructor.h
 replace_line "#ifdef __GNUC__" "#if 1" glib/gmacros.h
 replace_line "#elif defined(__GNUC__) && (__GNUC__ >= 4)" "#elif 1" gio/tests/modules/symbol-visibility.h
 make check
}

test_gmake() {
 url_lz https://ftpmirror.gnu.org/gnu/make/make-4.4.1.tar.lz gmake
 fix_and_configure
 make check
}

test_gnuless() {
 url_tar https://ftpmirror.gnu.org/gnu/less/less-710.tar.gz gnuless
 ./configure
 make check
}

test_gnutls() {
 url_xz https://www.gnupg.org/ftp/gcrypt/gnutls/v3.8/gnutls-3.8.13.tar.xz gnutls
 fix_configure
 CFLAGS=-DCRAU_MAYBE_UNUSED= ./configure --disable-hardware-acceleration
 make -j2
 make -C tests check -j2
 make -C fuzz check -j2
}

test_go() {
 # release-branch.go1.4
 git_fetch https://github.com/golang/go 6dea79a07ad81332253a1ea1d52bbdbb50a3ed2f go
 sed -i 's|\"-ggdb\",||g' src/cmd/dist/build.c
 sed -i 's|vadd(&gccargs, \"-fmessage-length=0\");||g' src/cmd/dist/build.c
 ${is_CI+ rm src/runtime/pprof/pprof_test.go } # flaky (cpu load sensitive)
 cd src/
 GO14TESTS=1 ./all.bash
}

test_got() {
 github_tar gameoftrees got-portable 0.131
 sh autogen.sh

 local GOT=$PWD/got_install
 ./configure --prefix=$GOT
 make PREFIX=$GOT install
 export PATH="$GOT/bin:$PATH"
 # decomposed from `make tests`
 subtests=(
  compat regress-delta regress-deltify regress-fetch regress-idset
  regress-path regress-tog
  # regress-cmdline # permission/ssh issues
 )
 make "${subtests[@]}"
}

test_gpatch() {
 url_xz https://ftpmirror.gnu.org/gnu/patch/patch-2.8.tar.xz gpatch
 ./configure
 make check
}

test_gravity() {
 github_tar marcobambini gravity 0.9.9
 make
 ./gravity -t test/unittest
}

test_groff() {
 url_tar https://ftpmirror.gnu.org/gnu/groff/groff-1.25.0.tar.gz groff
 ./configure
 make
 sed -i 's|exec eqn|exec ./eqn|g' neqn
 make check
}

test_gsed() {
 url_xz https://ftpmirror.gnu.org/gnu/sed/sed-4.10.tar.xz gsed
 ./configure
 make && make check-TESTS
}

test_gtar() {
 url_xz https://ftpmirror.gnu.org/gnu/tar/tar-1.35.tar.xz gtar
 ./configure
 make check
}

test_gumbo() {
 codeberg_tar gumbo-parser gumbo-parser 0.14.1
 muon_init
 muon_build
 muon_test
}

test_gzip() {
 url_xz https://ftpmirror.gnu.org/gnu/gzip/gzip-1.15.tar.xz gzip
 fix_and_configure
 make check
}

test_handmademath() {
 git_fetch https://github.com/HandmadeMath/HandmadeMath 661fef0893bccfe30342049e848b8d54e7430234 HandmadeMath
 make -C test CC=$CC c99 c11
}

test_haproxy() {
 github_tar haproxy haproxy v3.6-dev2
 use_stdbit '#include <stdio.h>' src/slz.c
 use_stdatomic '#include <haproxy/compiler.h>' include/haproxy/atomic.h
 use_stdatomic '#include <stddef.h>' include/import/mt_list.h
 use_stdatomic '/\* The definitions below' include/import/atomic-ops.h
 sed -i 's|__atomic_compare_exchange_n(val, old, new, 0,|atomic_compare_exchange_strong_explicit(val,old,new,|g' include/haproxy/atomic.h
 sed -i 's|"er"|"r"|g' include/import/atomic-ops.h # TODO: `e` constraint
 sed -i 's|__builtin_strlen|strlen|g' include/import/ist.h
 sed -i 's|__builtin_prefetch(|(void)(|g' include/import/cebtree-prv.h
 sed -i 's|__builtin_prefetch(|(void)(|g' src/slz.c
 sed -i 's|__builtin_bswap32((uint32_t)bit_accum)|({unsigned x=bit_accum;__asm("bswap %0":"+r"(x));x;})|g' src/uslz.c
 sed -i 's|gcc |"$CC" |g' tests/unit/ist.sh

 make CC="$CC" TARGET=linux-glibc
 make CC="$CC" TARGET=linux-glibc unit-tests
}

test_hare() {
 url_tar https://git.sr.ht/~sircmpwn/harec/archive/0.26.3.tar.gz harec
 mv configs/linux.mk config.mk
 make CC="$CC" check
}

test_hdiffpatch() {
 github_tar sisong HDiffPatch v5.1.3
 make LZMA=0 ZSTD=0 LDEF=0 MD5=0 BZIP2=0 BSD=0 CXX=clang++ CC="$CC" unit_test
 ./unit_test
}

test_heatshrink() {
 git_fetch https://github.com/atomicobject/heatshrink 7d419e1fa4830d0b919b9b6a91fe2fb786cf3280 heatshrink
 sed -i 's|HEATSHRINK_MIN_WINDOW_BITS, 4);|HEATSHRINK_MIN_WINDOW_BITS, HEATSHRINK_MIN_WINDOW_BITS - 1);|g' test_heatshrink_dynamic.c
 make test
}

test_hoedown() {
 git_fetch https://github.com/hoedown/hoedown 980b9c549b4348d50b683ecee6abee470b98acda hoedown
 make
 python3 test/runner.py
}

test_htscodecs() {
 github_tar samtools htscodecs v1.6.7
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_httpparser() {
 git_fetch https://github.com/nodejs/http-parser ec8b5ee63f0e51191ea43bb0c6eac7bfbff3141d httpparser
 make test
}

test_icon() {
 github_tar gtownsend icon v9.5.25a
 make Configure name=linux
 make CC="$CC"
 make Test
}

test_imagemagick() {
 github_tar ImageMagick ImageMagick 7.1.2-39
 fix_and_configure
 make check V=1
}

test_incbin() {
 git_fetch https://github.com/graphitemaster/incbin 22061f51fe9f2f35f061f85c2b217b55dd75310d incbin
 make -C test test
}

test_indexc() {
 git_fetch https://github.com/kostya/index-c 7a359e30b715791667f199182f29b06237a72336 indexc
 $CC index.c -lm -lpthread -o ./index
 TEST=1 ./index
}

test_inih() {
 github_tar benhoyt inih r63
 muon_init
 muon_build
 muon_test
}

test_iniparser() {
 github_tar ndevilla iniparser v4.3.2
 sed -i 's|-fsanitize=address||g' test/CMakeLists.txt
 cmake_init -DBUILD_TESTING=ON -DBUILD_EXAMPLES=ON
 make && ctest
}

test_iperf() {
 github_tar esnet iperf 3.22.2
 fix_and_configure
 make check
}

test_janet() {
 github_tar janet-lang janet v1.43.1
 # Use C11 concurrency features
 sed -i "s|/\* #define JANET_THREAD_LOCAL _Thread_local \*/|#define JANET_THREAD_LOCAL _Thread_local|g" src/conf/janetconf.h
 sed -i "s|/\* #define JANET_USE_STDATOMIC \*/|#define JANET_USE_STDATOMIC|g" src/conf/janetconf.h
 # Enable computed goto
 replace_line "#if defined(__GNUC__) && !defined(__EMSCRIPTEN__)" "#if 1" src/core/vm.c
 make test
}

test_jbigkit() {
 git_fetch https://github.com/codacy-open-source-projects-scans/jbigkit 33c965ebf2496c1038d9fb35495ad7b1e3bdb96e jbigkit
 make CC="$CC" MAN2TXT=true test
}

test_jemalloc() {
 github_tar jemalloc jemalloc 5.4.0
 autoconf
 ./configure --disable-cxx
 make check
}

test_jerryscript() {
 github_tar jerryscript-project jerryscript v3.0.0
 sed -i 's|if(NOT (${CMAKE_C_COMPILER_ID} STREQUAL MSVC))|if(FALSE)|g' tests/unit-doc/CMakeLists.txt
 replace_line "#ifdef __GNUC__" "#if 1" jerry-ext/include/jerryscript-ext/autorelease.impl.h
 replace_line "#elif defined(__GNUC__)" "#elif 1" jerry-ext/include/jerryscript-ext/module.h
 python3 tools/run-tests.py --unittest
 python3 tools/run-tests.py --jerry-tests
 python3 tools/run-tests.py --test262
 python3 tools/build.py
}

test_jq() {
 github_tar jqlang jq jq-1.8.2
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_js0n() {
 git_fetch https://github.com/quartzjer/js0n a426896ae6d2652f564294887a31eb15d20ff864 js0n
 sed -i 's|gcc|$(CC)|g' Makefile
 make test
}

test_jsmn() {
 git_fetch https://github.com/zserge/jsmn 25647e692c7906b96ffd2b05ca54c097948e879c jsmn
 make CC=$CC test
}

test_jsonparser() {
 git_fetch https://github.com/json-parser/json-parser 98cdbe24d04190e983e679a7c46def55209f6f93 jsonparser
 cd tests
 $CC test.c ../json.c -I ../ -lm -o test
 ./test
}

test_kcgi() {
 github_tar kristapsdz kcgi VERSION_1_0_1
 ./configure
 bmake regress
}

test_kefir() {
 git_fetch https://github.com/sourcehut-mirrors/kefir 080078d9d6b2000c53f377be36398377a8d18cd6 kefir
 mkdir bin
 CC=gcc scripts/detect-host-env.sh --header > bin/config.h
 make CC="$CC"
 LC_ALL=C.UTF-8 make CC=gcc test
}

test_ksh93() {
 git_fetch https://github.com/ksh93/ksh dd77cb9ee088b6a96dbcf731465803b62e62e136 ksh93
 replace_line 'occ=cc' 'occ=$CC' src/cmd/INIT/iffe.sh
 # probe depends on -Wincompatible-pointer-types
 sed -i 's|$i (\*Sig_handler_t)($j)|void (*Sig_handler_t)(int)|g' src/lib/libast/features/sig.sh
 ${is_CI+ rm src/cmd/ksh93/tests/basic.sh src/cmd/ksh93/tests/io.sh src/cmd/ksh93/tests/sigchld.sh src/cmd/ksh93/tests/variables.sh }
 bin/package make
 bin/package test
}

test_klib() {
 git_fetch https://github.com/attractivechaos/klib 97a0fcb790b43b9e5da8994f4671021fec036f19 klib
 sed -i 's|^inline void int2str|static &|g' test/khash_keith.c
 sed -i 's|^inline void int2str|static &|g' test/khash_keith2.c
 use_stdatomic '#include <stdlib.h>' kthread.c
 sed -i 's|__sync_fetch_and_add|atomic_fetch_add|g' kthread.c

 cd test/
 make CC=$CC CXX=clang++ CFLAGS='-Wno-register -I ../' all

 run1=( kavl-lite_test kavl_test kbtree_test khash_keith khash_keith2
  khash_test klist_test kmin_test ksort_test ksort_test-stl
  kstring_bench kstring_bench2 kvec_test )

 run2=( kseq_bench2 kstring_test kthread_test2 )

 for f in ${run1[@]}; do ./$f; done
 for f in ${run2[@]}; do ./$f ../LICENSE.txt; done
 gzip ../LICENSE.txt
 ./kseq_bench ../LICENSE.txt.gz
}

test_lame() {
 url_tar https://sourceforge.net/projects/lame/files/lame/4.1/lame-4.1.tar.gz/download lame
 fix_and_configure
 make test
}

test_ldns() {
 github_clone NLnetLabs ldns 1.9.2
 libtoolize -ci
 autoreconf -fi
 fix_and_configure
 rm -r test/05-iana-rr-types.tpkg # bound to fail
 make test
}

test_lexbor() {
 github_tar lexbor lexbor v3.0.1
 cmake_init -DLEXBOR_BUILD_TESTS=ON
 make && ctest
}

test_liballegro5() {
 github_tar liballeg allegro5 5.2.11.3
 cmake_init
 make
 make run_standalone_tests
 . ../tests/grab_bitmap_suites.sh
 find ../tests -name '*.ini' | grep -v 'compressed' | xargs xvfb-run tests/test_driver --save_on_failure --xvfb | tee /tmp/test_out || true
 grep -q 'failed tests: 0' /tmp/test_out
}

test_libarchive() {
 github_tar libarchive libarchive v3.8.12
 replace_line "#elif defined(__GNUC__)" "#elif 1" libarchive/archive_blake2.h
 replace_line "#if defined(__GNUC__)" "#if 1" libarchive/archive_write_set_format_cpio_binary.c
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_libcheck() {
 github_tar libcheck check 0.15.2
 cmake_init
 make && ctest
}

test_libconfig() {
 github_tar hyperrealm libconfig v1.8.3
 cmake_init -DBUILD_CXX=OFF
 make && ctest
}

test_libcsv() {
 git_fetch https://github.com/rgamble/libcsv b1d5212831842ee5869d99bc208a21837e4037d5 libcsv
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_libevent() {
 github_tar libevent libevent release-2.1.13-stable
 ${is_CI+ sed -i '/dns_testcases/d' test/regress_main.c }
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check -j2
}

test_libexpat() {
 github_tar libexpat libexpat R_2_11_0
 cd expat
 cmake_init
 make && ctest
}

test_libflac() {
 github_tar xiph flac 1.5.0
 sed -i 's| libtool | |g' autogen.sh
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check
}

test_libfyaml() {
 github_tar pantoniou libfyaml v1.0.0-rc2
 replace_line "if(NOT WIN32 AND NOT MSVC)" "if(FALSE)" CMakeLists.txt
 sed -i 's|-std=c2x COMPILER_SUPPORTS_GNU2X|-std=gnu23 COMPILER_SUPPORTS_GNU2X|g' CMakeLists.txt
 sed -i 's|-std=gnu2x|-std=gnu23|g' CMakeLists.txt
 replace_line "#if defined(__GNUC__) && __GNUC__ >= 4" "#if 1" src/util/fy-blob.h
 replace_line "#if defined(__x86_64__) || defined(__i386__)" "#if 0" include/libfyaml/libfyaml-atomics.h
 sed -i 's|defined(__GNUC__) && __GNUC__ >= 4|1|g' include/libfyaml/libfyaml-util.h
 replace_line "#if defined(__GNUC__) || defined(__clang__)" "#if 1" include/libfyaml/libfyaml-align.h
 cmake_init -DENABLE_GENERIC=OFF # TODO: the generic test takes 10+ GBs memory to build
 make && ctest
}

test_libgc() {
 git_fetch https://github.com/bdwgc/bdwgc 4e85a035d58d16a3050a05623698c8816bc26bae libgc
 sed -i 's|__atomic_compare_exchange_n(p, &ov, nv, 0,|atomic_compare_exchange_strong_explicit(p, \&ov, nv,|g'  include/private/gc_atomic_ops.h
 use_stdatomic 'typedef size_t AO_t' include/private/gc_atomic_ops.h
 sed -i 's/(defined(__GNUC__)/1 || (defined(__GNUC__)/g' cord/cordxtra.c
 use_stdatomic '#include <stdarg.h>' cord/cordxtra.c
 sed -i 's|defined(__GNUC__)|1|g' cord/cordprnt.c
 libtoolize
 sh autogen.sh
 fix_and_configure --disable-dynamic-loading --enable-threads=posix --with-libatomic-ops=none
 make check
}

test_libgit2() {
 github_tar libgit2 libgit2 v2.0.0
 use_stdatomic '#ifdef GIT_THREADS' src/util/thread.h
 sed -i 's|defined(GIT_BUILTIN_ATOMIC)|1|g' src/util/thread.h
 sed -i 's|__atomic_exchange(ptr, &newval, &foundval,|return atomic_exchange_explicit(ptr, newval,|g' src/util/thread.h
 sed -i 's|__atomic_compare_exchange(ptr, &foundval, &newval, false,|atomic_compare_exchange_strong_explicit(ptr, \&foundval, newval,|g' src/util/thread.h
 replace_line "#elif defined(__clang__) || defined(__GNUC__)" "#elif 1" deps/ntlmclient/utf8.h
 sed -i 's|__has_builtin(__builtin_add_overflow)|0|g' src/util/integer.h

 ${is_CI+ sed -i '/\-sonline/d' tests/libgit2/CMakeLists.txt } # flaky
 cmake_init
 make && ctest --verbose
}

test_libgmp() {
 url_xz https://ftpmirror.gnu.org/gnu/gmp/gmp-6.3.0.tar.xz gmp
 fix_and_configure
 make && make check
}

test_libgrapheme() {
 github_tar FRIGN libgrapheme 3.0.0
 ./configure
 sed -i 's|for m in $(TEST:=$(BINSUFFIX)); do ./$$m|& \|\| ./$$m \| grep '\''line: 18420/19338'\''|g' Makefile
 sed -i '/test\/bidirectional/d' Makefile # TODO: test/bidirectional.c takes 10+ GBs memory
 make CC="$CC" test
}

test_libiconv() {
 url_tar https://ftpmirror.gnu.org/gnu/libiconv/libiconv-1.19.tar.gz libiconv
 fix_and_configure
 make check
}

test_libjansson() {
 github_tar akheron jansson v2.15.1
 replace_line "#if defined(__GNUC__) || defined(__clang__)" "#if 1" src/jansson.h
 convert_atomic_x_fetch src/jansson.h
 use_stdatomic "#include <stdio.h>" src/hashtable_seed.c
 cmake_init -DJANSSON_BUILD_DOCS=OFF -DHAVE_ATOMIC_BUILTINS=1
 make && make test
}

test_libjpeg() {
 url_tar https://www.ijg.org/files/jpegsrc.v10.tar.gz ijgjpeg
 fix_and_configure
 make check
}

test_libjsonc() {
 github_tar json-c json-c json-c-0.19-20260627
 sed -i 's|test_deep_nesting||g' tests/CMakeLists.txt
 cmake_init
 make && make test
}

test_liblz4() {
 github_tar lz4 lz4 v1.12.0
 sed -i 's|^#elif defined(__GNUC__)|#elif 1|g' tests/unit/unittest.h
 make test
}

test_liblzw() {
 github_tar vapier liblzw v0.3
 libtoolize
 sh autogen.sh
 fix_and_configure
 make && make check
}

test_libmicrohttpd() {
 url_tar https://ftpmirror.gnu.org/gnu/libmicrohttpd/libmicrohttpd-1.0.11.tar.gz libmicrohttpd
 sed -i 's|defined(__GNUC__)|1|g' src/include/autoinit_funcs.h
 sed -i 's|defined(__GNUC__)|1|g' src/microhttpd/mhd_panic_tripwire.h
 sed -i 's|MHD_VERSION 0x01001000|MHD_VERSION 0x01001100|g' src/include/microhttpd.h
 fix_and_configure
 make check
}

test_libmpc() {
 url_xz https://ftpmirror.gnu.org/gnu/mpc/mpc-1.4.1.tar.xz mpc
 fix_and_configure
 make check
}

test_libmpfr() {
 url_xz https://ftpmirror.gnu.org/gnu/mpfr/mpfr-4.2.2.tar.xz mpfr
 fix_and_configure
 make check
}

test_libnl() {
 github_tar thom311 libnl libnl3_12_0
 sed -i 's|__builtin_ffs|ffs|g' lib/route/link/bridge.c
 libtoolize -ci
 sh autogen.sh
 fix_and_configure
 make check
 ./tests/check-direct
 ./tests/check-all
}

test_libopus() {
 github_tar xiph opus v1.6.1
 libtoolize
 sh autogen.sh
 fix_configure
 CFLAGS=-fdisable-visibility ./configure
 make check
}

test_libpcre2() {
 github_tar PCRE2Project pcre2 pcre2-10.50
 fix_and_configure
 make check
}

test_libpkgconf() {
 github_tar pkgconf pkgconf pkgconf-3.0.11
 sh autogen.sh
 fix_and_configure
 make check
}

test_libpng() {
 github_tar pnggroup libpng v1.6.59
 fix_and_configure
 make test
}

test_libpsl() {
 github_clone rockdaboot libpsl 0.23.3
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check
}

test_libressl() {
 github_tar libressl portable v4.4.1
 libtoolize
 sh autogen.sh
 fix_and_configure
 replace_line "#if defined(__GNUC__)" "#if 1" crypto/bn/arch/amd64/bn_arch.h
 make check
}

test_libsamplerate() {
 git_fetch https://github.com/libsndfile/libsamplerate 0844c208f683527c08ea8a80acc13b398aa9c8bf libsamplerate
 replace_line "#   define HAVE_SSE2_INTRINSICS" "" src/common.h
 libtoolize
 sh autogen.sh
 fix_and_configure
 make test
}

test_libseccomp() {
 github_tar seccomp libseccomp v2.6.2
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check
}

test_libsir() {
 github_tar aremmell libsir v2.2.6
 make tests
 ./build/bin/sirtests
}

test_libsixel() {
 git_fetch https://github.com/saitoha/libsixel b7323c8a15f013a08d2c21c1624236f6c8609360 libsixel
 CFLAGS=-DSTBI_NO_SIMD fix_and_configure
 make check
}

test_libsodium() {
 url_tar https://github.com/jedisct1/libsodium/releases/download/1.0.21-RELEASE/libsodium-1.0.21.tar.gz libsodium
 fix_and_configure
 replace_line "#if !defined(__clang__) && !defined(__GNUC__)" "#if 0" src/libsodium/include/sodium/private/common.h
 replace_line "#if !defined(__clang__) && !defined(__GNUC__)" "#if 0" src/libsodium/include/sodium/export.h
 replace_line "#elif defined(HAVE_C11_MEMORY_FENCES)" "#elif defined(HAVE_C11_MEMORY_FENCES)\n#include <stdatomic.h>" src/libsodium/include/sodium/private/common.h
 make check
}

test_libspng() {
 github_tar randy408 libspng v0.7.4
 # https://github.com/randy408/libspng/issues/276
 replace_line "test('ch1n3p04', test_exe, args: files('ch1n3p04.png'))" '' tests/images/meson.build
 replace_line "test('ch2n3p08', test_exe, args: files('ch2n3p08.png'))" '' tests/images/meson.build
 muon_init -Denable_opt=false -Ddev_build=true
 muon_build
 muon_test
}

test_libsrtp() {
 github_tar cisco libsrtp v2.8.3
 ./configure
 make runtest
}

test_libtasn1() {
 url_tar https://ftpmirror.gnu.org/gnu/libtasn1/libtasn1-4.21.0.tar.gz libtasn1
 fix_and_configure
 make check
}

test_libtiff() {
 gitlab_tar gitlab.com/libtiff libtiff v4.7.2
 replace_line '#if defined(__x86_64__) || (defined(_M_X64) && !defined(_M_ARM64EC))' '#if 0' libtiff/tif_predict.c
 cmake_init
 make && ctest
}

test_libtomcrypt() {
 git_fetch https://github.com/libtom/libtomcrypt 9cbe7dbad02653b6d75fe41952f614bd46300873 libtomcrypt
 make CFLAGS="-DUSE_GMP -DGMP_DESC -DLTC_NO_AES_NI -DLTC_NO_GCM_PCLMUL" EXTRALIBS="-lgmp" test
 ./test
}

test_libtommath() {
 git_fetch https://github.com/libtom/libtommath 76f6321cda7a22f344aaa9d58977965f75f2de5f libtommath
 sed -i 's|defined(__GNUC__) && __GNUC__ >= 4|1|g' tommath_private.h
 cmake_init -DBUILD_TESTING=ON -DCMAKE_BUILD_TYPE=MinSizeRel
 make && ctest
}

test_libucl() {
 github_tar vstakhov libucl 0.10.0
 cmake_init
 make && ctest
}

test_libuev() {
 github_tar troglobit libuev v3.0.0
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_libunistring() {
 url_xz https://ftpmirror.gnu.org/gnu/libunistring/libunistring-1.5.tar.xz libunistring
 fix_and_configure
 make check
}

test_libuv() {
 github_tar libuv libuv v1.53.0
 replace_line "#elif defined(__GNUC__)" "#elif 1" include/uv.h
 # https://github.com/libuv/libuv/issues/2635#issuecomment-575109464
 sed -i 's|TEST_DECLARE   (udp_multicast_join)||g' test/test-list.h
 sed -i 's|TEST_ENTRY  (udp_multicast_join)||g' test/test-list.h
 sed -i 's|TEST_DECLARE   (udp_multicast_join6)||g' test/test-list.h
 sed -i 's|TEST_ENTRY  (udp_multicast_join6)||g' test/test-list.h
 # flaky
 ${is_CI+ sed -i 's|TEST_DECLARE   (tcp_reuseport)||g' test/test-list.h }
 ${is_CI+ sed -i 's|TEST_ENTRY  (tcp_reuseport)||g' test/test-list.h }
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check
}

test_libvips() {
 github_tar libvips libvips v8.19.0
 muon_init
 muon_build
 muon_test
}

test_libwebp() {
 github_tar webmproject libwebp v1.6.0
 cmake_init
 make
 ./dwebp ../examples/test.webp -ppm -o test.ppm
 md5sum test.ppm | grep ebdd46e0760b2a4891e6550b37c00660
}

test_libxml() {
 github_tar GNOME libxml2 v2.15.4
 libtoolize
 sh autogen.sh
 fix_configure
 CFLAGS=-D_FILE_OFFSET_BITS=64 ./configure
 make check
}

test_libxo_chimerautils() {
 local LIBXO=$PWD/libxo_install
 github_tar chimera-linux chimerautils v15.1.2

 github_tar Juniper libxo 2.3.0
 sed -i 's|__int128_t|_BitInt(128)|g' libxo/xo_humanize.h
 libtoolize
 autoreconf -fi
 fix_and_configure --prefix=$LIBXO
 make
 make test
 make install
 cd ../

 export PKG_CONFIG_PATH="$LIBXO/lib/pkgconfig:${PKG_CONFIG_PATH:-}"
 muon_init
 muon_build

 ./muonbuild/src.freebsd/coreutils/echo/echo 'echo hello_world' > hello.sh
 ./muonbuild/src.freebsd/sh/sh hello.sh | ./muonbuild/src.freebsd/grep/grep ^hello_world$
}

test_libyaml() {
 github_tar yaml libyaml 0.2.6-rc.1
 cmake_init
 make && make test
}

test_lighthttpd() {
 url_xz https://download.lighttpd.net/lighttpd/releases-1.4.x/lighttpd-1.4.85.tar.xz lighthttpd
 libtoolize
 sh autogen.sh
 fix_configure
 CC_FOR_BUILD=$CC ./configure
 make check
}

test_linenoise() {
 github_tar antirez linenoise 2.0
 make test
}

test_lizard() {
 github_tar inikep lizard v2.2
 make -C tests lizard datagen test-lizard-basic test-lizard-multiple test-lizard-sparse test-lizard-frame-concatenation test-lizard-testmode
}

test_lmdb() {
 github_tar LMDB lmdb LMDB_1.0.2
 make -C libraries/liblmdb CC=$CC test
}

test_lua() {
 url_tar https://lua.org/ftp/lua-5.5.1.tar.gz lua
 cd src
 make CC="$CC"

 url_tar https://lua.org/tests/lua-5.5.1-tests.tar.gz luatests
 cd libs
 make CC="$CC"
 cd ../
 ../lua -e"_port=true" all.lua
}

test_lwan() {
 git_fetch https://github.com/lpereira/lwan e310c183fb3d4c255e8ed9c5f41ad07242c5558c lwan
 use_stdbit '#include <assert.h>' src/bin/tools/mimegen.c
 use_stdbit '#include <assert.h>' src/lib/timeout.c
 use_stdbit '#include <assert.h>' src/samples/techempower/json.c
 use_stdbit '#include <stdlib.h>' src/lib/lwan-private.h
 sed -i 's|__sync_##O##_and_fetch|__builtin_atomic_arith_##O|g' src/lib/lwan.h
 sed -i 's|__uint128_t|unsigned _BitInt(128)|g' src/lib/lwan-thread.c
 sed -i 's|__builtin_inf()|HUGE_VAL|g' src/samples/forthsalon/forth.c
 replace_line "#if defined(__x86_64__)" "#if 0" src/lib/lwan-websocket.c
 replace_line "#if __x86_64__" "#if 0" src/lib/lwan-template.c
 cmake_init
 make testsuite
}

test_lwjson() {
 github_tar MaJerle lwjson v1.10.1
 cd tests
 sed -i "s|=gcc|=$CC|g" test.py
 sed -i "s|=g++|=clang++|g" test.py
 sed -i "s| '-G', 'Ninja',||g" test.py
 python3 test.py
}

test_lwrb() {
 github_tar MaJerle lwrb v3.4.1
 cmake_init
 make && ctest
}

test_lzfse() {
 github_tar lzfse lzfse lzfse-1.0
 use_stdbit '#include' src/lzfse_encode_base.c
 use_stdbit '#include' src/lzfse_fse.c
 use_stdbit '#include' src/lzvn_encode_base.c
 cmake_init
 make && ctest
}

test_lzo() {
 git_fetch https://github.com/nemequ/lzo 0083878c235a89ef96a009d1ff0b500f3a364e4b lzo
 fix_and_configure
 make check
}

test_mawk() {
 github_tar ThomasDickey mawk-snapshots t20261228
 ./configure
 make check
}

test_mbedtls() {
 url_bz https://github.com/Mbed-TLS/mbedtls/releases/download/mbedtls-4.3.0/mbedtls-4.3.0.tar.bz2 mbedtls
 replace_line "    (defined(__GNUC__) || defined(__clang__)) && defined(MBEDTLS_ARCH_IS_X64)" "1" tf-psa-crypto/drivers/builtin/src/aesni.h
 cmake_init
 make -j3 && ctest -j3
}

test_md4c() {
 github_tar mity md4c release-0.5.3
 cmake_init
 make
 SELF_DIR=$PWD python3 ../scripts/run-tests.py
}

test_memcached() {
 github_tar memcached memcached 1.6.47
 sed -i "s/defined(__has_builtin)/0/g" crc32c.c
 ${is_CI+ rm t/slabs-mover.t } # flaky
 sh autogen.sh
 CFLAGS=-D_GNU_SOURCE ./configure
 make && make test
}

test_metalang99() {
 github_tar hirrolot datatype99 v1.6.5
 sh scripts/test-all.sh
 github_tar hirrolot interface99 v1.0.2
 sh scripts/test-all.sh
 github_tar hirrolot metalang99 v1.13.5
 sh scripts/test-all.sh
}

test_micropython() {
 github_clone micropython micropython v1.29.0
 use_stdbit "#include <stdbool.h>" py/misc.h
 # sed -i 's|inline MP_ALWAYSINLINE const|static inline const|g' py/misc.h ## if without CFLAGS_EXTRA=-ffake-always-inline
 replace_line "#if defined(__clang__) || (defined(__GNUC__) && __GNUC__ >= 8)" "#if 1" py/nlrx64.c
 sed -i 's|defined(LFS2_NO_INTRINSICS)|1|g' lib/littlefs/lfs2_util.h
 make -C ports/unix/ CC=$CC CFLAGS_EXTRA=-ffake-always-inline V=1 VARIANT=standard MICROPY_PY_THREAD_GIL=1 test_full
 cd tests
 MICROPY_CPYTHON3=python3 MICROPY_MICROPYTHON=../ports/unix/build-standard/micropython ./run-multitests.py multi_net/*.py
}

test_mimalloc() {
 github_tar microsoft mimalloc v3.7.3
 replace_line "project(libmimalloc C CXX)" "project(libmimalloc C)" CMakeLists.txt
 replace_line "set(CMAKE_CXX_STANDARD 17)" "" CMakeLists.txt
 replace_line "#if defined(__GNUC__) || defined(__clang__)" "#if 1" src/prim/prim.c
 replace_line "#elif defined(__GNUC__)" "#elif 1" include/mimalloc-stats.h
 use_stdatomic '#include <stdint.h>' test/test-fork.c
 use_stdatomic '#include <stdint.h>' test/test-pprof.c
 cmake_init
 make && ctest -E 'pprof' #TODO: investigate
}

test_mimick() {
 git_fetch https://github.com/Snaipe/Mimick ec9d0dbf629357fc6832927cac71d520c847e2de mimick
 sed -i 's|include <stdnoreturn.h>|define mmk_noreturn _Noreturn|g' src/common.h
 sed -i 's|_Thread_Local|_Thread_local|g' src/threadlocal.h
 sed -i 's|std=c99|std=c11|g' CMakeLists.txt
 cmake_init
 make && ctest
}

test_minimp3() {
 git_fetch https://github.com/lieff/minimp3 928adbca79502dbeb4cd6dc8194c31c36228e221 minimp3
 "$CC" -o minimp3 minimp3_test.c -lm -DMINIMP3_NO_SIMD
 bash scripts/test.sh
 "$CC" -o minimp3 minimp3_test.c -lm -DMINIMP3_NO_SIMD -DMINIMP3_FLOAT_OUTPUT
 bash scripts/test.sh
}

test_miniz() {
 github_tar richgel999 miniz 3.1.2
 cmake_init -DBUILD_TESTS=ON
 make && ctest
}

test_minizipng() {
 github_tar zlib-ng minizip-ng 4.2.2
 cmake_init -DMZ_BUILD_TESTS=ON -DMZ_BUILD_UNIT_TESTS=ON
 make && ctest
}

test_minunit() {
 git_fetch https://github.com/siu/minunit 33e588452f52a2c79cf2fea363af676e1383c2b6 minunit
 cd ci
 make && ./check_example.sh
}

test_minmea() {
 github_tar kosma minmea v1.0.0
 sed -i 's|^project(minmea|& C|g' CMakeLists.txt
 cmake_init
 make && ./tests
}

test_mjs() {
 git_fetch https://github.com/cesanta/mjs 57bea562f0f4a042fd32827f20b9620abd1f426b mjs
 $CC tests/unit_test.c src/common/test_*.c src/common/cs_time.c -I. -Isrc -DMJS_MEMORY_STATS -DMJS_ENABLE_DEBUG=1 -lm -o unit_test
 ./unit_test
}

test_mjson() {
 git_fetch https://github.com/cesanta/mjson 696969cd0d35399cc66075f5ec7a96e23ba4a89b mjson
 $CC test/unit_test.c src/mjson.c -Isrc -o unit_test
 ./unit_test
}

test_mlib() {
 git_fetch https://github.com/P-p-H-d/mlib 93cddfb56c32976d8aeefd45ef9094167f64b285 mlib
 make check CC="$CC -std=c23" CC99="$CC -std=c23" CC11="$CC -std=c23" CFLAGS=
}

test_mongoose() {
 github_tar cesanta mongoose 7.24
 make -C test test ASAN= ${is_CI+ IPV6=0 TFLAGS=-DLOCALHOST_ONLY }
}

test_monocypher() {
 github_tar LoupVaillant Monocypher 4.0.3
 make -C tests/gen
 make test
}

test_mpack() {
 git_fetch https://github.com/ludocode/mpack b88044ff056cee6f6718eac4159938ee2e35c2bd mpack
 sed -i 's|compiler != "TinyCC"|False|g' test/unit/configure.py
 sed -i 's|^ninja |& -j1 |g' tools/unit.sh
 tools/unit.sh all
}

test_mpg123() {
 url_bz https://sourceforge.net/projects/mpg123/files/mpg123/1.34.1/mpg123-1.34.1.tar.bz2/download mpg123
 fix_and_configure
 make check
}

test_mquickjs() {
 git_fetch https://github.com/bellard/mquickjs 7dbcb772e3370951dda120de9ce38a749b5ca6eb mquickjs
 use_stdbit "#include <stdlib.h>" cutils.h
 sed -i 's|-fno-math-errno -fno-trapping-math||g' Makefile
 make CC=$CC HOST_CC=$CC test
}

test_mruby() {
 github_tar mruby mruby 4.0.0
 sed -i 's|conf.gem :core => \"mruby-cmath\"||g' mrbgems/math.gembox
 rake test
}

test_msgpack() {
 github_tar msgpack msgpack-c c-7.0.2
 convert_atomic_x_fetch cmake/sysdep.h.in
 cmake_init -DMSGPACK_32BIT=OFF -DBUILD_SHARED_LIBS=ON \
  -DMSGPACK_CHAR_SIGN=signed -DMSGPACK_BUILD_EXAMPLES=ON -DMSGPACK_BUILD_TESTS=ON
 make
 make test
}

test_munit() {
 git_fetch https://github.com/nemequ/munit fbbdf1467eb0d04a6ee465def2e529e4c87f2118 munit
 $CC munit.c example.c && ./a.out
}

test_muon() {
 shared_muon
 sed -i "s|\['common/13|#|g" subprojects/meson-tests/meson.build # we don't do pch
 sed -i "s|\['frameworks/7 gnome|#|g" subprojects/meson-tests/meson.build
 sed -i "s|'clang'|'clang', 'slimcc'|g" 'subprojects/meson-tests/common/44 pkgconfig-gen/meson.build'
 build/muon -C build test -v -j1
}

test_nanomsg() {
 github_tar nanomsg nng v2.1.0

 # test depends on string pooling
 sed -i 's|"hello"|send_buf|g' src/supplemental/tls/openssl/openssl_test.c
 sed -i '1s|^|const unsigned char send_buf[] = "hello";\n|' src/supplemental/tls/openssl/openssl_test.c

 replace_line "#include <complex.h>" "" src/supplemental/http/http_conn.c
 replace_line "#include <complex.h>" "" src/supplemental/http/http_server_test.c
 cmake_init -DNNG_ENABLE_TLS=ON -DNNG_TLS_ENGINE=openssl
 make && ctest ${is_CI+ -E 'nng.sp.transport|nng.httpclient|nng.platform.resolver_test' }
}

test_nanopb() {
 github_tar nanopb nanopb nanopb-0.4.9.3
 cd tests
 scons CC=$CC
}

test_ncompress() {
 git_fetch https://github.com/vapier/ncompress 03592d7a4702bb83558b6f1520c2a6a5381374c8 ncompress
 make && make check
}

test_nelua() {
 git_fetch https://github.com/edubart/nelua-lang a58450563e2d2ec49bff499865c8b5cfdf6ff81a nelua
 make CC="$CC" test
}

test_neovim() {
 github_tar neovim neovim v0.10.4
 cmake_init
 make unittest
}

test_nettle() {
 github_tar gnutls nettle nettle_4.0_release_20260205
 autoreconf -fi
 CCPIC=-fpic ./configure --disable-documentation
 make && make check
}

test_nghttp2() {
 github_clone nghttp2 nghttp2 v1.72.0
 cmake_init -DENABLE_LIB_ONLY=ON -DBUILD_STATIC_LIBS=ON -DBUILD_TESTING=ON
 make check
}

test_nghttp3() {
 github_clone ngtcp2 nghttp3 v1.20.0
 use_stdbit '#include <string.h>' lib/nghttp3_qpack.c
 cmake_init -DENABLE_LIB_ONLY=ON
 make check
}

test_nginx() {
 github_tar nginx nginx release-1.31.11
 auto/configure
 make
 cd ../
 git_fetch https://github.com/nginx/nginx-tests 032f56673765ece0547a26bd3d5c4d05bcee5c3e nginx-tests
 prove .
}

test_ngtcp2() {
 github_clone ngtcp2 ngtcp2 v1.27.1
 cmake_init -DENABLE_LIB_ONLY=ON
 make check
}

test_nibble() {
 git_fetch https://github.com/glouw/nibble 08dab5d9520fcb2450a4530d122c302e7f024c64 nibble
 make CC=$CC CFLAGS=-std=c23 nibble
 make TIME= ASAN= -C test
}

test_njs() {
 github_tar nginx njs 1.0.3
 use_stdbit '#include <stdint.h>' src/njs_cutils.h
 NJS_CC_NAME=$CC ./configure
 make test
}

test_nob() {
 git_fetch https://github.com/fuhsnn/nob.h aa89f4588ef4e16d4df354671fe6eb700a978a0b nob
 cd run_tests
 CC="$CC -fdefer-ts" bash ./run.sh
}

test_noplate() {
 git_fetch https://github.com/fuhsnn/noplate 77e7ab9710749c2ab03389db670633b327e5471a noplate
 make test examples
}

test_nqp() {
 github_clone MoarVM MoarVM 2026.12
 use_stdbit '#include "moar.h"' src/core/coerce.c
 use_stdbit '#include "moar.h"' src/core/interp.c
 use_stdbit '#include "moar.h"' src/math/bigintops.c
 perl Configure.pl --cc=$CC --no-mimalloc
 make install
 cd ../

 github_clone Raku nqp 2026.12
 perl Configure.pl --with-moar=$PWD/../MoarVM/install/bin/moar
 make test
}

test_ocaml() {
 github_clone ocaml ocaml 5.5.2
 rm testsuite/tests/lib-unix/unix-sockaddr/sockaddr_cxx.ml
 fix_and_configure --enable-ocamltest
 make -j5  && make -C testsuite parallel -j5
}

test_ogg_vorbis() {
 local LIBOGG=$PWD/libogg_install
 github_tar xiph ogg v1.3.6
 libtoolize
 sh autogen.sh
 fix_and_configure --prefix=$LIBOGG
 make check
 make install
 cd ../

 export PKG_CONFIG_PATH="$LIBOGG/lib/pkgconfig:${PKG_CONFIG_PATH:-}"
 github_tar xiph vorbis v1.3.7
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check
}

test_oniguruma() {
 git_fetch https://github.com/kkos/oniguruma f95747b462de672b6f8dbdeb478245ddf061ca53 oniguruma
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_open62541() {
 github_tar open62541 open62541 v1.5.11
 cmake_init -DUA_BUILD_UNIT_TESTS=ON
 make
 ctest -E "check_pubsub_publisherid|check_pubsub_subscribe|check_pubsub_connection"
}

test_openjpeg() {
 github_tar uclouvain openjpeg v2.5.4
 cmake_init -DBUILD_UNIT_TESTS=ON
 make
 ./bin/bench_dwt
 ./bin/test_sparse_array
}

test_openrc() {
 github_tar OpenRC openrc 0.64.4
 muon_init
 muon_build
 muon_test
}

test_openssh() {
 github_tar openssh openssh-portable V_10_7_P1
 ./configure
 make unit
}

test_openssl() {
 github_tar openssl openssl openssl-3.6.5
 replace_line "#if !defined(__DJGPP__)" "#if 0" test/rsa_complex.c
 ./Configure
 make -j2 && make test HARNESS_JOBS=2
}

test_optparse() {
 git_fetch https://github.com/skeeto/optparse a86877ed301d89a4eb64feb08f23af395aede2ed optparse
 make CC=$CC && ./test
}

test_orangeduck_mpc() {
 git_fetch https://github.com/orangeduck/mpc 1049534fc56b1971345c7aaa792dea55d6f9b7bc mpc
 make CC=$CC check
}

test_packcc() {
 github_tar arithy packcc v3.1.0
 sed -i 's|export CC=gcc|#&|g' tests/test.sh
 sed -i 's| -fsanitize=undefined,address -fno-sanitize-recover=all||g' tests/test.sh
 cmake_init
 make check
}

test_pacman() {
 gitlab_tar gitlab.archlinux.org/pacman pacman v7.1.0
 sed -i "s| '',|& '\\\\n',|g" meson.build
 muon_init
 muon_build
 muon_test
}

test_par() {
 git_fetch https://github.com/prideout/par 68e1215a055ccbeae378dd5969e09d0c79963a4a par
 replace_line "WAI_NOINLINE" "" test/whereami.c
 cmake_run test -Bbuild
 make -C build VERBOSE=1
 ./build/test_*
}

test_parrot() {
 git_fetch https://github.com/parrot/parrot 472c0538637dedfe2fd0f29567d0c26bf9f38edd parrot
 perl Configure.pl --cc=$CC --ld=$CC --link=$CC --linkflags=
 sed -i 's| -fstack-protector-strong||g' Makefile
 make test
}

test_parson() {
 git_fetch https://github.com/kgabis/parson ec53fb6528b45811df9db0db22cab96a94a96a11 parson
 make CC=$CC test
}

test_pdjson() {
 git_fetch https://github.com/skeeto/pdjson 57eb2c440bed243665e35caf418100de0a2c1b3d pdjson
 make CC=$CC test
}

test_pdpmake() {
 github_tar rmyorston pdpmake 2.0.4
 make test
}

test_pegleg() {
 github_tar gpakosz peg 0.1.20
 make test
}

test_perl() {
 github_tar perl perl5 v5.44.0
 # https://github.com/Perl/perl5/blob/80f266d3fc15255d56d2bebebceba52614f04943/.github/workflows/testsuite.yml#L810
 export NO_NETWORK_TESTING=1
 ./Configure -des -Dcc="$CC" -Accflags=-fPIC -Alibs="-lpthread -ldl -lm -lcrypt -lutil -lc" \
   -Alibpth="/usr/local/lib /lib /usr/lib /lib64 /usr/lib64 /lib/x86_64-linux-gnu /usr/lib/x86_64-linux-gnu"
 make -j3 test_prep && HARNESS_OPTIONS=j3 make test_harness
}

test_php() {
 github_tar php php-src php-8.6.0
 replace_line "#elif defined(__GNUC__) || defined(__INTEL_COMPILER) || defined(__SUNPRO_C) || defined(__TINYC__)" "#elif 1" ext/pcre/pcre2lib/sljit/sljitNativeX86_common.c
 replace_line "#elif (defined(__i386__) || defined(__x86_64__)) && defined(__GNUC__)" "#elif 1" Zend/zend_multiply.h
 replace_line "#elif defined(__GNUC__) && defined(__x86_64__)" "#elif 1" Zend/zend_multiply.h
 sed -i 's|#if __has_feature(c_atomic) && defined(__clang__)|#if 1\n#include <stdatomic.h>|g' Zend/zend_atomic.h
 sed -i 's|__c11_atomic_init(|atomic_store(|g' Zend/zend_atomic.h
 sed -i 's|__c11_atomic_|atomic_|g' Zend/zend_atomic.h
 sed -i 's|, __ATOMIC_SEQ_CST||g' Zend/zend_atomic.h

 # don't work in CI https://github.com/php/php-src/blob/17187c4646f3293e1de8df3f26d56978d45186d6/.github/actions/test-linux/action.yml#L40
 ${is_CI+ export SKIP_IO_CAPTURE_TESTS=1 }

 # https://github.com/php/php-src/issues/24752
 rm ext/standard/tests/ini_info/php_ini_loaded_file.phpt

 ./buildconf --force
 fix_configure
 coverage=(--enable-pcntl --enable-zend-test --with-bz2 --with-curl --with-ffi --with-gettext --with-gmp --with-readline --with-sodium --with-zlib ${is_CI- --with-openssl } )
 CFLAGS=-fdisable-visibility ./configure "${coverage[@]}" --enable-huge-code-pages=no

 sed -i 's|run-tests.php|& -j1|g' Makefile
 make test NO_INTERACTION=1
}

test_picohttpparser() {
 github_branch h2o picohttpparser master
 make CFLAGS= test
}

test_pigz() {
 github_tar madler pigz v2.8
 make CC="$CC" test
}

test_pixman() {
 gitlab_tar gitlab.freedesktop.org/pixman pixman pixman-0.46.4
 muon_init -Dmmx=disabled -Dsse2=disabled
 muon_build
 muon_test -t 20
}

test_pngquant() {
 github_clone kornelski pngquant 2.18.0
 sed -i 's|-fno-math-errno||g' ./configure
 sed -i 's|-fno-math-errno||g' ./lib/configure
 ./configure --disable-sse --with-lcms2
 (cd lib && ./configure --disable-sse --with-lcms2)
 make test
}

test_pocketpy() {
 github_tar pocketpy pocketpy v2.1.8
 sed -i 's|project(pocketpy|& C|g' CMakeLists.txt
 sed -i 's|python compileall.py|python3 compileall.py|g' scripts/run_tests.py
 cmake_run ./
 make
 python3 scripts/run_tests.py
}

test_polybenchc() {
 url_tar https://sourceforge.net/projects/polybench/files/polybench-c-4.2.1-beta.tar.gz/download polybenchc
 perl utilities/makefile-gen.pl -cfg .

 for f in `find | grep Makefile | sort`; do
  DIR=`dirname $f`
  make -C `dirname $f` -B CC=$CC
  echo $DIR >> sum.txt
  $DIR/`basename $DIR` 2>&1 | md5sum >> sum.txt
 done
 md5sum sum.txt | grep ac56f9f205ee4ec556b2f221971d749b
}

test_postgres() {
 github_tar postgres postgres REL_19_0
 replace_line "#if defined(__GNUC__) || defined(__INTEL_COMPILER)" "#if 1" src/include/storage/s_lock.h
 replace_line "#if (defined(__x86_64__) || defined(_M_AMD64))" "#if 0" src/include/port/simd.h
 replace_line "#if defined(__GNUC__) || defined(__INTEL_COMPILER)" "#if 1" src/include/port/atomics.h
 replace_line "#if defined(__GNUC__) || defined(__INTEL_COMPILER)" "#if 1" src/include/port/atomics/arch-x86.h
 replace_line "#if defined(__x86_64__) || defined(_M_X64)" "#if 0" src/include/portability/instr_time.h
 replace_line "#if (defined(__x86_64__) || defined(_M_AMD64))" "#if 0" src/include/c.h
 sed -i 's|x86_feature_available(PG_POPCNT)|0|g' src/port/pg_popcount_x86.c
 ./configure
 make && make check
}

test_protobufc() {
 github_tar protobuf-c protobuf-c v1.5.2
 cd build-cmake
 cmake_init -DBUILD_TESTS=ON
 make && ctest
}

test_ptmalloc() {
 git_fetch https://github.com/hustfisher/ptmalloc 5071f650b9c7431d967a60aa0cdca8638c85e18d ptmalloc
 sed -i 's|align_offset(chunk2mem(0))|align_offset(TWO_SIZE_T_SIZES)|g' malloc-private.h
 make CC=$CC SYS_FLAGS=-D_GNU_SOURCE check
}

test_python() {
 github_tar python cpython v3.15.3
 # gnu::section
 replace_line "#if defined(__linux__) && (defined(__GNUC__) || defined(__clang__))" "#if 1" Include/internal/pycore_debug_offsets.h
 # gnu::constructor
 replace_line "#elif defined(__GNUC__) || defined(__clang__)" "#elif 1" Objects/mimalloc/init.c
 # backtrace() need unwind table
 replace_line "#if defined(HAVE_EXECINFO_H) && defined(HAVE_BACKTRACE)" "#if 0" Modules/_testinternalcapi.c

 skip_tests=(
  ${is_CI+ test_asyncio test_socket test_multiprocessing_forkserver }
  test_os # https://github.com/python/cpython/issues/126112
 )
 CFLAGS='-std=c23' ./configure --disable-gil
 make -j3 && ./python -m test -j3 --exclude "${skip_tests[@]}"
}

test_qbe_simplecc() {
 local CCTESTSCRIPT=$(dirname $(realpath $0))/cctest_simplecc.bash

 git_fetch git://c9x.me/qbe.git 180d2eb4157b706dc480bce50ff6d03a65ec334b qbe
 make CC="$CC" check
 cd ../

 git_fetch git://git.simple-cc.org/scc 1aed10eecbb4de8a6096a0ac8535dbf4b39017e6 simplecc
 sed -i "s|^#define QBEBIN \"|#define QBEBIN \"$PWD/../qbe\/|g" include/scc/bits/scc/sys-scc.h
 sed -i 's|bin\[32\]|bin[PATH_MAX]|g' src/cmd/scc-cc/posix/cc.c
 sed -i 's|16sss|16ssl|g' src/libmach/elf/elfprobe.c
 make CC="$CC" HOSTCC="$CC" NOCARET=
 echo 'int puts(const char*); int main(){ puts("hello_world"); return 0; }' > hello.c
 ./bin/scc hello.c -o hello
 ./hello | grep ^hello_world$

 bash $CCTESTSCRIPT

}

test_qman() {
 github_tar plp13 qman v1.5.1
 muon_init -Dtests=enabled
 muon_build
 muon_test
}

test_quickjs() {
 git_fetch https://github.com/bellard/quickjs f0fd61a8dcbd85ab6cacd6fb48bef919c0bb6930 quickjs
 use_stdbit "#include <stdlib.h>" cutils.h
 use_stdbit "#include <stdlib.h>" temporal/temporal.c
 ${is_CI- perl -i -p0e 's|(new Date\()([, \d]+)(\))|\1Date.UTC(\2)\3|g' tests/test_intl.js }
 make CC=$CC test
}

test_rax() {
 git_fetch https://github.com/antirez/rax 1927550cb218ec3c3dda8b39d82d1d019bf0476d rax
 make rax-test
 ./rax-test
}

test_rc() {
 git_fetch https://github.com/rakitzis/rc 418fa950edc3584d7be01c8cb982c39c933bee93 rc
 export YACC=byacc # sometimes make regenerates parse.c (timestamp issue?)
 make check
}

test_redis() {
 github_tar redis redis 8.12.2
 replace_line "#    if defined(__GNUC__) && !(defined(__clang__) && defined(__cplusplus))" "#if 1" src/redismodule.h
 sed -i 's|asm volatile|__asm volatile|g' deps/hdr_histogram/hdr_histogram.c
 convert_atomic_x_fetch deps/hdr_histogram/hdr_histogram.c
 use_stdbit "#include <stdint.h>" deps/hdr_histogram/hdr_histogram.c
 use_stdbit "#include <stdint.h>" src/util.h
 use_stdbit "#include <stdint.h>" src/dict.c
 use_stdbit "#include <stdint.h>" src/hyperloglog.c
 use_stdbit "#include <stdarg.h>" src/server.c
 use_stdbit '#include "server.h"' src/bitops.c
 use_stdbit 'struct redisObject {' src/object.h
 use_stdbit '#include <stdint.h>' src/keymeta.h
 use_stdbit '#include <math.h>' src/object.c
 use_stdbit '#include <math.h>' src/t_hash.c
 use_stdbit '#include <string.h>' src/keymeta.c
 use_stdbit '#include <sys/resource.h>' src/hotkeys.c
 use_stdbit '#include <stdio.h>' modules/vector-sets/hnsw.c
 use_stdbit "#include <stdint.h>" src/fast_float_strtod.c
 use_stdbit "#include \"server.h\"" src/t_set.c
 use_stdbit "#include \"server.h\"" src/t_zset.c
 use_stdbit "#include \"server.h\"" src/zset_btree.c
 use_stdbit '#include \"server.h\"' src/bitroar.c
 sed -i 's|defined(__x86_64__)|0|g' src/crccombine.c
 sed -i 's|defined(__x86_64__)|0|g' src/monotonic.c

 sed -i 's|^#include <x86intrin.h>|//&|g' deps/croaring/include/roaring/portability.h
 use_stdbit '#include <stdint.h>' deps/croaring/include/roaring/portability.h

 sed -i 's|system_backtrace_supported {} {|& return 0|g' tests/support/util.tcl
 shared_redis_valkey_rm_flaky

 sed -i 's|CC = gcc||g' tests/modules/Makefile
 sed -i 's|LD = gcc||g' tests/modules/Makefile
 make V=1 CC=$CC OPTIMIZATION=-O MALLOC=libc
 ./runtest --clients 8

 src/redis-server &
 make -C deps/hiredis test
 src/redis-cli SHUTDOWN NOSAVE
}

test_valkey() {
 github_tar valkey-io valkey 9.2.2
 replace_line "#if defined(__GNUC__) && !(defined(__clang__) && defined(__cplusplus))" "#if 1" src/valkeymodule.h
 sed -i 's|asm volatile|__asm volatile|g' deps/hdr_histogram/hdr_atomic.h
 convert_atomic_x_fetch deps/hdr_histogram/hdr_atomic.h
 use_stdbit "#include <stdint.h>" deps/hdr_histogram/hdr_histogram.c
 sed -i 's|builtin_ctzll|__builtin_ctzll|g' src/hyperloglog.c
 use_stdbit "#include <stdint.h>" src/hyperloglog.c
 use_stdbit "#include <stdarg.h>" src/server.c
 sed -i 's|v = __builtin_bswap64(v)|__asm(\"bswap %0\":\"+r\"(v))|g' src/hashtable.c
 use_stdbit "#include <stdint.h>" src/hashtable.c
 use_stdbit "#include <math.h>" src/networking.c
 use_stdbit "#include <math.h>" src/cluster_legacy.c
 use_stdbit "#include <math.h>" src/t_zset.c
 sed -i 's|__builtin_prefetch(|(void)(|g' src/fbtree.c

 shared_redis_valkey_rm_flaky

 make V=1 CC=$CC OPTIMIZATION=-O MALLOC=libc
 ./runtest --clients 8

 cd deps/libvalkey/tests
 make -C ../ tests
 VALKEY_SERVER=$PWD/../../../src/valkey-server bash test.sh
}

test_rpmalloc() {
 github_tar mjansson rpmalloc 2.1.0
 replace_line "#if defined(__clang__) || defined(__GNUC__)" "#if 1" rpmalloc/rpmalloc.h
 use_stdbit '#include <stdint.h' rpmalloc/rpmalloc.c
 sed -i 's|__builtin_umull_overflow|__builtin_mul_overflow|g' rpmalloc/rpmalloc.c
 python3 configure.py
 sed -i 's|-fno-math-errno||g' build.ninja
 sed -i 's|-ffinite-math-only||g' build.ninja
 sed -i 's|-funsafe-math-optimizations||g' build.ninja
 sed -i 's|-fno-trapping-math||g' build.ninja
 sed -i 's|-ffast-math||g' build.ninja
 $MUON samu -v -j1
 RPMALLOC_TEST_THREADS=2 RPMALLOC_TEST_SCALE=10 ./bin/linux/release/x86-64/rpmalloc-test
}

test_rr() {
 git_fetch https://github.com/glouw/rr 7a090016f80871194d247e0f40032767bd7805d5 rr
 $CC -std=gnu11 roman2.c -o roman2 -lm
 replace_line 'make install' '' test.sh
 sed -i 's|roman2|../&|g' test.sh
 sh test.sh
}

test_rsync() {
 github_tar RsyncProject rsync v3.5.3
 find ./testsuite/ -name '*.py' -exec sed -i "s|'cc'|'"`realpath $CC`"'|g" {} +
 ./configure
 make test
}

test_ruby() {
 github_tar ruby ruby v4.1.0
 rm tool/test/test_commit_email.rb
 sh autogen.sh
 cflags=-fPIC cxxflags=-fPIC ./configure
 sed -i 's| 1000.times do| 500.times do|g' test/ruby/test_refinement.rb # flaky (timeout)
 make check -j4
}

test_rvvm() {
 git_fetch https://github.com/LekKit/RVVM 47c7c7ac46f7aa0c2c5cb28a76907c6f42a47089 rvvm
 sed -i 's|defined(__SSE2__) && defined(__SSE2_MATH__)|1|g' src/util/fpu_lib.c
 make test CC=$CC CFLAGS='-std=c23 -DSDL_DISABLE_IMMINTRIN_H' USE_SDL=2
}

test_s2ntls() {
 github_tar aws s2n-tls v1.7.17
 cmake_init -DCMAKE_EXE_LINKER_FLAGS='-lz -lzstd'
 make && ctest
}

test_samba() {
 github_tar samba-team samba samba-4.25.4
 use_stdatomic '#include <stdarg.h>' third_party/socket_wrapper/socket_wrapper.c
 use_stdatomic '#include <stdarg.h>' third_party/quic_ko_wrapper/quic_ko_wrapper.c
 sed -i 's|elif x.startswith(('\''-m'\'', '\''-f'\''|elif x != '\''-fstack-protector-strong'\'' and x.startswith(('\''-m'\'', '\''-f'\''|g' third_party/waf/waflib/Tools/c_config.py
 replace_line "#if defined(__clang__) || defined(__GNUC__) || defined(__SUNPRO_C)" "#if 1" third_party/heimdal/include/heim_threads.h
 sed -i 's/defined(_MSC_VER) && !defined(__clang__) &&/1||/g' third_party/ngtcp2/lib/ngtcp2_ringbuf.c
 fix_samba_configure buildtools/wafsamba/generic_cc.py
 ./configure --without-json --without-ad-dc --enable-selftest --without-ldap --without-ldb-lmdb --without-ads --with-shared-modules='!vfs_snapper,!vfs_nfs4acl_xattr'
 LD_LIBRARY_PATH=$PWD/bin/default/lib/util:$PWD/bin/default/libcli/util:$PWD/bin/default/librpc:$PWD/bin/default/nsswitch/libwbclient:$PWD/bin/default/source3:$PWD/bin/default/source3/libsmb make quicktest -j4
}

test_scrapscript() {
 git_fetch https://github.com/tekknolagi/scrapscript 986e0fbbcb497bea22875006d4c60dd3809a0cff scrapscript
 python3 compiler_tests.py
}

test_sdl3() {
 github_tar libsdl-org SDL release-3.4.22
 replace_line "void \*alloca(size_t);" "#include <alloca.h>" include/SDL3/SDL_stdinc.h
 replace_line "#if defined(HAVE_GCC_ATOMICS) || defined(HAVE_GCC_SYNC_LOCK_TEST_AND_SET)" "#if 1" src/atomic/SDL_spinlock.c
 use_stdatomic '#include "SDL_internal.h"' src/atomic/SDL_spinlock.c
 sed -i 's|__sync_lock_test_and_set|atomic_exchange|g' src/atomic/SDL_spinlock.c
 sed -i 's|__sync_lock_release(lock)|atomic_store(lock, 0)|g' src/atomic/SDL_spinlock.c
 cmake_init -DCMAKE_C_FLAGS=-DSTBI_NO_SIMD
 make && ctest
}

test_sds() {
 git_fetch https://github.com/antirez/sds 5347739b1581fcba74fd5cab1fc21d2aef317d71 sds
 make sds-test && ./sds-test
}

test_shapelib() {
 github_tar OSGeo shapelib v1.6.3
 cmake_init
 make && ctest
}

test_shoco() {
 git_fetch https://github.com/gzm55/shoco 78e124ab25261e77b98aa83c726275ba789879b7 shoco
 replace_line "#if defined(_M_X64) || defined (_M_AMD64) || defined (__x86_64__)" "#if 0" shoco.c
 make check
}

test_slimcc_c2y() {
 github_branch fuhsnn slimcc c2y-port
 ln -s platform/linux-glibc-generic.c platform.c
 make test-stage2
}

test_slre() {
 git_fetch https://github.com/cesanta/slre b92b363aa7a7814b8d224f1007503802d702872a slre
 $CC unit_test.c slre.c -o unit_test
 ./unit_test
}

test_smaz() {
 git_fetch https://github.com/antirez/smaz 2f625846a775501fb69456567409a8b12f10ea25 smaz
 sed -i 's|gcc|$(CC)|g' Makefile
 make && ./smaz_test
}

test_sokol() {
 git_fetch https://github.com/floooh/sokol efeb77603e24daea7d1dd6445b9358bb5d82533b sokol
 sed -i 's|floooh/dcimgui|floooh/dcimgui --branch v1.93.0|g' tests/ext/CMakeLists.txt
 cd tests
 cmake_init -DSOKOL_BACKEND=SOKOL_GLCORE
 make && ./sokol-test
}

test_soxr() {
 github_tar chirlu soxr 0.1.3
 cmake_init
 make && ctest
}

test_sqlite() {
 github_tar sqlite sqlite version-3.55.0
 use_stdatomic '# define SQLITE_ATOMIC_INTRINSICS 1' src/sqliteInt.h
 CC_FOR_BUILD="$CC" CFLAGS=-D_GNU_SOURCE ./configure
 make fuzztest tcltest
}

test_squashfuse() {
 github_tar vasi squashfuse 0.6.6
 use_stdatomic '#include <stdint.h>' common.h
 use_stdatomic '#include <stddef.h>' ll.c
 libtoolize
 sh autogen.sh
 fix_and_configure
 make check
}

test_stc() {
 git_fetch https://github.com/stclib/STC 7928d53440aa2df51d434d5fed8d314df1fb371f stc
 muon_init
 muon_build
 muon_test
}

test_stream() {
 git_fetch https://github.com/jeffhammond/STREAM 6703f7504a38a8da96b353cadafa64d3c2d7a2d3 stream
 "$CC" stream.c && ./a.out | grep 'avg error less than'
}

test_talloc() {
 github_tar samba-team samba talloc-2.6.0
 cd lib/talloc
 fix_samba_configure ../../buildtools/wafsamba/generic_cc.py
 ./configure
 LD_LIBRARY_PATH=$PWD/bin/default/lib/talloc make check
}

test_tcl() {
 github_tar tcltk tcl core-9-1-0
 ./unix/configure
 rm ./tests/socket.test # fails under su
 ${is_CI+ rm tests/httpProxy.test } # flaky
 make test | tee __testlog
 grep -P -q '^all.tcl.*Failed\t0$' __testlog
}

test_tcpdump() {
 github_tar the-tcpdump-group tcpdump tcpdump-4.99.7
 cmake_init
 make && make check
}

test_tdb() {
 github_tar samba-team samba tdb-1.4.16
 cd lib/tdb
 fix_samba_configure ../../buildtools/wafsamba/generic_cc.py
 ./configure
 LD_LIBRARY_PATH=$PWD/bin/default/lib/tdb make check
}

test_tinf() {
 git_fetch https://github.com/jibsen/tinf 57ffa1f1d5e3dde19011b2127bd26d01689b694b tinf
 cmake_init
 make && ctest
}

test_tinycbor() {
 github_tar intel tinycbor v7.1
 cmake_init -DBUILD_TESTING=ON -DBUILD_EXAMPLES=ON -DBUILD_TOOLS=ON
 make && ctest
}

test_tinycc() {
 local CCTESTSCRIPT=$(dirname $(realpath $0))/cctest_tinycc.bash

 git_fetch https://github.com/Tiny-C-Compiler/tinycc-mirror-repository ec246b34fea6d0ff5851f954194a9cfa392067ce tinycc
 sed -i 's|CC_\$cc_name|CC_gcc|g' configure # for 'make test' with gcc
 ./configure
 make

 if gcc --version; then
  make CC=gcc test
 else
  make -C tests/tests2
 fi

 bash $CCTESTSCRIPT
}

test_tinycthread() {
 git_fetch https://github.com/gyrovorbis/tinycthread 8e41fc8f738e2075e9a2b01e9bba772fa78be609 tinycthread
 cmake_init -DTINYCTHREAD_ENABLE_TESTS=ON
 make && ctest
}

test_tinyexpr() {
 github_tar codeplea tinyexpr v1.1.1
 make CC=$CC smoke_pr
}

test_tinyobjloaderc() {
 git_fetch https://github.com/syoyo/tinyobjloader-c 0f8ea84a0da616790b476912e1ccc641f36b463e tinyobjloaderc
 sed -i 's| ../tinyobj_loader_c.h acutest.h$||g' test/Makefile
 make test
}

test_tinyregexc() {
 git_fetch https://github.com/kokke/tiny-regex-c f2632c6d9ed25272987471cdb8b70395c2460bdb tinyregexc
 sed -i 's|python|&3|g' Makefile
 make CC=$CC test
}

test_tinyscheme() {
 github_tar RodionGork tinyscheme v21.03
 make CC="$CC"
 bash run-tests.sh
}

test_tomlc17() {
 github_tar cktan tomlc17 R261109
 wget -O - https://github.com/toml-lang/toml-test/releases/download/v2.2.0/toml-test-v2.2.0-linux-amd64.gz | gunzip -c > test/stdtest/toml-test
 chmod +x test/stdtest/toml-test
 sed -i 's|^go install.*$||g' test/stdtest/run.sh
 sed -i 's|^toml-test|./&|g' test/stdtest/run.sh
 find . -name 'Makefile' -exec sed -i 's|-fsanitize=address,undefined||g' {} +
 make CC=$CC test
}

test_tomsfastmath() {
 git_fetch https://github.com/libtom/tomsfastmath ff658f73881a887d1fd6e71d748f08a202e8ccb2 tomsfastmath
 sed -i 's|typedef unsigned long      fp_word __attribute__ ((mode(TI)))|typedef _BitInt(128) fp_word|g' src/headers/tfm.h
 make test_standalone
 ./test
}

test_toxcore() {
 github_clone TokTok c-toxcore v0.2.25
 libtoolize
 autoreconf -fi
 fix_and_configure
 make check
}

test_toybox() {
 github_tar landley toybox 0.8.15
 replace_line "#define QUIET" "#define QUIET = 0" lib/portability.h
 replace_line "  default n" "  default y" toys/pending/awk.c
 replace_line "  default n" "  default y" toys/pending/expr.c
 replace_line "  default n" "  default y" toys/pending/diff.c
 replace_line "  default n" "  default y" toys/pending/tr.c
 make CC="$CC" HOSTCC="$CC" defconfig
 make CC="$CC" HOSTCC="$CC"
 make CC="$CC" HOSTCC="$CC" tests
}

test_tweetnacl() {
 git_fetch https://github.com/sbp/tweetnacl-tools 9d1fc3e19d72d857dc952ddd5c8b5e0e18258ac8 tweetnacl
 make CC=$CC
 make CC=$CC test
}

test_umka() {
 github_tar vtereshkov umka-lang v2.0
 sed -i "s|^gcc |$CC |g" tests/lib/build_lib_linux.sh
 sed -i 's|__attribute__((always_inline)) inline||g' src/umka_vm.c
 sed -i 's|/bin/sh|&\nset -e|g' test_linux.sh
 make CC=$CC
 mv build umka_linux
 sh test_linux.sh
}

test_unqlite() {
 github_tar symisc unqlite 1.2.1
 cmake_init
 make && ctest
}

test_uriparser() {
 github_tar uriparser uriparser uriparser-1.0.3
 cmake_init -DURIPARSER_BUILD_DOCS=OFF -DURIPARSER_BUILD_TESTS=ON
 make VERBOSE=1 && ctest
}

test_utf8h() {
 git_fetch https://github.com/sheredom/utf8.h 7b5bb1c6da23e990769c81c55d90a7ee6a42cedc utf8h
 replace_line "#elif defined(__clang__) || defined(__GNUC__) || defined(__TINYC__)" "#elif 1" test/utest.h
 replace_line "#elif defined(__clang__) || defined(__GNUC__)" "#elif 1" utf8.h
 "$CC" test/main.c -I./ -o run_tests
 ./run_tests
}

test_utf8proc() {
 github_tar JuliaStrings utf8proc v2.12.0
 cmake_init -DUTF8PROC_ENABLE_TESTING=ON
 make && ctest
}

test_uthash() {
 github_tar troydhanson uthash v2.4.0
 make -C tests
}

test_utillinux() {
 github_tar util-linux util-linux v2.42.4
 replace_line "# define __attribute__(_arg_)" "" include/c.h
 use_stdbit '#include <stdlib.h>' libblkid/src/superblocks/btrfs.c
 sh autogen.sh
 fix_and_configure
 make check ${is_CI+ TESTS_OPTIONS="--exclude='kill/decode'" TESTS_PARALLEL= }
}

test_uzlib() {
 github_tar pfalcon uzlib v2.9.5
 make -C tests test
}

test_vim() {
 github_tar vim vim v9.2.0000
 ./configure
 make && make testtiny
}

test_vlc() {
 github_tar videolan vlc 3.0.24
 libtoolize
 autoreconf -fi
 fix_configure
 CFLAGS=-fdisable-visibility ./configure --disable-lua --disable-avcodec --disable-swscale
 touch src/revision.txt
 replace_line "# ifdef __GNUC__" "#if 1" src/modules/bank.c
 make check
}

test_wamr() {
 github_tar wasm-micro-runtime wasm-micro-runtime WAMR-2.4.6
 find . -name CMakeLists.txt -exec sed -i 's|set (CMAKE_C_FLAGS "${CMAKE_C_FLAGS} -mindirect-branch-register")||g' {} +
 replace_line '#elif defined(__GNUC__)' '#elif 1' core/shared/platform/include/platform_wasi_types.h #aligned
 replace_line '#elif defined(__GNUC__) || defined(__clang__)' '#elif 1' core/shared/mem-alloc/ems/ems_gc_internal.h #packed
 sed -i 's|defined(BH_HAS_STD_ATOMIC)|1|g' core/shared/platform/include/platform_api_extension.h #stdatomic
 cd tests/wamr-test-suites
 bash test_wamr.sh -s spec -b -t fast-interp -M
 bash test_wamr.sh -s spec -b -t fast-interp -p
 bash test_wamr.sh -s spec -b -t classic-interp -E
 bash test_wamr.sh -s spec -b -t fast-interp -N
}

test_wasm3() {
 github_tar wasm3 wasm3 v0.9.1-beta.1
 sed -i 's|#  ifdef __linux__|#if 1\n#include <stdint.h>\n|g' source/wasm3_defs.h
 use_stdbit2 "#include <limits.h>" source/m3_exec.h
 mkdir build
 $CC -O3 -g0 -s -Isource -Dd_m3HasWASI source/*.c platforms/app/main.c -lm -o build/wasm3
 cd test
 python3 run-wasi-test.py
 python3 run-spec-test.py
}

test_wget() {
 url_lz https://ftpmirror.gnu.org/gnu/wget/wget2-2.3.0.tar.lz wget
 fix_and_configure
 make check
}

test_whitedb() {
 url_tar https://github.com/priitj/whitedb/releases/download/v0.8.0alpha/whitedb-0.8-alpha.tar.gz whitedb
 replace_line '#elif defined(__GNUC__)' '#elif 1' Db/dblock.c
 sed -i 's|__sync_bool_compare_and_swap(ptr, oldv|__builtin_compare_and_swap(ptr, \&oldv|g' Db/dblock.c
 fix_and_configure
 make check
}

test_wolfssl() {
 github_tar wolfSSL wolfssl v5.9.6-stable
 cmake_init
 make && ctest
}

test_wren() {
 git_fetch https://github.com/wren-lang/wren 99d2f0b8fc2686134b32b18166e037639f7e9f2c wren
 bash .travis.sh
}

test_wuffs() {
 github_tar google wuffs v0.4.0-alpha.10
 sed -i 's|Building (C)|Build CC:$CC|g' ./build-example.sh
 ./build-example.sh convert-to-nia
 ./build-example.sh gifplayer
 ./build-example.sh mzcat
 ./build-example.sh stb-imagedumper
 ./build-example.sh zcat
 CXX=clang++ ./build-example.sh crc32 #required for tests below

 # taken from build-all.sh
 script/print-mzcat-checksums.sh | diff --unified test/mzcat-checksums-of-data.txt /dev/stdin
 script/print-nia-checksums.sh | diff --unified test/nia-checksums-of-data.txt /dev/stdin
}

test_xterm() {
 github_tar ThomasDickey xterm-snapshots xterm-415
 ./configure
 make
 make check
}

test_xxhash() {
 github_tar Cyan4973 xxHash v0.8.4
 make CC=$CC DISPATCH=0 check
}

test_xz() {
 github_tar tukaani-project xz v5.8.5
 cmake_init
 make && make test
}

test_yajl() {
 git_fetch https://github.com/lloyd/yajl 5e3a7856e643b4d6410ddc3f84bc2f38174f2872 yajl
 cmake_init
 make && make test
}

test_yash() {
 github_tar magicant yash 2.62
 ./configure
 sed -i 's| docs$||g' Makefile
 ${is_CI+ sed -i 's| sigquit[1-8]-p.tst||g' tests/Makefile } # extremely slow in CI
 ${is_CI+ sed -i 's| sigrtmin[1-8]-y.tst||g' tests/Makefile } # fail in CI
 ${is_CI+ sed -i 's| trap-y.tst||g' tests/Makefile } # fail in CI
 make test
}

test_yyjson() {
 github_tar ibireme yyjson 0.13.0
 cmake_init -DYYJSON_BUILD_TESTS=ON
 make && ctest
}

test_zlib() {
 github_tar madler zlib v1.4
 CFLAGS=-fPIC ./configure
 replace_line 'LDSHARED=cc -shared' 'LDSHARED=$(CC) -shared' Makefile
 make test
}

test_zlibng() {
 github_tar zlib-ng zlib-ng 2.3.3
 ./configure --without-optimizations
 make && make test
}

test_zsh() {
 url_xz https://sourceforge.net/projects/zsh/files/zsh/5.9.3/zsh-5.9.3.tar.xz zsh
 libtoolize
 autoreconf -fi
 ./configure
 sed -i 's/stat.mdd link=no/stat.mdd link=static/g' config.modules # Required to pass D07multibyte.ztst
 make && make check
}

test_zstd() {
 github_tar facebook zstd v1.6.0
 replace_line "#if defined(__ELF__) && defined(__GNUC__)" "#if 1" lib/decompress/huf_decompress_amd64.S
 make check
}

test_zuo_chezscheme() {
 github_clone cisco ChezScheme v10.4.1

 cd zuo
 ./configure
 make check
 cd ../

 ./configure ZUO=$PWD/zuo/zuo LZ4=-llz4 ZLIB=-lz CFLAGS= --pb
 ./zuo/zuo pb kernel

cat << EOF > hello.scm
(display "hello_world\n")
(exit)
EOF
 pb/bin/pb/scheme hello.scm | grep ^hello_world$
}

test_zydis() {
 git_fetch https://github.com/zyantific/zydis 4dccded0896c210b605fad30e14548870aa27ff3 zydis
 cmake_init
 make && ctest
}

build_7zip() {
 github_tar ip7z 7zip 26.06
 sed -i 's|__sync_add_and_fetch|__builtin_atomic_arith_add|g' C/Threads.c
 sed -i 's|__sync_sub_and_fetch|__builtin_atomic_arith_sub|g' C/Threads.c
 sed -i 's|#include <stdlib.h>|&\n#include <stdint.h>|g' C/Alloc.c
 sed -i 's|#include <string.h>|&\n#include <stdint.h>|g' C/MtDec.c
 sed -i 's|#define MY_CPU_AMD64||g' C/CpuArch.h
 sed -i 's|#define MY_CPU_X86||g' C/CpuArch.h
 cd CPP/7zip/Bundles/Alone2
 make -f makefile.gcc CC=$CC CXX=clang++

 ./_o/7zz a test.7z makefile.gcc
 ./_o/7zz t test.7z
 ./_o/7zz e test.7z -otest
 cmp -b makefile.gcc test/makefile.gcc
}

build_bc() {
 url_lz https://ftpmirror.gnu.org/gnu/bc/bc-1.08.2.tar.lz bc
 ./configure
 make

 echo "scale=4; 7/8" | bc/bc | grep '^.8750$'
}

build_cairo() {
 gitlab_tar gitlab.freedesktop.org/cairo cairo 1.18.6
 muon_init -Dtests=disabled
 muon_build
}

build_canfestival() {
 git_fetch https://github.com/beremiz/canfestival c41b9cc7224398cc8f5a3b853f3743b395d02222 canfestival
 cmake_init
 make
}

build_canopennode() {
 github_tar CANopenNode CANopenNode v4.1
 make -C example
}

build_chipmunk2d() {
 git_fetch https://codeberg.org/slembcke/Chipmunk2D 5b45034a8761518800e03dd79f33c3aad0bf7fee chipmunk2d
 sed -i 's|-ffast-math||g' CMakeLists.txt
 cmake_init
 make VERBOSE=1
}

build_dash() {
 git_fetch https://kernel.googlesource.com/pub/scm/utils/dash/dash 0a896bfccbefdd5e79ae8ef6061f7e17e20c03f4 dash
 sh autogen.sh
 ./configure
 make

 echo 'echo hello_world' > hello.sh
 src/dash hello.sh | grep ^hello_world$
}

build_dnsmasq() {
 github_tar imp dnsmasq v2.93test4
 make
}

build_dropbear() {
 github_tar mkj dropbear DROPBEAR_2026.95
 use_stdbit '#pragma once' src/libcrux_mlkem768_sha3.h
 LTM_CFLAGS=-O3 ./configure
 make
}

build_duktape() {
 url_xz https://github.com/svaarala/duktape/releases/download/v2.7.0/duktape-2.7.0.tar.xz duktape
 make -f Makefile.cmdline
 ./duk mandel.js | md5sum | grep 627cd86f0a4255e018c564f86c6d0ab3
}

build_ellipsis() {
 git_fetch https://codeberg.org/gustedt/ellipsis d118cae1bdebb81af595bdb8a91eeafe70317c34 ellipsis
 cd sources
 sed -i "s|'-std=gnu2x'|-std=gnu23 -ffake-always-inline|g" Makefile-options
 make distclean
 make

 echo 'Rev(1,2,3)' | ./ellipsis -xc - -D'Rev(X,...)=__VA_TAIL__()__VA_OPT__(,)X' | grep '^3,2,1$'
}

build_erlang() {
 github_tar erlang otp OTP-29.2.1
 replace_line "#  if defined(__GNUC__)" "#if 1" erts/include/internal/ethread.h
 replace_line "#if defined(__GNUC__)" "#if 1" erts/include/internal/ethread_inline.h
 CFLAGS='-O -fPIC' ./configure --enable-bootstrap-only
 OTP_TINY_BUILD=true make

cat << EOF > hello.erl
-module(hello).
-export([fn/0]).
fn() -> io:fwrite("hello_world\n").
EOF
 ./bootstrap/bin/erlc  hello.erl
 ./bootstrap/bin/erl -noshell -s hello fn -s init stop | grep ^hello_world$
}

build_fenster() {
 git_fetch https://github.com/zserge/fenster e700581dfb7956dd161aee44fc0cff0663e789a1 fenster
 cd examples
 make -C drawing-c
 make -C input-c
 make -C minimal-c
 make -C sound-c
 CFLAGS='-include ctype.h' make -C doom-c/ -f Makefile.fenster
}

build_foot() {
 codeberg_tar dnkl foot 1.29.0
 muon_init
 use_stdbit '#include <stdlib.h>' composed.c
 use_stdbit '#include <stdlib.h>' key-binding.c
 use_stdbit '#include <string.h>' sixel.c
 use_stdbit '#include <string.h>' render.c
 muon_build
}

build_fossil() {
 github_tar drhsqlite fossil-mirror version-2.28
 use_stdatomic '# define SQLITE_ATOMIC_INTRINSICS 1' extsrc/sqlite3.c
 sed -i 's|# define SQLITE_ATOMIC_INTRINSICS|# define SQLITE_MEMORY_BARRIER atomic_thread_fence(memory_order_seq_cst)\n# define SQLITE_ATOMIC_INTRINSICS|' extsrc/sqlite3.c
 CC_FOR_BUILD=$CC ./configure
 make
}

build_freetype() {
 gitlab_tar gitlab.freedesktop.org/freetype freetype VER-2-15-0
 cmake_init
 make
}

build_gcc() {
 url_bz https://ftpmirror.gnu.org/gnu/gcc/gcc-4.7.4/gcc-4.7.4.tar.bz2 gcc47
 fix_configure
 sed -i 's/^\s*struct ucontext/ucontext_t/g' ./libgcc/config/i386/linux-unwind.h
 mkdir buildonly && cd "$_"
 MAKEINFO=true ../configure --enable-languages=c,c++ --disable-multilib --disable-bootstrap
 make

cat << EOF > hello.cpp
#include <stdio.h>
class H { public: H(){printf("hello");} ~H(){puts("_world");} };
int main() { H h; }
EOF

 ./gcc/xgcc -B./gcc/ -fno-exceptions hello.cpp -o hello
 ./hello | grep ^hello_world$
}

build_glfw() {
 github_tar glfw glfw 3.5.1
 cmake_init -DGLFW_BUILD_WAYLAND=ON -DGLFW_BUILD_X11=ON
 make
}

build_greatest() {
 github_tar silentbicycle greatest v1.5.0
 make
 (./example || true) | grep 'Pass: 173, fail: 35, skip: 23.'
 ./example_no_runner | grep 'Pass: 1, fail: 0, skip: 0.'
 (./example_no_suite || true) | grep 'Pass: 1, fail: 1, skip: 1.'
 (./example_shuffle || true) | grep 'Pass: 1064, fail: 2, skip: 0.'
 ./example_trunc | grep 'Pass: 11, fail: 0, skip: 0.'
}

build_htop() {
 github_tar htop-dev htop 3.5.3
 sh autogen.sh
 ./configure
 make
}

build_i3() {
 github_tar i3 i3 4.25.1
 muon_init -Dbuildtype=release
 muon_build
}

build_joe() {
 github_tar joe-editor joe releases/joe-4.8
 libtoolize
 autoreconf -fi
 ./configure
 make
 ./joe/joe -h | grep 'Joe'\''s Own Editor'
}

build_kilo() {
 git_fetch https://github.com/antirez/kilo 323d93b29bd89a2cb446de90c4ed4fea1764176e kilo
 make
}

build_lacc() {
 local CCTESTSCRIPT=$(dirname $(realpath $0))/cctest_lacc.bash

 git_fetch https://github.com/larmel/lacc 30839843daaff9d87574b5854854c9ee4610cdcd lacc
 ./configure --prefix=$PWD/install
 make
 make install

 echo 'int puts(const char*); int main(){ puts("hello_world"); return 0; }' > hello.c
 ./install/bin/lacc hello.c -o hello
 ./hello | grep ^hello_world$

 bash $CCTESTSCRIPT
}

build_libev() {
 #url_tar https://dist.schmorp.de/libev/libev-4.33.tar.gz libev
 #fix_and_configure

 git_fetch https://github.com/xorangekiller/libev-git 133466456124d23cca1d355423c77dd98ec91211 libev
 cmake_init
 make
}

build_libharu() {
 github_tar libharu libharu v2.4.6
 cmake_init -DLIBHPDF_EXAMPLES=ON
 make
}

build_liblzf() {
 git_fetch https://github.com/nemequ/liblzf fb25820c3c0aeafd127956ae6c115063b47e459a liblzf
 autoreconf -fi
 ./configure
 make
 cp ./configure ./test
 ./lzf -c ./test
 ! ls ./test
 ./lzf -d ./test.lzf
 cmp -b ./test ./configure
}

build_libsoldout() {
 git_fetch https://github.com/faelys/libsoldout f5402a2bec63240f2ca19ade3fd5a2a6bc7788cb libsoldout
 make
 LD_PRELOAD=./libsoldout.so ./mkd2html README.md | md5sum | grep 2a491880db5edc51da64d52eea545a7d
}

build_liburing() {
 github_tar axboe liburing liburing-2.15
 sed -i 's|__builtin_clz(x)|({__asm("bsrl %0,%0; xorl $31,%0":"+r"(x)); x;})|g' src/setup.c
 use_stdatomic '#include <stdio.h>' test/35fa71a030ca.c
 use_stdatomic '#include <stdio.h>' test/double-poll-crash.c
 ./configure
 make
 ${is_CI+ exit 0 } # tests fail in CI

 # these fail with gcc -O0
 skips=( connect.c futex.c kallsyms.c pollfree.c read-before-exit.c recv-msgall-stream.c send_recvmsg.c )
 for f in ${skips[@]}; do sed -i "/$f/d" test/Makefile; done
 make runtests
}

build_luajit() {
 git_fetch https://github.com/LuaJIT/LuaJIT b82d612fe6d4d9901e63cb9fb9d7ddd201b03180 luajit
 sed -i 's|-O2 |-O2 -DLUAJIT_NO_UNWIND |g' src/Makefile
 replace_line "#if defined(__GNUC__) || defined(__clang__) || defined(__psp2__)" "#if 1" src/lj_def.h
 use_stdbit "#include <stdlib.h>" src/lj_def.h
 make CC=$CC

 echo 'print("hello_world")' > hello.lua
 src/luajit hello.lua | grep ^hello_world$
}

build_lynx() {
 github_tar ThomasDickey lynx-snapshots v2-9-3a
 ./configure
 make
}

build_mandoc() {
 git_fetch https://github.com/salewski/mandoc-mirror c4d5e9919789e8443edff932ebc09e417a79d136 mandoc
 replace_line 'CC=cc' 'CC=$CC' ./configure
 ./configure
 make
 # make regress
}

build_mg() {
 github_tar troglobit mg v5.0
 sh ./autogen.sh
 fix_and_configure
 make
}

build_microui() {
 git_fetch https://github.com/rxi/microui 0850aba860959c3e75fb3e97120ca92957f9d057 microui
 cd demo
 # from build.sh
 $CC main.c renderer.c ../src/microui.c -I../src -std=c11 -lSDL2 -lGL -lm -O3 -g -DSDL_DISABLE_IMMINTRIN_H
}

build_miniaudio() {
 github_tar mackron miniaudio 0.11.26
 cmake_init -DCMAKE_C_FLAGS=-DMA_DR_MP3_NO_SIMD
}

build_mksh() {
 git_fetch https://github.com/MirBSD/mksh 341752823184238dc9b2b0a22b48da984f25442d mksh
 sh Build.sh

 echo 'echo hello_world' > hello.sh
 ./mksh hello.sh | grep ^hello_world$
}

build_nano() {
 url_xz https://ftpmirror.gnu.org/gnu/nano/nano-9.4.tar.xz nano
 ./configure && make
}

build_nanovg() {
 git_fetch https://github.com/memononen/nanovg ce3bf745eb2d2dbc14a50bf2446783f691ac4353 nanovg
 perl -i -p0e 's|(links { \"GL\", \"GLU\", \"m\", \"GLEW\" }\n)\n|\1defines { \"NANOVG_GLEW\" }\n|g' premake4.lua
 premake4 gmake
 cd build && make
}

build_ncurses() {
 github_tar ThomasDickey ncurses-snapshots v6_6_20261226
 ./configure
 make V=1
}

build_nolibc() {
 local LINUX_SRC=$PWD/linux

 git clone --filter=blob:none --no-checkout --depth 1 --sparse https://github.com/torvalds/linux --branch v7.1
 cd linux
 git sparse-checkout set arch/x86/ include/uapi/ include/linux/ scripts/ tools/include/nolibc/
 git checkout
 sed -i 's|__builtin_memcpy|memcpy|g' tools/include/nolibc/stdio.h
 make headers ARCH=x86_64 HOSTCC=$CC KBUILD_USERHOSTCFLAGS= >/dev/null
 cd ../

 git clone $SRC_DIR slimcc-nolibc
 cd slimcc-nolibc
 mkdir -p $LINUX_SRC/usr/lib/slimcc
 cp -r ./slimcc_headers/include $LINUX_SRC/usr/lib/slimcc/
 sed 's|LINUX_SRC|'\"$LINUX_SRC\"'|g' ./platform/linux-nolibc.c > platform.c
 make

cat << EOF > tmp.c
#include <stdio.h>
int main(int argc, char **argv) {
  char buf[16];
  if (argc == 2 && fgets(buf, sizeof(buf), stdin))
    printf("%s_%s", argv[1], buf);
}
EOF
 ./slimcc tmp.c && echo world | ./a.out hello | grep ^hello_world$
}

build_nuklear() {
 github_tar Immediate-Mode-UI Nuklear 4.13.2
 rm -r demo/sfml_opengl*
 find demo/sdl*/Makefile -exec sed -i 's|std=c89 |std=c89 -DSDL_INLINE=__inline |g' {} +
 find demo/*/sdl/Makefile -exec sed -i 's|std=c89 |std=c89 -DSDL_INLINE=__inline |g' {} +
 sed -i 's|CFLAGS+=|CFLAGS+=-DSDL_DISABLE_IMMINTRIN_H |g' demo/rawfb/sdl/Makefile
 use_stdbit "#include <X11/Xlib.h>" demo/rawfb/x11/nuklear_xlib.h
 sed -i 's|-std=c99|-DSTBI_NO_SIMD -std=c99|g' demo/glfw_opengl2/Makefile
 sed -i 's|-fsanitize=address||g' demo/sdl_vulkan/Makefile
 make CC=$CC demos
}

build_oksh() {
 github_tar ibara oksh oksh-7.9
 sh ./configure --cc=$CC
 make

 echo 'echo hello_world' > hello.sh
 ./oksh hello.sh | grep ^hello_world$
}

build_ooclang() {
 git_fetch https://github.com/ooc-lang/rock 079f9b970e2bf33bfa613c670c3d88cea99ac26e ooc
 sed -i 's|${URL}|https://github.com/ooc-lang/rock/releases/download/v0.9.10/rock-0.9.10-bootstrap-only.tar.bz2|g' utils/download-bootstrap.sh
 echo sed -i ''\''s|"gcc", 3|"'$CC'", '$(echo $CC|wc -m)'-1|g'\''' build/c-source/ooc/rock/rock/frontend/drivers/CCompiler.c >> utils/download-bootstrap.sh
 sed -i 's|"gcc"|"'$CC'"|g' source/rock/frontend/drivers/CCompiler.ooc
 sed -i 's| -j4||g' Makefile

 make rescue CC=$CC GCC=$CC EXTERNAL_GC=1

 echo '"hello_world" println()' > hello.ooc
 bin/rock hello.ooc
 ./hello | grep ^hello_world$
}

build_pcc() {
 local DIR=$PWD/pcc_install
 git_fetch https://github.com/PortableCC/pcc ecd056f2e318cc812921879b172db40482266678 pcc
 ./configure --prefix=$DIR
 make
 make install
 cd ../

 git_fetch https://github.com/PortableCC/pcc-libs f2155b9a3c1c930c3470afa9d896013e07d68927 pcc-libs
 ./configure --prefix=$DIR
 make
 make install

cat << EOF > hello.c
#include <stdio.h>
int main() { puts("hello_world"); return 0; }
EOF
 $DIR/bin/pcc hello.c -o hello
 ./hello | grep ^hello_world$
}

build_pharo() {
 github_clone pharo-project pharo-vm v10.3.13
 sed -i 's/defined(__GNUC__)/1/g' extracted/vm/src/common/heartbeat.c
 sed -i 's/defined(__GNUC__) || defined(__clang__)/1/g' extracted/vm/include/common/sqAtomicOps.h
 sed -i 's|sqCompareAndSwap(async\[i\].inProgress,0,|__builtin_compare_and_swap(\&async[i].inProgress,\&(long){},|g' extracted/vm/src/common/sqTicker.c
 sed -i 's|extern void sqLowLevelMFence(void);|#define sqLowLevelMFence() asm volatile ("mfence")|g' extracted/vm/include/common/sqMemoryFence.h
 cmake_init -DFEATURE_LIB_GIT2=OFF -DFEATURE_LIB_CAIRO=OFF
 make

 cd build/vm
 wget https://files.pharo.org/get-files/140/pharoImage-x86_64.zip
 unzip pharoImage-x86_64.zip
 ./pharo --headless ./Pharo*.image eval "Transcript show: 'hello_world'; cr. Smalltalk snapshot: false andQuit: true." | grep ^hello_world
}

build_plmpeg() {
 git_fetch https://github.com/phoboslab/pl_mpeg c871f2be022ece7ef4f64230b4fb8e1fb9eb6023 pl_mpeg
 make CFLAGS='-std=gnu99 -DSDL_DISABLE_IMMINTRIN_H' extract player_sdl player_gl
}

build_pngcrush() {
 url_xz https://sourceforge.net/projects/pmt/files/pngcrush/1.8.13/pngcrush-1.8.13.tar.xz/download pngcrush
 make CC=$CC CFLAGS=-std=c90
}

build_q2rtx() {
 github_clone NVIDIA Q2RTX v1.8.1
 replace_line "#if (defined __GNUC__)" "#if 1" inc/common/intreadwrite.h
 replace_line "#define inline __inline" "" inc/shared/config.h
 sed -i 's|-msse2 -mfpmath=sse||g' CMakeLists.txt
 cmake_init -DUSE_SYSTEM_CURL=on -DUSE_SYSTEM_OPENAL=on -DUSE_SYSTEM_SDL2=on -DUSE_SYSTEM_ZLIB=on -DCONFIG_BUILD_GLSLANG=no \
  -DCMAKE_C_FLAGS='-DSTBI_NO_SIMD -DSTBIR_NO_SIMD -DSDL_DISABLE_IMMINTRIN_H -fms-anonymous-structs'
 make
}

build_qoi() {
 git_fetch https://github.com/phoboslab/qoi ffb2d2cb74a1de60819b21b939f7209aa53e91c1 qoi
 git_fetch https://github.com/nothings/stb 2c980bb59875b0d32144a71867fbdebb2f77cd20 stb
 cd ../
 CFLAGS='-Istb/ -DSTBI_NO_SIMD' make conv
 ./qoiconv stb/tests/pngsuite/16bit/basi6a16.png out.qoi
 ./qoiconv out.qoi out.png
 ./qoiconv out.png out2.qoi
 cmp -b out.qoi out2.qoi
}

build_quake3e() {
 github_tar ec- Quake3e 2026-10-14
 sed -i 's|Snd_Memset|Snd_Memset_unused|g' code/unix/linux_snd.c
 make CC=$CC V=1 CFLAGS=-DSDL_DISABLE_IMMINTRIN_H
}

build_racket() {
 github_tar racket racket v9.4
 replace_line "#ifdef MZ_CAS_AVAILABLE" "#if 1" racket/src/bc/src/mzrt_cas.inc
 sed -i 's|__sync_bool_compare_and_swap(addr, old|__builtin_compare_and_swap(addr, \&old|g' racket/src/bc/src/mzrt_cas.inc
 make bc-base

cat << EOF > hello.scm
(display "hello_world\n")
(exit)
EOF
 racket/bin/racketbc -f hello.scm | grep ^hello_world$
}

build_raylib_raygui() {
 github_tar raysan5 raylib 6.2
 use_stdbit "#include <string.h>" src/external/sinfl.h
 sed -i 's|#define DR_MP3_ONLY_SIMD||g' src/external/dr_mp3.h

 make CC=$CC CUSTOM_CFLAGS='-DSTBI_NO_SIMD -DSTBIR_NO_SIMD' -C src/ PLATFORM=PLATFORM_DESKTOP RAYLIB_LIBTYPE=STATIC -B
 make CC=$CC CUSTOM_CFLAGS='-DSTBI_NO_SIMD -DSTBIR_NO_SIMD' -C examples/ PLATFORM=PLATFORM_DESKTOP -B
 make CC=$CC CUSTOM_CFLAGS='-DSTBI_NO_SIMD -DSTBIR_NO_SIMD' -C src/ PLATFORM=PLATFORM_DESKTOP RAYLIB_LIBTYPE=SHARED -B

 cd ../
 github_tar raysan5 raygui 5.0
 make CC=$CC -C examples RAYLIB_PREFIX=../../raylib/ -B
}

build_sox() {
 git_fetch https://github.com/rbouqueau/SoX f3094754a7c2a7e55c35621d20fa9945736e72df sox
 libtoolize -ci
 autoreconf -fi
 fix_and_configure
 ./configure
 make
}

build_speex() {
 github_tar xiph speex Speex-1.2.1
 libtoolize
 sh autogen.sh
 fix_and_configure && make
}

build_speexdsp() {
 github_tar xiph speexdsp SpeexDSP-1.2.1
 libtoolize
 sh autogen.sh
 fix_and_configure && make
}

build_stb() {
 git_fetch https://github.com/nothings/stb 2c980bb59875b0d32144a71867fbdebb2f77cd20 stb
 sed -i 's|-DSTB_DIVIDE_TEST|-DSTB_DIVIDE_TEST -DSTBI_NO_SIMD -DSTBIR_NO_SIMD|g' tests/Makefile
 sed -i 's|$(CC) $(INCLUDES) $(CPPFLAGS) -std=c++0x test_cpp_compilation.cpp -lm -lstdc++||g' tests/Makefile
 make -C tests
}

build_tin() {
 github_tar ThomasDickey tin-beta-snapshots v2_6_7-20260917
 ./configure
 make build
}

build_tinybasic() {
 git_fetch https://github.com/slviajero/tinybasic 86ec458ca3dac9d156ce23bfa28a99f1f39ca656 tinybasic
 cd Basic2/Posix
 $CC basic.c runtime.c -lm
 ./a.out ../../examples/12systems/hello.bas | grep '^Hello World$'
}

build_tree() {
 github_tar Old-Man-Programmer tree 2.3.2
 make && ./tree
}

build_vedis() {
 git_fetch https://github.com/symisc/vedis 005e6be398fc905123ac61b45a4fbabff5fbff71 vedis
 "$CC" vedis_intro.c vedis.c && ./a.out | md5sum | grep 075febcdc6b0b3a5b73bc89a39b3bb1d
}

build_wayst() {
 git_fetch https://github.com/91861/wayst 273a2824f4961f7c7d49692bf502a04c52e1a564 wayst
 sed -i 's|-fshort-enums|& -DSTBI_NO_SIMD -DSTBIR_NO_SIMD|g' Makefile
 make mode=quick
}

build_wflz() {
 git_fetch https://github.com/ShaneYCG/wflz e742c4bad7b3427fb3eeb1fc5af361af9d517a66 wflz
 sed -i 's|(CXX)|(CC)|g' example/Makefile
 make -C example/
 example/wflz example/testdata/lorem2.txt
}

build_wlroots_sway() {
 github_tar swaywm sway 1.11
 sed -i 's|__PRETTY_FUNCTION__|__FUNCTION__|g' include/log.h

 mkdir subprojects && cd "$_"
 gitlab_tar gitlab.freedesktop.org/wlroots wlroots 0.19.3
 use_stdbit '#include <assert.h>' types/data_device/wlr_data_offer.c
 cd ../../

 muon_init
 muon_build
}

build_yquake2() {
 github_tar yquake2 yquake2 QUAKE2_8_81
 make CC=$CC CFLAGS='-DSTBI_NO_SIMD -DSDL_DISABLE_IMMINTRIN_H'
}

build_zig() {
 github_branch fuhsnn zig wasm2c-stack
 sed -i 's/stack-size=0x1000000/stack-size=0x4000000/g' bootstrap.c
 cp lib/zig.h stage1/
 "$CC" bootstrap.c -o _bootstrap
 ./_bootstrap
 ./zig2 test --show-builtin
}

build_zopfli() {
 github_tar google zopfli zopfli-1.0.3
 cmake_init
 make
}

bootstrap_musl() {
 local ROOT_DIR=$PWD/musl_build

 git_fetch https://github.com/ifduyue/musl 35ae119d772ca38e23cb04d03c978b89aa8334f1 musl
 rm -r src/complex/ include/complex.h
 replace_line "#if __GNUC__ > 3" "#if 1" include/stddef.h
 AR=ar RANLIB=ranlib sh ./configure --target=x86_64-linux-musl --prefix=$ROOT_DIR --includedir=$ROOT_DIR/usr/include --syslibdir=/dev/null
 make install
 cd ../

 git clone $SRC_DIR slimcc-musl && cd slimcc-musl
 mkdir -p $ROOT_DIR/lib/slimcc
 cp -r ./slimcc_headers/include $ROOT_DIR/lib/slimcc/
 sed 's|ROOT_DIR|'\"$ROOT_DIR\"'|g' ./platform/linux-musl-bootstrap.c > platform.c
 make -f Makefile test-all
 cd ../

 git_fetch https://repo.or.cz/libc-test.git ec48b04fdfb31167e16449104a6b7a78728b6d56 libc-test
 sed -e 's|-frounding-math||g' config.mak.def > config.mak

 skips=(
  src/functional/strptime.c
  src/functional/wordexp.c
  src/math/fmal.c
  src/math/powf.c
  src/regression/regex-backref-oob.c
  src/regression/regexec-backref.c
  src/functional/crypt.c

  src/functional/tgmath.c # need _Complex
  ${is_CI+ src/regression/sigaltstack.c } # flaky
 )
 rm -f ${skips[@]}

 make CC=$PWD/../slimcc-musl/slimcc-stage2
 make | grep ^PASS$
}

bootstrap_uclibcng() {
 local ROOT_DIR=$PWD/uclibcng_build

 github_tar sabotage-linux kernel-headers v6.12.77-1
 make ARCH=x86_64 prefix= DESTDIR=$PWD/../linuxhdr/ install
 cd ../

 github_tar wbx-github uclibc-ng v1.0.58
 sed -i 's|dN|dM|g' extra/scripts/gen_bits_syscall_h.sh
 sed -i 's|:$(DEVEL_PREFIX)|:$(PREFIX)$(DEVEL_PREFIX)|g' Makefile.in
 sed -i 's|:$(RUNTIME_PREFIX)|:$(PREFIX)$(RUNTIME_PREFIX)|g' Makefile.in
 replace_line '#ifdef\t__GNUC__' '#if 1' include/alloca.h
 replace_line '#if defined __GNUC__ && __GNUC__ >= 2' '#if 1' include/byteswap.h
 replace_line '# if defined __GNUC__ && __GNUC__ >= 2' '#if 1' libc/sysdeps/linux/common/bits/sigset.h
 replace_line '#if __GNUC_PREREQ (3,1)' '#if 1' include/sys/cdefs.h
 sed -i 's|# define __inline||g' include/sys/cdefs.h
 replace_line '#if __GNUC__' '#if 1' libc/misc/ftw/ftw.c
 sed -i 's|defined __ICC|1|g' include/libc-symbols.h
 sed -i 's|__GNUC__ < 2|(defined(__GNUC__) \&\& &)|g' include/glob.h
 perl -i -p0e 's|int rename\(const char \*oldpath, const char \*newpath\)\n\{\n\t_syscall5|static inline _syscall5|g' libc/sysdeps/linux/common/rename.c
 perl -i -p0e 's|\treturn renameat2|int rename\(const char \*oldpath, const char \*newpath\)\n\{\n\treturn renameat2|g' libc/sysdeps/linux/common/rename.c
 sed -i 's|int \*status|void*status|g' libc/sysdeps/linux/common/wait4.c
 sed -i 's|status = sw|(int*)&|g' libc/sysdeps/linux/common/wait4.c
 perl -i -p0e 's|__asm__ \("mov %rax, %rcx\\n\\t"\s+"neg %rcx"|__asm("neg %%eax;mov %%eax,%0":"=r"(err_no)|g' libc/sysdeps/linux/x86_64/__syscall_error.c

 config=(
  HAS_GLIBC_CUSTOM_STREAMS HAS_HEXADECIMAL_FLOATS HAS_UCHAR HAS_WCHAR # for slimcc build-test
  # for test suite
  USE_NETLINK SUPPORT_AI_ADDRCONFIG HAS_PROGRAM_INVOCATION_NAME HAS_FTW HAS_NFTW HAS_UTMPX HAS_UTMP HAS_ARGP HAS_SHA256_CRYPT_IMPL HAS_SHA512_CRYPT_IMPL SUSV2_LEGACY
  # HAS_LIBICONV HAS_RESOLVER_SUPPORT HAS_LOCALE BUILD_ALL_LOCALE # for disabled tests
  SUSV4_LEGACY # utime.h
 )
 for i in ${config[@]}; do echo UCLIBC_$i=y >> extra/Configs/defconfigs/x86_64/defconfig; done

 make CC=$CC HOSTCC=$CC CC_IPREFIX=$SRC_DIR/slimcc_headers/include KERNEL_HEADERS=$PWD/../linuxhdr/include/ PREFIX=$ROOT_DIR ARCH=x86_64 defconfig
 make CC=$CC HOSTCC=$CC CC_IPREFIX=$SRC_DIR/slimcc_headers/include KERNEL_HEADERS=$PWD/../linuxhdr/include/ PREFIX=$ROOT_DIR ARCH=x86_64 install
 cd ../
 cp -r ./linuxhdr/include/* $ROOT_DIR/usr/x86_64-linux-uclibc/usr/include/

 git clone $SRC_DIR slimcc-uclibcng
 cd slimcc-uclibcng
 mkdir -p $ROOT_DIR/usr/x86_64-linux-uclibc/lib/slimcc
 cp -r ./slimcc_headers/include $ROOT_DIR/usr/x86_64-linux-uclibc/lib/slimcc/
 mkdir -p $ROOT_DIR/usr/x86_64-linux-uclibc/lib/slimcc/platform_fix/
 cp -r ./slimcc_headers/platform_fix/linux_uclibcng $ROOT_DIR/usr/x86_64-linux-uclibc/lib/slimcc/platform_fix/
 sed 's|ROOT_DIR|'\"$ROOT_DIR/usr/x86_64-linux-uclibc/\"'|g' ./platform/linux-uclibcng-bootstrap.c > platform.c
 rm test/atomic*.c test/tls*.c
 sed -i 's|$(OBJS_S2) $(LDFLAGS) -lm|$(OBJS_S2) $(LDFLAGS)|g' Makefile
 make -f Makefile test-all STG2_FLAGS=-DBOOTSTRAP_NO_FENV
 cd ../

 git_fetch https://github.com/wbx-github/uclibc-ng-test e685c50e1dd57e0364ab780a95b0d0e6c6c5243e uclibc-ng-test
 sed -i 's| strdupa |strdup|g' test/string/tester.c
 cd test/
 rm -r dlopen nptl pthread tls math # pthread/tls/math not built
 rm -r iconv regex/tst-regexloc.c # skipped in upstream https://downloads.uclibc-ng.org/reports/
 rm -r locale locale-mbwc # not in upstream test log?
 rm inet/tst-ethers*.c mmap/mmap2.c stat/stat-loop256.c # nonexistent /dev/*
 rm misc/tst-msgctl.c misc/tst-semctl.c misc/tst-shmctl.c # permission issues
 rm string/test-ffs.c # nested function

 rm inet/tst-getni2.c inet/tst-res.c # fail with unknwon reason
 cd ../

 make CC=$PWD/../slimcc-uclibcng/slimcc-stage2 test
}

cctest_lcc() {
 local SCRIPT=$(dirname $(realpath $0))/cctest_lcc.bash
 git_fetch https://github.com/drh/lcc 2b5cf358d9aa6759923dd7461f2df7f7f2a28471 lcc
 bash $SCRIPT
}

cctest_pcctests() {
 local SCRIPT=$(dirname $(realpath $0))/cctest_pcc.bash
 git_fetch https://github.com/PortableCC/pcc-tests c8f67dd5cc30a4445d13d0a15034ac52629baba3 pcc-tests
 bash $SCRIPT
}

cctest_wacc() {
 local SCRIPT=$(dirname $(realpath $0))/cctest_wacc.bash
 git_fetch https://github.com/nlsandler/writing-a-c-compiler-tests ae12014d2dec14488f3f80d14df4b6d8e4634d7d wacc_tests
 bash $SCRIPT
}

# utilities

fix_configure() {
 find . -name 'configure' -exec $GSED -i 's|^\s*lt_prog_compiler_wl=$|lt_prog_compiler_wl=-Wl,|g' {} +
 find . -name 'configure' -exec $GSED -i 's|^\s*lt_prog_compiler_pic=$|lt_prog_compiler_pic=-fPIC|g' {} +
 find . -name 'configure' -exec $GSED -i 's|^\s*lt_prog_compiler_static=$|lt_prog_compiler_static=-static|g' {} +
}

fix_and_configure() {
 fix_configure
 ./configure "$@"
}

fix_samba_configure() {
 sed -i 's|from waflib.Tools import |& gcc, |g' $1
 sed -i 's|conf.generic_cc_common_flags|conf.gcc_common_flags|g' $1
}

# Follow https://stackoverflow.com/a/62864075
cmake_init_flags=(
 -DCMAKE_C_COMPILER=$CC
 -DCMAKE_C_STANDARD_DEFAULT=17
 -DCMAKE_C_EXTENSIONS_DEFAULT=ON
 -DCMAKE_C90_STANDARD_COMPILE_OPTION=-std=c89
 -DCMAKE_C99_STANDARD_COMPILE_OPTION=-std=c99
 -DCMAKE_C11_STANDARD_COMPILE_OPTION=-std=c11
 -DCMAKE_C17_STANDARD_COMPILE_OPTION=-std=c17
 -DCMAKE_C23_STANDARD_COMPILE_OPTION=-std=c23
 -DCMAKE_C90_EXTENSION_COMPILE_OPTION=-std=gnu89
 -DCMAKE_C99_EXTENSION_COMPILE_OPTION=-std=gnu99
 -DCMAKE_C11_EXTENSION_COMPILE_OPTION=-std=gnu11
 -DCMAKE_C17_EXTENSION_COMPILE_OPTION=-std=gnu17
 -DCMAKE_C23_EXTENSION_COMPILE_OPTION=-std=gnu23
 -DCMAKE_C_COMPILE_FEATURES="c_std_90;c_std_99;c_std_11;c_std_17;c_std_23"
 -DCMAKE_C_COMPILE_OPTIONS_PIC=-fPIC
 -DCMAKE_C_COMPILE_OPTIONS_PIE=-fPIE
 -DCMAKE_PREFIX_PATH=/usr/lib/x86_64-linux-gnu
)

cmake_init() {
 mkdir cmakebuild
 cd cmakebuild
 cmake ../ ${cmake_init_flags[@]} "$@"
}

cmake_run() {
 cmake ${cmake_init_flags[@]} "$@"
}

muon_init() {
 $MUON setup "$@" muonbuild
}

muon_build() {
 $MUON -C muonbuild samu -v -j1
}

muon_test() {
 $MUON -C muonbuild test -v -j1 "$@"
}

replace_line() {
 sed -i s/^"$1"$/"$2"/g "$3"
}

wget_timeout_noretry() {
 wget -c -T30 -t2 $@
}

wget_loop() {
 local URL="$1"

 while ! wget_timeout_noretry $URL -O "$2"; do
  if echo $URL | grep -q 'ftpmirror.gnu.org'; then
   URL=`echo $URL | sed -e 's|ftpmirror.gnu.org|mirrors.edge.kernel.org|g'`
   continue
  fi

  exit 1
 done
}

get_tar() {
  mkdir "$2"
  local F="$2".tar"$1"

  if ! [ -f $F ]; then
   wget_loop "$3" $F
  fi
  tar -xf $F -C "$2" --strip-components=1
  cd "$2"
}

github_branch() {
  git clone --depth 1 --recurse-submodules --shallow-submodules --branch "$3" https://github.com/"$1"/"$2"
  cd "$2"
}

github_clone() {
  git clone --depth 1 --recurse-submodules --shallow-submodules --branch "$3" https://github.com/"$1"/"$2"
  cd "$2"
}

git_fetch() {
 mkdir -p "$3" && cd "$3"
 git init
 if git remote add origin "$1"; then
   git fetch --depth 1 origin "$2"
   git checkout FETCH_HEAD
 else
   git checkout -f "$2"
 fi
}

codeberg_tar() {
 get_tar .gz "$2" https://codeberg.org/"$1"/"$2"/archive/"$3".tar.gz
}

github_tar() {
 get_tar .gz "$2" https://github.com/"$1"/"$2"/archive/refs/tags/"$3".tar.gz
}

gitlab_tar() {
 get_tar .bz "$2" https://"$1"/"$2"/-/archive/"$3"/"$2"-"$3".tar.bz2
}

url_tar() {
 get_tar .gz "$2" "$1"
}

url_bz() {
 get_tar .bz "$2" "$1"
}

url_lz() {
 get_tar .lz "$2" "$1"
}

url_xz() {
 get_tar .xz "$2" "$1"
}

shared_binutils() {
 url_lz https://ftpmirror.gnu.org/gnu/binutils/binutils-2.47.tar.lz binutils
 sed -i 's|^# define __attribute__(x)$||g' include/ansidecl.h
}

shared_muon() {
 git_fetch https://github.com/muon-build/muon 0c04fa42705e39929d3bf0992c89db0d43103693 muon
 cat << EOF >> src/script/runtime/toolchains.meson
toolchain.register_compiler(
    'slimcc',
    inherit: 'posix',
    linker: 'ld',
    detect: func(out str) -> int
        return 'slimcc' in out ? 100 : 0
    endfunc,
    handlers: {
        'print_search_dirs': ['-print-search-dirs'],
    },
)
EOF
 sh ./bootstrap.sh build
 build/muon-bootstrap setup -Dlibpkgconf=disabled ${1:-} build
 build/muon-bootstrap -C build samu
}

shared_redis_valkey_rm_flaky() {
 tests=(
  tests/unit/cluster/*
  tests/unit/maxmemory.tcl
  tests/unit/expire.tcl
  tests/unit/introspection.tcl
  tests/unit/hashexpire.tcl
  tests/integration/rdb.tcl
  tests/unit/shutdown.tcl
  tests/unit/type/hash-field-expire.tcl
  tests/unit/hotkeys.tcl
  tests/unit/moduleapi/cluster.tcl
  tests/integration/redis-cli.tcl
  tests/integration/replication.tcl
  tests/integration/replication-rdbchannel.tcl
  tests/unit/type/stream-cgroups.tcl
  tests/unit/scripting.tcl
  tests/unit/type/set.tcl
  tests/unit/slowlog.tcl
 )
 rm -f ${tests[@]}
}

ci_muon() {
 shared_muon -Dman-pages=disabled -Dmeson-docs=disabled -Dmeson-tests=disabled -Dwebsite=disabled
 build/muon -C build install
 cd ../ && rm -rf muon
}

ci_libtool() {
 url_xz https://ftpmirror.gnu.org/gnu/libtool/libtool-2.5.4.tar.xz __libtool
 fix_and_configure
 make install -j4
 cd ../ && rm -rf __libtool
}

ci_libtool_muon() {
 ci_muon && ci_libtool
}

use_stdatomic() {
 sed -i 's|^'"$1"'|#include <stdatomic.h>\n'"$1"'|g' "$2"

 sed -i 's|__ATOMIC_RELAXED|memory_order_relaxed|g' "$2"
 sed -i 's|__ATOMIC_CONSUME|memory_order_consume|g' "$2"
 sed -i 's|__ATOMIC_ACQUIRE|memory_order_acquire|g' "$2"
 sed -i 's|__ATOMIC_RELEASE|memory_order_release|g' "$2"
 sed -i 's|__ATOMIC_ACQ_REL|memory_order_acq_rel|g' "$2"
 sed -i 's|__ATOMIC_SEQ_CST|memory_order_seq_cst|g' "$2"

 sed -i 's|__atomic_load_n|atomic_load_explicit|g' "$2"
 sed -i 's|__atomic_store_n|atomic_store_explicit|g' "$2"

 sed -i 's|__atomic_exchange_n|atomic_exchange_explicit|g' "$2"

 sed -i 's|__atomic_clear|atomic_flag_clear_explicit|g' "$2"
 sed -i 's|__atomic_test_and_set|atomic_flag_test_and_set_explicit|g' "$2"
 sed -i 's|__atomic_signal_fence|atomic_signal_fence|g' "$2"
 sed -i 's|__atomic_thread_fence|atomic_thread_fence|g' "$2"

 sed -i 's|__atomic_fetch_add|atomic_fetch_add_explicit|g' "$2"
 sed -i 's|__atomic_fetch_sub|atomic_fetch_sub_explicit|g' "$2"
 sed -i 's|__atomic_fetch_or|atomic_fetch_or_explicit|g' "$2"
 sed -i 's|__atomic_fetch_xor|atomic_fetch_xor_explicit|g' "$2"
 sed -i 's|__atomic_fetch_and|atomic_fetch_and_explicit|g' "$2"

 sed -i 's|__sync_synchronize()|atomic_thread_fence(memory_order_seq_cst)|g' "$2"

 convert_atomic_x_fetch "$2"
}

convert_atomic_x_fetch() {
 sed -i 's|__atomic_add_fetch|__builtin_atomic_arith_add|g' "$1"
 sed -i 's|__atomic_sub_fetch|__builtin_atomic_arith_sub|g' "$1"
 sed -i 's|__atomic_or_fetch|__builtin_atomic_arith_or|g' "$1"
 sed -i 's|__atomic_xor_fetch|__builtin_atomic_arith_xor|g' "$1"
 sed -i 's|__atomic_and_fetch|__builtin_atomic_arith_and|g' "$1"

 sed -i 's|__sync_add_and_fetch|__builtin_atomic_arith_add|g' "$1"
 sed -i 's|__sync_sub_and_fetch|__builtin_atomic_arith_sub|g' "$1"
 sed -i 's|__sync_or_and_fetch|__builtin_atomic_arith_or|g' "$1"
 sed -i 's|__sync_and_and_fetch|__builtin_atomic_arith_xor|g' "$1"
 sed -i 's|__sync_xor_and_fetch|__builtin_atomic_arith_and|g' "$1"
}

use_stdbit() {
 sed -i 's|^'"$1"'|#include <stdbit.h>\n'"$1"'|g' "$2"

 sed -i 's|__builtin_ctzll(|(int)stdc_trailing_zeros_ull(|g' "$2"
 sed -i 's|__builtin_ctzl(|(int)stdc_trailing_zeros_ul(|g' "$2"
 sed -i 's|__builtin_ctz(|(int)stdc_trailing_zeros_ui(|g' "$2"
 sed -i 's|__builtin_clzll(|(int)stdc_leading_zeros_ull(|g' "$2"
 sed -i 's|__builtin_clzl(|(int)stdc_leading_zeros_ul(|g' "$2"
 sed -i 's|__builtin_clz(|(int)stdc_leading_zeros_ui(|g' "$2"
 sed -i 's|__builtin_popcountll(|(int)stdc_count_ones_ull(|g' "$2"
 sed -i 's|__builtin_popcountl(|(int)stdc_count_ones_ul(|g' "$2"
 sed -i 's|__builtin_popcount(|(int)stdc_count_ones_ui(|g' "$2"
}

use_stdbit2() {
 sed -i 's|^'"$1"'|#include <stdbit.h>\n'"$1"'|g' "$2"

 sed -i 's|__builtin_ctzll|(int)stdc_trailing_zeros_ull|g' "$2"
 sed -i 's|__builtin_ctzl|(int)stdc_trailing_zeros_ul|g' "$2"
 sed -i 's|__builtin_ctz|(int)stdc_trailing_zeros_ui|g' "$2"
 sed -i 's|__builtin_clzll|(int)stdc_leading_zeros_ull|g' "$2"
 sed -i 's|__builtin_clzl|(int)stdc_leading_zeros_ul|g' "$2"
 sed -i 's|__builtin_clz|(int)stdc_leading_zeros_ui|g' "$2"
 sed -i 's|__builtin_popcountll|(int)stdc_count_ones_ull|g' "$2"
 sed -i 's|__builtin_popcountl|(int)stdc_count_ones_ul|g' "$2"
 sed -i 's|__builtin_popcount|(int)stdc_count_ones_ui|g' "$2"
}

# run a test

if [[ $(type -t "$1") != function ]]; then
  echo 'expected a test name'
  exit 1
fi

$1
