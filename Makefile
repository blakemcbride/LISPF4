# Makefile for GNU Make on Linux (32 or 64 bit)

# compile for 32 bit machine (works on 64 bit machines too)
#M32 = -m32

LAST_UPDATE_YEAR = 2026
LAST_UPDATE_MONTH = 12
LAST_UPDATE_DAY = 4

# Set defaults
PARMS = -DCELLS=200000 -DATOMS=6000 -DSTACK=3000 -DARRAY=12000

OPT = -O3
#OPT = -g -Og

# The F2C output emulates FORTRAN EQUIVALENCE by casting between pointer types
# -- e.g. "#define n ((integer *)equiv_2)" over a "real" array, and the
# ((integer *)&b_1.arg) aliases of the /B/ common block.  That is precisely the
# access pattern type-based alias analysis assumes cannot happen, and -O2/-O3
# turn it on.  Correctness first: switch it off.  (gcc reports ~44 such sites.)
ALIAS = -fno-strict-aliasing

CFLAGS = -Dstricmp=strcasecmp $(OPT) $(ALIAS) $(M32) $(PARMS) -DYEAR=$(LAST_UPDATE_YEAR) -DMONTH=$(LAST_UPDATE_MONTH) -DDAY=$(LAST_UPDATE_DAY)

# NEVER regenerate the C from the FORTRAN.  Lispf41.f, Lispf42.f, F4COM.FOR
# and lispf4.orig are reference-only originals; the C has been hand-modified
# (F2C runtime removed, dynamic allocation added, portability and correctness
# fixes) and re-running F2C would destroy all of it.  The explicit rules below
# are commented out, but a live ".f.c" suffix rule was not enough on its own:
# make chains suffix rules, so lispf41.o <- lispf41.c <- lispf41.f is a path it
# will happily take, and on a case-insensitive filesystem (macOS, Windows)
# stat("lispf41.f") finds Lispf41.f.  Cancel the inference outright.
# An empty recipe: the .c IS the source of truth, so there is simply nothing
# to do.  (A failing recipe would break the build on a case-insensitive
# filesystem whenever the .f happened to check out newer.)
%.c : %.f ;

.SUFFIXES:
.SUFFIXES: .c .o


# basic.img is built by loading these into bare.img -- see script.2.  Without
# them as prerequisites, editing a .lisp file produced no rebuild and no
# message, and the stale image was silently kept.
LISPSRC = basic1.lisp basic2.lisp io1.lisp func1.lisp debug1.lisp \
          debug2.lisp edit.lisp makef.lisp ilisp.lisp history.lisp

basic.img : bare.img script.2 $(LISPSRC)
	./lispf4 bare.img <script.2

bare.img : lispf4 SYSATOMS script.1
	./lispf4 -x <script.1


lispf4 : lispf41.o lispf42.o auxillary.o
	gcc -o $@ $(M32) $(OPT) $^ -lm

lispf41.o lispf42.o auxillary.o : f2c.h lispf4.h

#lispf41.c : lispf41.f
#	f2c -onetrip -A -h $<

#lispf42.c : lispf42.f
#	f2c -onetrip -A -h -E $<


# Regression suite.  See tests/README.md.
test : basic.img
	./tests/run-tests.sh

# Debug build: no optimisation, full symbols, sanitizers where available.
# If libasan/libubsan are not installed the link will fail -- either install
# them (dnf install libasan libubsan) or drop -fsanitize=... below and use gdb.
# Several Bugs-01.md findings (notably B7) only show up under the sanitizers.
DBGFLAGS = -g -O0 -fsanitize=address,undefined,float-cast-overflow -fno-omit-frame-pointer

lispf4dbg : lispf41.c lispf42.c auxillary.c f2c.h lispf4.h
	gcc -o $@ $(DBGFLAGS) $(ALIAS) -Dstricmp=strcasecmp $(M32) $(PARMS) \
	    -DYEAR=$(LAST_UPDATE_YEAR) -DMONTH=$(LAST_UPDATE_MONTH) -DDAY=$(LAST_UPDATE_DAY) \
	    lispf41.c lispf42.c auxillary.c -lm

debug : lispf4dbg

# Run the suite against the debug build:  make testdebug
testdebug : lispf4dbg basic.img
	LISPF4=./lispf4dbg ./tests/run-tests.sh

clean:
	rm -f *~ *.o core *.bak
	rm -rf tests/.work

realclean: clean
	rm -f lispf4 lispf4dbg *.img
