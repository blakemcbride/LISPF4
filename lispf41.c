/* lispf41.f -- translated by f2c (version 20000704).
   You must link the resulting object file with the libraries:
	-lf2c -lm   (in that order)
*/

#include "f2c.h"
#include "lispf4.h"
#include <stdio.h>
#include <math.h>


#define SHOWINT(x)	fprintf(stderr, #x " = %d\n", x)


/* Parameter-stack (JACK/JILL) guard.  The only general test the interpreter
   makes is at the top of EVAL (L1600), and it reserves HILLW = HILL-150 slots
   per *call*.  Every loop that pushes one slot per element of user data -- an
   argument list, a LAMBDA list, a PROG variable list, an EVALA a-list -- must
   re-test the bound itself or it runs off the end of both heap blocks.  The
   60-slot reserve matches the one EVALA/APPLYA already used and leaves room
   for SYSERROR to run.  Callers jump to L25095 ("PDL full", ERRTYP 15). */
#define TOPS_FULL()	(jaan_1.tops >= jaan_1.hill - 60)


static int shostk_(void);


/* Common Block Declarations */

struct {
    integer narea, jbytes, ibytes, bytes, chdiv, maxint, maxbig, maxrec, 
	    natomp, nfreep, jbp, numbp, nfreet, numadd, npname, nfreeb, natom,
	     nstack, nhtab, bignum, ismall, dpnp, dpname, ipromp, nathsh, 
	    nbytes, nchtyp, nbmess, maxmes, iresol, ipower;
    real bigmax, fuzz;
    integer garbs, cgarbs, ngarbs, agarbs;
    real rmax;
} a_;

#define a_1 a_

struct {
    integer arg, arg2, arg3, alist__, form, temp1, temp2, temp3, i1cons, 
	    i2cons, nargs, nil, a000, apply, eval, fncell, fexpr, funarg, 
	    lambda, array, string, substr, lispx, nlambd, unboun, prog, quote,
	     expr, error, sform, sinter, subarg, dotat, t, subr0, subr11, 
	    subr1, subr2, subr3, subr, fsubr, ip, jp, ipp, jpp, middl, abup1, 
	    cht, chr, numgen, unused, brlev, brflg, iflg1, iflg2, isplft;
    logical ibreak;
    integer errtyp, iobuff, maxlun, lunsys, lunins, lunuts, maxpar, itabwg, 
	    lunin, rdpos, lmargr, margr, lunut, prtpos, lmarg, marg, levell, 
	    levelp, dreg[7], abuff[160], rdbuff[160], prbuff[160], buff[160], 
	    imess[400];
    real *pname;
    integer *pnp, *htab, *stack;
} b_;

#define b_1 b_

struct {
    integer *car, *cdr, chtab[256];
} carcdr_;

#define carcdr_1 carcdr_

struct {
    integer space, lpar, rpar, ilbchr, irbchr, strchr, iqchr, ubr, dot, itchr,
	     iplus, iminus, ifig[10], atend, softbr, echar, nochar;
} chars_;

#define chars_1 chars_

struct {
    integer *jill, *jack, env, tops, hill, hillw;
} jaan_;

#define jaan_1 jaan_

struct {
    integer protxt[80], prolen;
} prompt_;

#define prompt_1 prompt_

/* Table of constant values */

static integer c__20 = 20;
static integer c__22 = 22;
static integer c__17 = 17;
static struct { integer fill; char val[4+1]; char fill2[3]; } c_b8_st = { 0,
	"_   " };
#define c_b8 c_b8_st.val
static integer c__1 = 1;
static integer c__0 = 0;
static integer c__7 = 7;
static integer c__19 = 19;
static integer c__6 = 6;
static integer c__26 = 26;
static integer c__9 = 9;
static integer c__2 = 2;
static integer c_n5 = -5;
static integer c_n10 = -10;
static integer c_n20 = -20;
static integer c__3 = 3;
static integer c__5 = 5;
static integer c__14 = 14;
static integer c__21 = 21;
static integer c__18 = 18;
static integer c__4 = 4;
static integer c__27 = 27;
static integer c__12 = 12;
static integer c__13 = 13;
static integer c__23 = 23;
static integer c__11 = 11;
static integer c__16 = 16;
static integer c__40 = 40;

/* ******HEART       (HEART OF INTERPRETER) */
/* Subroutine */ int lispf4_(integer *iree)
{
    /* System generated locals */
    integer s__1;
    integer i__1, i__2, i__3, i__4, i__5, i__6, i__7, i__8, i__9, i__10;
    static real equiv_2[1];

    /* Local variables */
    extern integer garb_(integer *);
    static integer icar, icdr, main, ireg;
#define args  ((integer *)&b_1.arg)  /* ((integer *)&b_1) */
    extern /* Subroutine */ int apop_(integer *);
    static integer imax;
    extern integer cons_(integer *, integer *);
#define narr (equiv_2)
#define ires  ((integer *)&b_1.arg)  /* ((integer *)&b_1)  */
    extern /* Subroutine */ int mess_(integer *);
    static integer iret;
    extern /* Subroutine */ int apop2_(integer *, integer *), prin1_(integer *
	    );
    static integer i__, j, k, l;
#define n ((integer *)equiv_2)
    extern integer iread_(integer *);
    static real r__, s, eltrv;
/*   E11: the ordering predicates need a wider comparison than REAL -- see  */
/*   L12040, L12200 and L12210.                                             */
    static doublereal dr, ds;
    static doublereal iqa, iqb, iqr;
    extern integer xcall_(integer *, integer *), openf_(integer *), subpr_(
	    integer *, integer *, integer *), equal_(integer *, integer *), 
	    getpn_(integer *, integer *, integer *, integer *), ccprint_(
	    integer *, integer *), ratom_(
	    integer *, integer *);
    static integer index;
#define iotab ((integer *)&b_1.lunin)	/*  ((integer *)&b_1 + 65)  */
#define rargs  ((real *)&b_1.arg)  /* ((real *)&b_1)  */
    extern integer mknum_(integer *);
    extern /* Subroutine */ int fpush_(integer *);
    static integer local, iprev, iargs, k1;
    static integer adim[3], sbeg, send;
    extern /* Subroutine */ int shift_(integer *);
/*   K1: NON-ZERO WHILE AN UNREAD CHARACTER OF THE CURRENT INPUT LINE IS     */
/*   STILL IN RDBUFF.  DEFINED BESIDE RDA1 IN LISPF42.                       */
    extern integer rdpend_(void);
    extern void rdseek_(void), rdreset_(void);
    extern integer matom_(integer *);
    extern /* Subroutine */ int eject_(integer *), lspex_(void);
    extern integer mslft_(integer *);
    extern /* Subroutine */ int mtime_(integer *), mdate_(integer *), apush_(
	    integer *);
    static integer n1, n2;
    static integer jndex, kalle;
    extern /* Subroutine */ int apush2_(integer *, integer *);
    static integer jb, ic, ii, ll, locale, irflag;
    static logical aplyfl, noeval, formfl;
    extern integer getcht_(integer *), comppn_(integer *, integer *), getnum_(
	    integer *), rollin_(integer *);
#define ipname  ((integer *) b_1.pname)   /*  ((integer *)&b_1 + 1122)  */
#define jpname  ((integer *) b_1.pname)   /*  ((integer *)&b_1 + 1122)  */
    extern /* Subroutine */ int iprint_(integer *), terpri_(void);
    extern integer mkreal_(real *);
    extern /* Subroutine */ int rollou_(integer *), 
	    arrutl_(integer *, integer *, integer *, integer *, integer *);
    extern doublereal gtreal_(integer *, integer *);
    static integer if41;
    extern integer nchars_(integer *, integer *);
    static integer ich;
    extern /* Subroutine */ int setcht_(integer *, integer *);
    static integer nch, jb2;
    extern integer get_(integer *, integer *);
    static integer ict, min__, ipl, max__, if42;
/*   G3: how many FUNARG wrappers have been peeled off the current function.  */
/*   Bounded so that a self-referential block cannot spin the unwrapping loop. */
    static integer nfunarg;
    extern /* Subroutine */ int rew_(integer *);
    static integer ist, ipl2;
/*   K6: THE FULL VALUES OF HILLW AND MIDDL FOR THIS CONFIGURATION.  25090   */
/*   AND 25095 SPEND THEM TO GET AN OVERFLOW REPORTED; 999 PUTS THEM BACK.   */
    static integer hillw0, middl0;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*     THIS IS A MODIFIED LISPF3 THAT USE A STACK */
/*     AND NOT A A-LIST FOR VARIABLE BINDINGS. */

/*               LOCAL DECLARATIONS */
/*               ================== */

/*      SPECAT(JDUMMY) = JDUMMY.EQ.STRING .OR. JDUMMY.EQ.SUBSTR */
/*     * .OR. JDUMMY.EQ.ARRAY */
/* L2: */
/*   E17: arm the reset point GARB jumps to when list space is exhausted.   */
/*   Every local in this routine is declared static (F2C's habit), so none  */
/*   of them is clobbered by the jump, and L1 assigns everything it needs.  */
    if (setjmp(f4_reset) != 0) {
	goto L1;
    }
    f4_reset_ready = 1;
    switch (*iree) {
	case 1:  goto L10;
	case 2:  goto L1;
	case 3:  goto L1;
    }
/*          INI STA REE */
L10:
    mess_(&c__20);
    b_1.prtpos = 12;
    i__2 = a_1.numadd + YEAR;
    i__4 = a_1.numadd + MONTH;
    i__6 = a_1.numadd + DAY;
    i__5 = cons_(&i__6, &b_1.nil);
    i__3 = cons_(&i__4, &i__5);
    i__1 = cons_(&i__2, &i__3);
    iprint_(&i__1);
    mess_(&c__22);
    b_1.prtpos = 12;
    i__ = a_1.numbp - a_1.dpnp - 2;
    j = a_1.numbp - (a_1.jbp - 2) / a_1.bytes - 3;
    if (j < i__) {
	i__ = j;
    }
    i__3 = a_1.nfreep - a_1.nfreeb;
    i__2 = mknum_(&i__3);
    i__5 = a_1.numadd + a_1.ismall;
    i__7 = mknum_(&i__);
    i__10 = a_1.natom - a_1.natomp;
    i__9 = mknum_(&i__10);
    i__8 = cons_(&i__9, &b_1.nil);
    i__6 = cons_(&i__7, &i__8);
    i__4 = cons_(&i__5, &i__6);
    i__1 = cons_(&i__2, &i__4);
    iprint_(&i__1);
/*               RESTART OF INTERPRETER */
/*               ----------------------------- */
L1:
    b_1.ip = 1;
    b_1.jp = a_1.nstack + 1;
    b_1.ipp = 0;
    b_1.jpp = 0;
    mess_(&c__17);
/* *SETC*      CALL SETCAR(NIL,NIL) */
    carcdr_1.car[b_1.nil - 1] = b_1.nil;
/* *SETC*      CALL SETCDR(NIL,NIL) */
    carcdr_1.cdr[b_1.nil - 1] = b_1.nil;
/* *SETC*      CALL SETCAR(T,T) */
    carcdr_1.car[b_1.t - 1] = b_1.t;
/*   M4: THE RESET PUT THE READER BACK -- LUNIN, RDPOS, THE PROMPT -- AND     */
/*   LEFT THE PRINTER WHERE THE ABANDONED COMPUTATION HAD IT.  OUTPUT         */
/*   REDIRECTED INTO A FILE STAYED THERE: THE TERMINAL SHOWED NOTHING BUT    */
/*   PROMPTS AND SYSTEM MESSAGES, WHICH GO TO LUNUTS ON PURPOSE, AND THE     */
/*   ANSWERS WENT ON INTO THE FILE.  MAKEFILE REDIRECTS FOR THE WHOLE OF ITS */
/*   RUN, AND A MAKEFILE THAT RUNS OUT OF LIST SPACE IS EXACTLY WHAT RESETS. */
/*   RESTORE LUNUT FIRST, SO THE TERPRI BELOW GOES TO THE TERMINAL, AND PUT   */
/*   SYSFLAG 6 BACK ON -- MAKEFILE TURNS IT OFF TO MAKE TRUNCATION AN ERROR   */
/*   (M2), AND LEFT OFF IT WOULD MAKE EVERY LATER PRINT OF A DEEP OR         */
/*   CIRCULAR STRUCTURE AT THE TERMINAL FAIL.  THE MARGINS, THE PRINT        */
/*   LIMITS, CHTAB AND THE OTHER FLAGS ARE USER STATE AND ARE LEFT ALONE.    */
    b_1.lunut = b_1.lunuts;
    f4_prbuf_forget(-1);
    b_1.dreg[5] = b_1.t;
    b_1.iflg1 = a_1.numadd;
    terpri_();
    b_1.iflg1 = b_1.nil;
    b_1.iflg2 = b_1.nil;
    b_1.cht = 1;
    b_1.rdpos = 1000;
    b_1.lunin = b_1.lunins;
    rdreset_();
    b_1.form = b_1.nil;
/*   G4: MAIN now refuses a stack below 500, so HILL-150 is comfortably       */
/*   positive.  Clamp anyway: a negative HILLW makes an empty parameter stack */
/*   test as full, and the "fatal" path resets to L1, which recomputes HILLW  */
/*   from HILL and starts the whole cycle again -- an infinite error stream.  */
    jaan_1.hillw = jaan_1.hill - 150;
    if (jaan_1.hillw < 1) {
	jaan_1.hillw = 1;
    }
    b_1.middl = a_1.nstack / 10;
    hillw0 = jaan_1.hillw;
    middl0 = b_1.middl;
    b_1.isplft = 400;
    b_1.ibreak = FALSE_;
    b_1.arg = b_1.lispx;
    b_1.arg2 = b_1.nil;
/*   I3: THE REST OF THE REGISTER FILE IS IN ARGS(1..NARGS) AND SO IS SCANNED */
/*   BY GARB'S STEP 1 AS A ROOT.  LEAVING IT SET AFTER A RESET KEEPS ALIVE    */
/*   EXACTLY THE STRUCTURE THAT CAUSED THE RESET: REVERSE ACCUMULATES INTO    */
/*   TEMP1, SO AN EXHAUSTION ON A CIRCULAR LIST LEFT TEMP1 HEADING A CHAIN OF */
/*   EVERY CELL IN THE SYSTEM.  THE TOP LOOP'S FIRST CONS THEN COLLECTED,     */
/*   GOT NOTHING BACK, REPORTED "LIST SPACE EMPTY" AND RESET INTO THE SAME    */
/*   STATE -- AN UNKILLABLE LOOP AT A MEGABYTE OF OUTPUT A SECOND.  TEMP3 IS  */
/*   ALIASED AS BRSTK BY RATOM/IREAD, WHICH RE-INITIALISE IT AT ENTRY, SO     */
/*   CLEARING IT HERE IS SAFE.                                               */
    b_1.arg3 = b_1.nil;
    b_1.alist__ = b_1.nil;
    b_1.temp1 = b_1.nil;
    b_1.temp2 = b_1.nil;
    b_1.temp3 = b_1.nil;
    b_1.i1cons = b_1.nil;
    b_1.i2cons = b_1.nil;
    jaan_1.env = 0;
    jaan_1.tops = 0;
    getch_(c_b8, prompt_1.protxt, &c__1);
    prompt_1.prolen = 1;
    goto L1500;

/* RECURSIVE RETURN PROCEDURE */
/* DROP TOP BLOCK */

L997:
    jaan_1.env = -jaan_1.jack[jaan_1.tops - 1];
/*                                      ! RESTORE ENVIRONMENT */
L998:
    jaan_1.tops = jaan_1.jill[jaan_1.tops - 1];
/*                                      ! DROP TOP BLOCK */
L999:
    i__ = b_1.stack[b_1.ip - 1];
    --b_1.ip;
/*   K6: 25095 AND 25090 BORROW FROM THE MARGIN THAT KEEPS SYSERROR RUNNABLE */
/*   -- HILLW MOVES UP BY 65 AND MIDDL HALVES -- SO THAT AN OVERFLOW CAN BE  */
/*   REPORTED AT ALL.  NOTHING PUT THEM BACK EXCEPT L1, THE RESET, SO THE    */
/*   ALLOWANCE WAS SPENT PER SESSION RATHER THAN PER INCIDENT: THE FIRST TWO */
/*   CAUGHT PARAMETER-STACK OVERFLOWS RETURNED CLEANLY AND THE THIRD KILLED  */
/*   THE COMPUTATION -- "--- FATAL PARAMETERSTACK OVERFLOW" AND A RESET THAT */
/*   THREW AWAY ANY ENCLOSING PROG, ERRORSET, LOAD OR READFILE.  HAND THEM   */
/*   BACK HERE, AS SOON AS THE STACK EACH ONE GUARDS HAS ACTUALLY DRAINED,   */
/*   SO A PROGRAM THAT PROBES RECURSION DEPTH WITH NLSETQ IN A LOOP KEEPS    */
/*   WORKING WITHOUT HAVING TO RETURN TO TOP LEVEL FIRST.                    */
    if (jaan_1.hillw > hillw0 && jaan_1.tops < hillw0) {
	jaan_1.hillw = hillw0;
    }
    if (b_1.middl < middl0 && b_1.jp - b_1.ip > middl0) {
	b_1.middl = middl0;
    }

/* L1000: */
    switch (i__) {
	case 1:  goto L15013;
	case 2:  goto L2020;
	case 3:  goto L2620;
	case 4:  goto L2120;
	case 5:  goto L12185;
	case 6:  goto L997;
	case 7:  goto L1020;
	case 8:  goto L1710;
	case 9:  goto L1830;
	case 10:  goto L18060;
	case 11:  goto L20130;
	case 12:  goto L18100;
	case 13:  goto L18170;
	case 14:  goto L12260;
	case 15:  goto L18210;
	case 16:  goto L25090;
	case 17:  goto L25100;
	case 18:  goto L15010;
	case 19:  goto L998;
	case 20:  goto L12150;
	case 21:  goto L12290;
	case 22:  goto L12640;
	case 23:  goto L20095;
	case 24:  goto L1795;
	case 25:  goto L1778;
	case 26:  goto L1799;
	case 27:  goto L18012;
    }

/*           APPLYS EVLIS  EVLAS  EVCON  EVSTK  &POPE  LISPX */
/*           EAPPL  FUNAR  SETQ   PROG   AND    OR */
/*           MAPC   SELEC  ?STOV  ?STUN  APPLA  &POP   EVALA */
/*           MAPC   RPT    PROG   EVARGN EVARG  NOSP   FUNCTION   =27 */

    goto L25130;
/*                                        ! INTERNAL STACK PROBLEM */


/* RECURSIVE FUNCTION LISPX() */
/* ----------------------------------------------------------------------- */
/* USE EVAL IN TOP LEVEL LOOP */

L1010:
    b_1.ibreak = FALSE_;
    b_1.arg = iread_(&c__0);
    fpush_(&c__7);
    goto L1600;

/* --R7         RETURN POSITION FROM EVAL */

L1020:
    iprint_(ires);
    terpri_();
    goto L1010;


/*             RECURSIVE FUNCTION APPLY(ARG,ARG2) */

L1477:
    fpush_(&c__19);
L1500:
/*                                     ! K4: APPLY HAD NO BREAK POLL AT ALL -- */
/*                                     ! ONLY EVAL, AT 1600, DID.  MAP AND MAPC */
/*                                     ! DRIVE THEIR SPINE WALK THROUGH HERE,   */
/*                                     ! SO WITH A SUBR AS THE MAPPED FUNCTION  */
/*                                     ! CONTROL NEVER REACHED EVAL AND A       */
/*                                     ! CIRCULAR LIST MEANT KILL -9.  WITH A   */
/*                                     ! LAMBDA THE BODY WENT THROUGH EVAL AND  */
/*                                     ! THE INTERRUPT WORKED, WHICH IS WHY IT  */
/*                                     ! WAS EASY TO MISS.  POLLING HERE COVERS */
/*                                     ! EVERY APPLY-DRIVEN LOOP.              */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
    }
    if (b_1.ibreak) {
	goto L2400;
    }
    if (b_1.arg == b_1.nil) {
	goto L999;
    }
    l = b_1.arg;
    aplyfl = TRUE_;
    b_1.arg = cons_(&l, &b_1.arg2);
    b_1.form = cons_(&b_1.nil, &b_1.arg);
    goto L1671;
/*                                      ! TO ENTRY EAPPLY(L,ARG2) IN EVAL */

/*               RECURSIVE FUNCTION EVAL(ARG) */
/*               ============================ */

L1600:
/*                                     ! PICK UP A PENDING KEYBOARD INTERRUPT */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
    }
    if (b_1.ibreak) {
	goto L2400;
    }
    if (jaan_1.tops > jaan_1.hillw) {
	goto L25095;
    }
    if (b_1.jp <= b_1.ip + b_1.middl) {
	goto L25090;
    }
/*                                     ! THESE ARE THE ONLY */
/*                                     ! STACK-OVERFLOW TESTS NEEDED */
    if (b_1.arg > a_1.natom) {
	goto L1660;
    }
/*                                     ! LIST OR NUMBER */
    if (b_1.arg == b_1.nil || b_1.arg == b_1.t) {
	goto L999;
    }
    s__1 = carcdr_1.car[b_1.arg - 1];
    if (s__1 <= b_1.substr && s__1 >= b_1.array) {
	goto L999;
    }

/*            EVAL - ATOM. */
/*            ATOM NOT NIL, T, STRING, */
/*            ARRAY OR NUMBER. CHECK IF BOUND ON STACK */

    local = jaan_1.env;
    if (local <= 0) {
	goto L1650;
    }
    goto L1620;
L1610:
    local = -jaan_1.jack[local - 1];
    if (local <= 0) {
	goto L1650;
    }
L1620:
    locale = jaan_1.jill[local - 1] + 2;
    k = local;
L1630:
    --k;
    if (k < locale) {
	goto L1610;
    }
    if (jaan_1.jack[k - 1] != b_1.arg) {
	goto L1630;
    }
    *ires = jaan_1.jill[k - 1];
    goto L999;


/*           ATOM NOT ON STACK CHECK VALUE CELL. */

L1650:
    if (carcdr_1.car[b_1.arg - 1] == b_1.unboun) {
	goto L2200;
    }
/*                                      ! 2200=FAULTEVAL(ARG) */
    *ires = carcdr_1.car[b_1.arg - 1];
    goto L999;

/*          HERE IF ARG NUMBER OR LIST */
/*          ========================== */

L1660:
    if (b_1.arg > a_1.nfreet) {
	goto L999;
    }
/*                                      ! IT'S A NUMBER */

/*              EVAL - LIST */

    b_1.form = b_1.arg;
    l = carcdr_1.car[b_1.arg - 1];
    b_1.arg2 = carcdr_1.cdr[b_1.arg - 1];

/*            EAPPLY(L,ARG2) . CALLED FROM EVAL AND FROM APPLY. */

/* L1670: */
    aplyfl = FALSE_;
L1671:
    ll = l;
    if (ll > a_1.natom) {
	goto L1720;
    }
/*                                      ! CAR OF FORM IS A LIST */
/*                                      ! HOPEFULLY (LAMBDA ...) */
/*                                      ! OR  (SUBR . ...) */

/* THE FOLLOWING CODE IS FOR AVOIDING CALLS TO GET FOR TESTING IF */
/* THERE IS ANY FUNCTION DEFINITION STORED UNDER THE FNCELL PROPERTY */
/*   E5: this is a hand-inlined copy of GET with none of GET's checks, and  */
/*   an atom's property list is writable from Lisp -- (RPLACD 'ZZ 5) is     */
/*   enough to make every dereference below wild.  Fall back to the real    */
/*   GET, which now answers NIL for a malformed plist.                      */
    ll = carcdr_1.cdr[l - 1];
    if (ll == b_1.nil) {
	goto L1676;
    }
    if (ll <= a_1.natom || ll > a_1.nfreet) {
	goto L1677;
    }
    if (carcdr_1.car[ll - 1] != b_1.fncell) {
	goto L1677;
    }
    ll = carcdr_1.cdr[ll - 1];
    if (ll <= a_1.natom || ll > a_1.nfreet) {
	goto L1677;
    }
    ll = carcdr_1.car[ll - 1];
    goto L1720;
L1677:
    ll = get_(&l, &b_1.fncell);
/*                                      ! IS THERE ANYTHING IN FUNC.CELL? */
    if (ll != b_1.nil) {
	goto L1720;
    }
/*                                      ! THERE WAS SOMETHING */
L1676:
    if (l > b_1.fsubr) {
	goto L2230;
    }
/*                                      ! 2230 = FAULTAPPLY(L) */
    if (l > b_1.subr) {
	goto L18000;
    }
/*                                      ! 18000 = THE MATCH ROUTINE FOR FSUBRS. */
    if (l == b_1.nil) {
	goto L2230;
    }


/*     SUBR CASE */
/*     ========= */


/*      1. PUT THE BOTOM BLOCK */

L1680:
    iprev = jaan_1.tops;
/*                                      ! SAVE OLD TOPS */
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = l;
    jaan_1.jill[jaan_1.tops - 1] = b_1.arg;
/*                                      ! WE PUSH *FORM AND ARG */

/*      2.  SPREAD THE ARGS */

L1690:
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	goto L1695;
    }
/*                                      ! ARG2 HOLDS THE ARGLIST */
    if (TOPS_FULL()) {
	jaan_1.tops = iprev;
	goto L25095;
    }
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.subarg;
    jaan_1.jill[jaan_1.tops - 1] = carcdr_1.car[b_1.arg2 - 1];
    b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
    goto L1690;
/*      3.  PUT TOP BLOCK */

L1695:
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = -iprev;
/*                                      ! LINK TO PREVIUS BLOCK */
    jaan_1.jill[jaan_1.tops - 1] = iprev + 1;
/*                                      ! LINK TO FORM */
    if (aplyfl) {
	goto L1713;
    }
/*                                      ! DON'T EVALUATE ARGS IF */
/*                                      ! SUBR CALLED BY APPLY */
/*      CALL APUSH(L) INLINE */
/*      JP=JP-1 */
/*      IF(IP .GE. JP) GO TO 2 */
/*      STACK(JP)=L */
/*                                      ! WE SAVE L (THATS THE SUBR) */
/*                                      ! ON THE STACK OTHERVISE */
/*                                      ! IT IS HARD TO KNOW WHAT SUBR */
/*                                      ! WE HAD WHEN WE HAVE EVALUATED */
/*                                      ! THE ARGS TO THE SUBR */
/*           EVAL ARGS TO SUBR */
/*           ================= */
/*           WHEN WE ARRIVE HERE THE TOP BLOCK MAY LOOK LIKE THIS. */
/*           THE GLOBAL VARIABLE TOPS POINTS TO THE TOPBLOCK. */
/*           THE POINTER IN JILL(TOPS) POINTS TO ARGUMENT UNDER */
/*           EVALUATION. */

/*           I--  LINK,,LINK -------------  <---  TOPS */
/*           I    -*-  FOO               I */
/*           I    -*-  BAR               I */
/*           I   *FORM (CONS FOO BAR)  <-I */
/*           I */
/*           I->  LINK,,LINK */

L1697:
    ++jaan_1.jill[jaan_1.tops - 1];
    if (jaan_1.jill[jaan_1.tops - 1] == jaan_1.tops) {
	goto L1712;
    }
/*                                      ! WE HAVE EVALUATED ALL ARGS */
    b_1.arg = jaan_1.jill[jaan_1.jill[jaan_1.tops - 1] - 1];
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 8;
/*                                      !  CALL FPUSH(8) */
    goto L1600;
/* R-8 */
L1710:
    if41 = jaan_1.jill[jaan_1.tops - 1];
    jaan_1.jill[if41 - 1] = *ires;
    goto L1697;

L1712:
/*     OK WE ARE READY NOW WE MUST */
/*     1. COMPUTE INDEX TO FIRST ARG */
/*     2. RESTORE FORM */
/*     3. RESTORE FUNCTION (=L) */
/*     4. FIX LINK TO PREVIUS BLOCK */
/*     5. COMPUTE NUMBER OF ARGS */
    index = -jaan_1.jack[jaan_1.tops - 1];
/*                                      ! THATS TO PREVIUS BLOCK SO WE MUST */
/*                                      ! ADD 2 TO GET THE REAL INDEX */
/*                                      ! BUT WE CAN USE THIS INDEX FIRST */
    if41 = index + 1;
    b_1.form = jaan_1.jill[if41 - 1];
    l = jaan_1.jack[if41 - 1];
    jaan_1.jack[if41 - 1] = b_1.sform;

/*      CALL APOP(L) INLINE */
/*      IF (JP .GT. NSTACK) GO TO 2 */
/*      L=STACK(JP) */
/*      JP=JP+1 */

    jaan_1.jill[jaan_1.tops - 1] = index;
    jaan_1.jack[jaan_1.tops - 1] = 0;
/*                                      ! JACK = 0 SHOWS THIS BLOCK */
/*                                      ! HAS NO VARIABLES */

    index += 2;
    iargs = jaan_1.tops - index;
    goto L2800;
/*                                      ! 2800 THE DISPATCH FOR SUBRS */

/*     SUBR CALLED FROM APPLY */

/*     WE DO THE SAME THING BUT WE DONT HAVE TO */
/*     RESTORE FORM OR FUNCTION */

L1713:
    index = -jaan_1.jack[jaan_1.tops - 1];
    jaan_1.jill[jaan_1.tops - 1] = index;
    jaan_1.jack[jaan_1.tops - 1] = 0;
    index += 2;
    iargs = jaan_1.tops - index;
    goto L2800;
/*                                      ! 2800 THE DISPATCH FOR SUBRS */


/*               APPLYFN2(LL,ARG2) */
/*               APPLIES A LIST FORM ONTO ARG2 */
/*               LL IS (HOPFULLY) ON FORM (LAMBDA (X Y) .....) */
/*                                        OR (SUBR . ...) */
/*               ARG2 IS A LIST OF PARAMETERS */

L1720:
    if (ll <= a_1.natom || ll > a_1.nfreet) {
	goto L2210;
    }
/*                                      ! 2210=FAULTAPPLY(LL) */
    l = carcdr_1.car[ll - 1];
    if (l == b_1.lambda) {
	goto L1730;
    }
    if (l == b_1.nlambd) {
	goto L1722;
    }
/*  (SUBR . X) CASE */
    if (l == b_1.expr) {
	goto L1810;
    }
/*  (FSUBR . X) CASE */
    if (l == b_1.fexpr) {
	goto L1815;
    }
    if (l == b_1.funarg) {
	goto L1818;
    }
    goto L2210;

L1722:
    noeval = TRUE_;
    goto L1731;
L1730:
    noeval = FALSE_;


/*          LAMBDA & NLAMBDA CASE */
/*          ===================== */

/*          1. BOTTOM BLOCK */

L1731:
    iprev = jaan_1.tops;
/*                                      ! THIS IS PREVIUS BLOCK */
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.sform;
    jaan_1.jill[jaan_1.tops - 1] = b_1.arg;
/*                                      ! PUSH FORM ON STACK */
/*           2. FIND THE LAMBDALIST */

/*           IF THE FORM IS (FOO FIE FUM (SETQ BAR 77)) */
/*           AND FOO  = (DE FOO (X Y)(CONS X Y)) */
/*           THEN LL  = (LAMBDA (X Y)(CONS X Y)) */
/*           AND ARG2 = (FIE FUM (SETQ BAR 77)) */

/* L1750: */
    icdr = carcdr_1.cdr[ll - 1];
/*   E8: (LAMBDA . 5) has no lambda list at all.  Treat it as empty; the  */
/*   body lookup at L1788 then rejects the definition properly.          */
    if (icdr <= a_1.natom || icdr > a_1.nfreet) {
	icar = b_1.nil;
    } else {
	icar = carcdr_1.car[icdr - 1];
    }
/*                                      ! ICAR IS THEN (X Y) */
L1760:
    if (icar <= a_1.natom || icar > a_1.nfreet) {
	goto L1770;
    }
/*                                      ! THERE WERE NO LAMBDALIST */
/*                                      ! OR IT IS EXAUSTED */
    if (TOPS_FULL()) {
	jaan_1.tops = iprev;
	goto L25095;
    }
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = carcdr_1.car[icar - 1];
/*   E8: the loop is written to tolerate a SHORT argument list -- CAR(NIL) */
/*   and CDR(NIL) are both NIL, so a missing argument binds to NIL -- but  */
/*   it tested ICAR and then dereferenced ARG2.  A DOTTED argument list,   */
/*   ((LAMBDA (X) X) . 5), was a wild read.  The two sibling loops, L1690  */
/*   and L1771, already test the variable they dereference.               */
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	jaan_1.jill[jaan_1.tops - 1] = b_1.nil;
	b_1.arg2 = b_1.nil;
    } else {
	jaan_1.jill[jaan_1.tops - 1] = carcdr_1.car[b_1.arg2 - 1];
	b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
    }
    icar = carcdr_1.cdr[icar - 1];
    goto L1760;

L1770:
    if (icar != b_1.nil) {
	goto L1789;
    }
/*                                      ! WE HAVE A LAMBDA LIST ON FORMAT */
/*                                      ! (X Y . Z), HALFSPREAD OR L, NOSPREAD */

/*          WE ARE ABOUT TO PUT THE TOPBLOCK */
/*          BUT MAYBE ARE THERE EXTRA ARGUMENTS TO THE FUNCTION */

L1771:
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	goto L1772;
    }
/*                                      ! THERE WERE NO EXTRA ARGS */
/*          SOMEONE HAS CALLED A LAMBDA WITH MORE ARGUMENTS */
/*          THAN DEFINED IN LAMBDALIST. */
/*          WE PUT THE EXTRA ARGS ABOVE THE "REAL" ONES. */
/*          THESE ARGS ALL GET THE NAME -*- */

    if (TOPS_FULL()) {
	jaan_1.tops = iprev;
	goto L25095;
    }
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.subarg;
    jaan_1.jill[jaan_1.tops - 1] = carcdr_1.car[b_1.arg2 - 1];
    b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
    goto L1771;

/*             NOW WE CAN PUT THE TOP BLOCK */

L1772:
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = -iprev;
/*                                      ! TO PREVIUS BLOCK */
    jaan_1.jill[jaan_1.tops - 1] = iprev + 1;
/*                                      ! TO FORM */
    if (noeval || aplyfl) {
	goto L1785;
    }
/*                                      ! IT WAS A NLAMBDA */
/*                                      ! OR FUNCTION CALLED BY APPLY */


/*              EVALUATE ALL ARGS */
/*              ================= */

/*              WHEN WE ARRIVE HERE THE TOP BLOCK MAY LOOK LIKE THIS. */
/*              THE GLOBAL VARIABLE TOPS POINTS TO THE TOPBLOCK */

/*              I--  LINK,,LINK -------------------------  <---  TOPS */
/*              I    -*- (SETQ BAR 77)                   I */
/*              I     Y  FUM                             I */
/*              I     X  FIE                             I */
/*              I   *FORM (FOO FIE FUM (SETQ BAR 77))  <-I */
/*              I */
/*              I->  LINK,,LINK */

L1777:
    ++jaan_1.jill[jaan_1.tops - 1];
    if (jaan_1.jill[jaan_1.tops - 1] == jaan_1.tops) {
	goto L1785;
    }
    if41 = jaan_1.jill[jaan_1.tops - 1];
    b_1.arg = jaan_1.jill[if41 - 1];
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 25;
/*                                         !  CALL FPUSH(25) */
    goto L1600;
/* R-25 */
L1778:
    if41 = jaan_1.jill[jaan_1.tops - 1];
    jaan_1.jill[if41 - 1] = *ires;
    goto L1777;


/*          WE HAVE EVALUATED ALL ARGS */
/*          ========================== */

/*          WE MUST NOW */
/*          FIX LINK TO PREVIUS BLOCK */
/*          SAVE THE OLD ENVIRONMENT */
/*          MAKE THIS THE NEW ENVIRONMENT */
/*          RESTORE FORM AND FUNCTION */

L1785:
    index = -jaan_1.jack[jaan_1.tops - 1];
    jaan_1.jill[jaan_1.tops - 1] = index;
    jaan_1.jack[jaan_1.tops - 1] = -jaan_1.env;
    jaan_1.env = jaan_1.tops;
    b_1.form = jaan_1.jill[index];
    l = carcdr_1.car[b_1.form - 1];
    nfunarg = 0;
L1776:
    if (l <= a_1.natom) {
	goto L1786;
    }
/*   E5: the function is looked up again AFTER the arguments have run, so a */
/*   form that rewrote itself while they ran arrives here with L no longer  */
/*   the atom it was.  A number is not applicable: FAULTAPPLY it.           */
    if (l > a_1.nfreet) {
	goto L2230;
    }
    ll = l;
    b_1.temp1 = carcdr_1.car[l - 1];
    if (b_1.temp1 != b_1.funarg) {
	goto L1788;
    }
/*   G3: a block whose function part leads back to itself would spin here --   */
/*   the loop chases pointers and pushes nothing, so no stack guard stops it.  */
    ++nfunarg;
    if (nfunarg > 100) {
	goto L2230;
    }
    b_1.temp1 = carcdr_1.cdr[l - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L2230;
    }
    l = carcdr_1.car[b_1.temp1 - 1];
    goto L1776;
/* THE FOLLOWING CODE IS FOR AVOIDING CALLS TO GET */
L1786:
/*   E5: the original comment here read "ASSUME THAT THERE IS ALWAYS A      */
/*   PROPERTY LIST", which is exactly the assumption RPLACD lets you break. */
    ll = carcdr_1.cdr[l - 1];
    if (ll <= a_1.natom || ll > a_1.nfreet) {
	goto L1787;
    }
    if (carcdr_1.car[ll - 1] != b_1.fncell) {
	goto L1787;
    }
    ll = carcdr_1.cdr[ll - 1];
    if (ll <= a_1.natom || ll > a_1.nfreet) {
	goto L1787;
    }
    ll = carcdr_1.car[ll - 1];
    goto L1788;
L1787:
    ll = get_(&l, &b_1.fncell);
L1788:
    if (ll <= a_1.natom || ll > a_1.nfreet) {
	goto L2230;
    }
/*   G3: L1776 unwraps a FUNARG only when CAR of the form is the block itself. */
/*   A block reached through an atom's function cell -- (PUTD 'CLO (FUNCTION   */
/*   ... )) -- arrives here instead, and the CDDR below then took the closure's */
/*   A-LIST as the body: "Undefined function" for a non-empty A-LIST, and a     */
/*   silent NIL for an empty one.  Hand it back to the unwrapping loop.         */
    if (carcdr_1.car[ll - 1] == b_1.funarg) {
	l = ll;
	goto L1776;
    }
    b_1.arg = carcdr_1.cdr[ll - 1];
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L2230;
    }
    b_1.arg = carcdr_1.cdr[b_1.arg - 1];

/*           NOW ITS TIME TO CALL EVLAST WITH THE FUNCTION BODY */
/*           AND WHEN WE RETURN FROM THERE GOTO 997 TO POP ENVIRONMENT. */
/*           THIS WE COULD HAVE DONE WITH */
/*           CALL FPUSH(?) */
/*           GOTO 2600 */
/*  R- ? */
/* XXXX       GOTO 997 */

/*      BUT AS FPUSH(6) RETURNS TO 997 WE SAVE ONE RECURSION BY */

    fpush_(&c__6);
    goto L2600;

/*     HALF AND NOSPREAD ARGS */
/*     ====================== */

L1789:
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = icar;
    jaan_1.jill[jaan_1.tops - 1] = b_1.arg2;
/*                                         ! PUT THE LAST ARG (HALFSPREAD) */
/*                                         ! OR THE ONLY ARG (NOSPREAD) */
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = -iprev;
    jaan_1.jill[jaan_1.tops - 1] = iprev + 1;
    if (noeval || aplyfl) {
	goto L1785;
    }
L1790:
    ++jaan_1.jill[jaan_1.tops - 1];
    if (jaan_1.jill[jaan_1.tops - 1] == jaan_1.tops - 1) {
	goto L1797;
    }
/*                                         ! LAST ARGUMENT */
    if41 = jaan_1.jill[jaan_1.tops - 1];
    b_1.arg = jaan_1.jill[if41 - 1];
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 24;
/*                                         ! CALL FPUSH(24) */
    goto L1600;
/* --R24 */
L1795:
    if41 = jaan_1.jill[jaan_1.tops - 1];
    jaan_1.jill[if41 - 1] = *ires;
    goto L1790;

L1797:
    b_1.arg = jaan_1.jill[jaan_1.tops - 2];
    fpush_(&c__26);
    goto L2000;
/*                                          ! CALL EVLIS WITH LAST OR */
/*                                          ! THE ONLY ARG */
/* R--26 */
L1799:
    jaan_1.jill[jaan_1.tops - 2] = *ires;
    goto L1785;




/*          (SUBR . ATOM) */
L1810:
    l = carcdr_1.cdr[ll - 1];
    if (l > b_1.subr) {
	goto L2210;
    }
/*                                         ! 2210=FAULTAPPLY(LL) */
    if (l == b_1.nil) {
	goto L2230;
    }
    goto L1680;
/*          (FSUBR . ATOM) */
L1815:
    l = carcdr_1.cdr[ll - 1];
    if (l > b_1.fsubr) {
	goto L2210;
    }
    if (l <= b_1.subr) {
	goto L2210;
    }
    goto L18000;
/*                                          ! 18000=MATCH ROUTINE FOR FSUBRS. */


/*               FUNARG */
/*              THIS CODE MUST BE REWRITEN IT WORKS BUT !! */
L1818:
    b_1.temp1 = carcdr_1.cdr[ll - 1];
/*   E13: the second of the two identical tests that used to stand here was */
/*   dead -- TEMP1 had already been replaced by NIL if it was bad -- so the */
/*   check meant to protect the second CDR protected nothing.  L2250 is the */
/*   existing "--- Faulty funarg block" path.                               */
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L2250;
    }
    l = carcdr_1.car[b_1.temp1 - 1];
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L2250;
    }
    b_1.temp2 = carcdr_1.car[b_1.temp1 - 1];
/* L1820: */
    iprev = jaan_1.tops;
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.sform;
/*      JILL(TOPS)=TEMP1 !! THIS LINE CHANGED TO BELOW LINE, 20 OCTOBER 84 */
    jaan_1.jill[jaan_1.tops - 1] = ll;
L1821:
/*   E13: TEMP2 walks the funarg block's a-list; a hand-built or LOADed  */
/*   block can end it with anything.                                     */
    if (b_1.temp2 <= a_1.natom || b_1.temp2 > a_1.nfreet) {
	goto L1822;
    }
    b_1.temp3 = carcdr_1.car[b_1.temp2 - 1];
    if (b_1.temp3 <= a_1.natom || b_1.temp3 > a_1.nfreet) {
	goto L1822;
    }
    if (TOPS_FULL()) {
	jaan_1.tops = iprev;
	goto L25095;
    }
    ++jaan_1.tops;
    b_1.temp2 = carcdr_1.cdr[b_1.temp2 - 1];
    jaan_1.jack[jaan_1.tops - 1] = carcdr_1.car[b_1.temp3 - 1];
    jaan_1.jill[jaan_1.tops - 1] = carcdr_1.cdr[b_1.temp3 - 1];
    goto L1821;
L1822:
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = -jaan_1.env;
    jaan_1.jill[jaan_1.tops - 1] = iprev;
    jaan_1.env = jaan_1.tops;
/*   P3: "APLYFL = FALSE" STOOD HERE.  APLYFL SAYS THE ARGUMENT LIST HOLDS   */
/*   VALUES ALREADY -- APPLY SETS IT AT 1500 -- AND CLEARING IT SENT THE     */
/*   FUNCTION INSIDE THE BLOCK THROUGH THE ARGUMENT EVALUATION AT 1777/1697, */
/*   SO A FUNARG APPLIED WITH APPLY, APPLY* OR A MAP FUNCTION HAD ITS        */
/*   ARGUMENTS EVALUATED A SECOND TIME: (APPLY CLOSURE '(A)) WAS "UNBOUND    */
/*   VARIABLE A", AND ONLY NUMBERS, STRINGS, NIL AND T CAME THROUGH.  FROM   */
/*   EVAL THE FLAG IS FALSE ALREADY (L1670); FROM APPLY IT MUST STAY TRUE.   */
    fpush_(&c__9);
    goto L1671;

/* --R9 */

L1830:
    k = jaan_1.jill[jaan_1.tops - 1] + 1;
    b_1.temp1 = jaan_1.jill[k - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L2250;
    }
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L2250;
    }
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L2250;
    }
    b_1.temp1 = carcdr_1.car[b_1.temp1 - 1];
    k1 = k;
L1832:
    ++k1;
    if (k1 >= jaan_1.tops) {
	goto L997;
    }
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L2250;
    }
    b_1.temp2 = carcdr_1.car[b_1.temp1 - 1];
    if (b_1.temp2 <= a_1.natom || b_1.temp2 > a_1.nfreet) {
	goto L2250;
    }
    if (carcdr_1.car[b_1.temp2 - 1] != jaan_1.jack[k1 - 1]) {
	goto L2250;
    }
/* *SETC*      CALL SETCDR(TEMP2,JILL(K1)) */
    carcdr_1.cdr[b_1.temp2 - 1] = jaan_1.jill[k1 - 1];
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
    goto L1832;



/*             RECURSIVE FUNCTION EVLIS(ARG) */
/* ----------------------------------------------------------------------- */

L2000:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L999;
    }
    b_1.jp += -2;
    b_1.stack[b_1.jp] = b_1.nil;
    b_1.stack[b_1.jp - 1] = b_1.arg;
/*                                        ! CALL APUSH2(NIL,ARG) */
L2010:
    b_1.arg = carcdr_1.car[b_1.arg - 1];
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 2;
/*                                        ! CALL FPUSH(2) */
    goto L1600;

/* --R2         RETURN FROM EVAL(ARG) */

L2020:
    b_1.temp1 = b_1.stack[b_1.jp];
    b_1.stack[b_1.jp] = cons_(ires, &b_1.temp1);
    icdr = b_1.stack[b_1.jp - 1];
    b_1.arg = carcdr_1.cdr[icdr - 1];
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L2030;
    }
    b_1.stack[b_1.jp - 1] = b_1.arg;
    goto L2010;
L2030:
    *ires = b_1.stack[b_1.jp];
    b_1.jp += 2;
/*       DREVERSE IRES BEFORE RETURN. */
    b_1.temp1 = b_1.nil;
L2040:
    b_1.temp2 = carcdr_1.cdr[*ires - 1];
/* *SETC*      CALL SETCDR(IRES,TEMP1) */
    carcdr_1.cdr[*ires - 1] = b_1.temp1;
    if (b_1.temp2 == b_1.nil) {
	goto L999;
    }
    b_1.temp1 = *ires;
    *ires = b_1.temp2;
    goto L2040;


/* ----------------------------------------------------------------------- */
/*             RECURSIVE FUNCTION EVCON */

L2100:
    --b_1.jp;
L2110:
    b_1.stack[b_1.jp - 1] = b_1.arg;
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L2140;
    }
    icar = carcdr_1.car[b_1.arg - 1];
    if (icar <= a_1.natom || icar > a_1.nfreet) {
	goto L25080;
    }
    b_1.arg = carcdr_1.car[icar - 1];
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 4;
    goto L1600;

/* --R4         RETURN FROM EVAL(ARG) */

L2120:
    if (*ires != b_1.nil) {
	goto L2130;
    }
    icdr = b_1.stack[b_1.jp - 1];
    b_1.arg = carcdr_1.cdr[icdr - 1];
    goto L2110;
L2130:
    icar = b_1.stack[b_1.jp - 1];
    icar = carcdr_1.car[icar - 1];
    icar = carcdr_1.cdr[icar - 1];
    ++b_1.jp;
    if (icar == b_1.nil) {
	goto L999;
    }
    b_1.arg = icar;
    goto L2600;
L2140:
    ++b_1.jp;
    *ires = b_1.nil;
    goto L999;



/*               FAULTEVAL AND FAULTAPPLY AS CALLED FROM EVAL-APPLY. */
/*               --------------------------------------------------- */

L2200:
    l = b_1.eval;
    b_1.errtyp = 1;
    b_1.form = b_1.arg;
    goto L2400;

L2210:
    b_1.arg = ll;
    b_1.errtyp = 2;
L2220:
    l = b_1.apply;
    goto L2400;

L2230:
    b_1.arg = l;
    b_1.errtyp = 2;
    goto L2220;

/* L2240: */
    b_1.errtyp = 26;
    b_1.arg = b_1.arg2;
    goto L2400;

/*  FAULTY FUNARG BLOCK */

L2250:
    b_1.errtyp = 31;
    b_1.form = jaan_1.jill[jaan_1.jill[jaan_1.tops - 1]];
    l = carcdr_1.car[b_1.form - 1];
    b_1.arg = b_1.nil;
    goto L2400;

/*       SYSERROR(ERRTYP,L,ARG,FORM) */
/*       --------------------------- */
/*       THIS ENTRY IS USED FOR ALL WEAK ERRORS IN THE SYSTEM. */
/*       WHEN CALLED, ERRTYP=TYPE OF ERROR, L=FAILING FUNCTION, */
/*         ARG=ERRONEOUS FORM, FORM=FORM BEING EVALUATED. */
/*       HERE THE LISP-DEFINED FUNCTION SYSERROR IS CALLED. */
L2400:
    b_1.arg2 = cons_(&b_1.form, &b_1.nil);
    b_1.arg2 = cons_(&b_1.arg, &b_1.arg2);
    b_1.arg2 = cons_(&l, &b_1.arg2);
    i__1 = b_1.errtyp + a_1.numadd;
    b_1.arg2 = cons_(&i__1, &b_1.arg2);
    b_1.arg = b_1.error;
    b_1.ibreak = FALSE_;
/*   H2: THIS USED TO SET LMARG = 1 SO THE DIAGNOSTIC STARTED IN COLUMN 1, AND  */
/*   NEVER PUT IT BACK -- SO ANY ERROR, INCLUDING ONE AN NLSETQ CAUGHT AND THE  */
/*   PROGRAM NEVER SAW, SILENTLY DISCARDED THE LEFT PRINT MARGIN THE PROGRAM    */
/*   HAD SET WITH (IOTAB 7 N).  SYSERROR NOW SETS AND RESTORES THE MARGIN       */
/*   AROUND ITS OWN PRINTING INSTEAD, THE WAY PRIN1 ALREADY DOES.               */
    goto L1500;
/*       CALL APPLY(SYSERROR, (ERRTYP L ARG FORM)) */




/*             RECURSIVE FUNCTION EVLAST(ARG) */
/* ----------------------------------------------------------------------- */

/*   ON ENTRY HERE ARG HOLDS A LIST OF FORMS THAT SHOULD BE EVALUATED */
/*   (SETQ FOO 77)(...) (....) */
/*   THE LIST IS KEEPT ON TOP OF STACK AND CAR OF IT IS SENT TO EVAL */
/*   WHEN ONLY ONE FORM IS LEFT THIS FORM IS GIVEN TO EVAL BUT BEFORE */
/*   THE TOP OF STACK IS CLEARED AND EVAL IS CALLED NONRECURCIVLY */

L2600:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L999;
    }
    --b_1.jp;
    b_1.stack[b_1.jp - 1] = b_1.arg;
    b_1.temp1 = b_1.arg;
L2610:
    b_1.arg = carcdr_1.car[b_1.temp1 - 1];
    i__ = carcdr_1.cdr[b_1.temp1 - 1];
    if (i__ <= a_1.natom || i__ > a_1.nfreet) {
	goto L2630;
    }
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 3;
    goto L1600;

/* --R3         RETURN FROM EVAL(ARG) */

L2620:
    icar = b_1.stack[b_1.jp - 1];
    b_1.temp1 = carcdr_1.cdr[icar - 1];
    b_1.stack[b_1.jp - 1] = b_1.temp1;
    goto L2610;
L2630:
    ++b_1.jp;
    goto L1600;

/*             MAIN DISPATCH */
/*             ============= */

/*             AT ENTRY , L=THE FUNCTION, IARGS=NR OF ARGS IN */
/*             JILL ,STARTING AT INDEX */


L2800:
    if (l <= b_1.subr0) {
	goto L3000;
    }
    if (l <= b_1.subr1) {
	goto L3020;
    }
    if (l <= b_1.subr2) {
	goto L3140;
    }
    if (l - b_1.subr3 <= 0) {
	goto L3200;
    } else {
	goto L3290;
    }
/* ----------------------------------------------------------------------- */
/* SUBR0  ENTRY */

L3000:
    switch (l) {
	case 1:  goto L3090;
	case 2:  goto L10075;
	case 3:  goto L10080;
	case 4:  goto L10130;
	case 5:  goto L10050;
	case 6:  goto L10060;
	case 7:  goto L10070;
	case 8:  goto L1010;
	case 9:  goto L10090;
	case 10:  goto L10100;
	case 11:  goto L10000;
	case 12:  goto L10105;
	case 13:  goto L1;
	case 14:  goto L10110;
	case 15:  goto L10120;
    }
/*          NIL    BTV* */
/*          CLOCK DATE  EJECT EXIT GENSY LISPX RATOM READ  READC */
/*          READP  RESET TERPRI TIME */
/* ----------------------------------------------------------------------- */
/* SUBR1  ENTRY */

L3020:
    b_1.arg = b_1.nil;
    if (iargs == 0) {
	goto L3050;
    }
/* L3040: */
    b_1.arg = jaan_1.jill[index - 1];

/* SUBR1 JUMP ENTRY */

L3050:
    if (l <= b_1.subr11) {
	goto L3070;
    }
    ll = l - b_1.subr11;
/*             JUMP TO SUBR1 (AND DO NOT TEST ON NUM ARG) */
    switch (ll) {
	case 1:  goto L10040;
	case 2:  goto L11190;
	case 3:  goto L11197;
	case 4:  goto L11200;
	case 5:  goto L11210;
	case 6:  goto L11210;
	case 7:  goto L11210;
	case 8:  goto L11210;
	case 9:  goto L11210;
	case 10:  goto L11210;
	case 11:  goto L11210;
	case 12:  goto L11210;
	case 13:  goto L11210;
	case 14:  goto L11210;
	case 15:  goto L11210;
	case 16:  goto L11210;
	case 17:  goto L11210;
	case 18:  goto L11210;
	case 19:  goto L11215;
	case 20:  goto L11220;
	case 21:  goto L11225;
	case 22:  goto L11227;
	case 23:  goto L11230;
	case 24:  goto L11255;
	case 25:  goto L11260;
	case 26:  goto L11290;
	case 27:  goto L11205;
	case 28:  goto L11310;
	case 29:  goto L11320;
	case 30:  goto L11330;
	case 31:  goto L11340;
	case 32:  goto L998;
	case 33:  goto L11355;
	case 34:  goto L20150;
	case 35:  goto L11360;
	case 36:  goto L11415;
	case 37:  goto L11420;
    }
/*          ALIST ARRAYSIZE ARRAYP ATOM */
/*          CAR   CDR   CAAR  CADR  CDAR  CDDR  CAAAR CAADR CADAR */
/*          CADDR CDAAR CDADR CDDAR CDDDR EVAL EVLIS FIXP FLOATP GETD */
/*          LAST,LENGTH LISTP LITAT NLISTP NULL  NUMBE OBLIS */
/*          PROG1 PROMP RETUR REVER STRINGP ZEROP */

/* SUBR1  TEST ON NUMERICAL ARG */

L3070:
    ll = l - b_1.subr0;
/*                                      ! ADD1 (1) AND SUB1 (6) ARE MATH */
/*                                      ! FUNCTIONS AND TAKE FLOATS TOO; THE */
/*                                      ! REST OF SUBR11 REALLY WANTS AN */
/*                                      ! INDEX, SO KEEP REJECTING NON-INTEGERS. */
    if (b_1.arg > a_1.nfreet && b_1.arg <= a_1.bignum && (ll == 1 || ll == 6)) {
	irflag = b_1.t;
	r__ = gtreal_(&b_1.arg, &i__);
	r__ += ll == 1 ? 1.f : -1.f;
	goto L3110;
    }
    if (b_1.arg <= a_1.bignum) {
	goto L25000;
    }
    *n = b_1.arg - a_1.numadd;
    switch (ll) {
	case 1:  goto L11000;
	case 2:  goto L11010;
	case 3:  goto L11020;
	case 4:  goto L11050;
	case 5:  goto L11060;
	case 6:  goto L11070;
	case 7:  goto L11080;
    }
/*          ADD1 ERRMS RECLA ROLLI ROLLO SUB1 REWIND */

/* RETURN CHANNELS (CAN BE USED BY ALL SUBR'S AND FSUBR'S EXCEPT SUBRN'S) */

/* TEMP1 */

L3080:
    *ires = b_1.temp1;
    goto L998;

/* PREDICATES */

L3090:
    *ires = b_1.nil;
    goto L998;
L3100:
    *ires = b_1.t;
    goto L998;

/* NUMERICAL VALUED FUNCTIONS */

L3105:
L3110:
    if (irflag != b_1.nil) {
	goto L3120;
    }
    if (*n < -a_1.ismall || *n > a_1.ismall) {
	goto L3130;
    }
    *ires = *n + a_1.numadd;
    goto L998;
L3120:
    *ires = mkreal_(&r__);
    goto L998;
L3130:
    *ires = mknum_(n);
    goto L998;
/* ----------------------------------------------------------------------- */
/* SUBR2  ENTRY */

L3140:
    b_1.arg2 = b_1.nil;
    b_1.arg = b_1.nil;
    if41 = iargs + 1;
    switch (if41) {
	case 1:  goto L3190;
	case 2:  goto L3180;
	case 3:  goto L3170;
    }
L3170:
    b_1.arg2 = jaan_1.jill[index];
L3180:
    b_1.arg = jaan_1.jill[index - 1];

/* SUBR 2 JUMP ENTRY */

L3190:
    ll = l - b_1.subr1;
    switch (ll) {
	case 1:  goto L12000;
	case 2:  goto L12040;
	case 3:  goto L12050;
	case 4:  goto L1477;
	case 5:  goto L12715;
	case 6:  goto L12720;
	case 7:  goto L12090;
	case 8:  goto L12100;
	case 9:  goto L12112;
	case 10:  goto L12114;
	case 11:  goto L12116;
	case 12:  goto L12120;
	case 13:  goto L12130;
	case 14:  goto L12140;
	case 15:  goto L12160;
	case 16:  goto L12190;
	case 17:  goto L12200;
	case 18:  goto L12730;
	case 19:  goto L12205;
	case 20:  goto L12210;
	case 21:  goto L12350;
	case 22:  goto L12390;
	case 23:  goto L12430;
	case 24:  goto L12470;
	case 25:  goto L12500;
	case 26:  goto L12510;
	case 27:  goto L12515;
	case 28:  goto L12520;
	case 29:  goto L12540;
	case 30:  goto L12570;
	case 31:  goto L12600;
	case 32:  goto L12620;
	case 33:  goto L12655;
	case 34:  goto L12660;
	case 35:  goto L12690;
	case 36:  goto L12746;
	case 37:  goto L12750;
	case 38:  goto L12780;
    }
/*            ADDLI ALPHO APPEN APPLY ASSOC   CHTAB CONS  DIFFE ELT */
/*      ELTI */
/*      ELTR  EQ    EQUAL EVALA EVSTK GETP  GREAT IOTAB IQUOR LESSP */
/*      MEMB  MEMBE NCHAR NCONC NCONC1 NEQ  NTH   PACK  QUOTI RPLACA */
/*      RPLACD */
/*      RPT   SASSOC SET   STRAL TAILP UNPAC XCALL */
/* ----------------------------------------------------------------------- */
/* SUBR3  ENTRY */

L3200:
    b_1.arg = b_1.nil;
    b_1.arg2 = b_1.nil;
    b_1.arg3 = b_1.nil;
    if41 = iargs + 1;
    switch (if41) {
	case 1:  goto L3280;
	case 2:  goto L3209;
	case 3:  goto L3207;
	case 4:  goto L3205;
    }
L3205:
    b_1.arg3 = jaan_1.jill[index + 1];
L3207:
    b_1.arg2 = jaan_1.jill[index];
L3209:
    b_1.arg = jaan_1.jill[index - 1];

/* SUBR3  JUMP ENTRY */

L3280:
    ll = l - b_1.subr2;
    switch (ll) {
	case 1:  goto L15000;
	case 2:  goto L15012;
	case 3:  goto L15015;
	case 4:  goto L12330;
	case 5:  goto L12220;
	case 6:  goto L12310;
	case 7:  goto L12340;
	case 8:  goto L12345;
	case 9:  goto L15020;
	case 10:  goto L15040;
	case 11:  goto L15130;
	case 12:  goto L15142;
	case 13:  goto L15144;
	case 14:  goto L15146;
	case 15:  goto L15150;
	case 16:  goto L15160;
	case 17:  goto L15190;
    }
/*            APPLYA APPLYS ARRAY MAP  MAPC  MAPCA MAPLI OPEN0 PRIN0 */
/*     PUT    RPLST SETA  SETI  SETR SUBPAIR SUBSTR SYSERROR */
/* ----------------------------------------------------------------------- */
/* SUBRN  ENTRY */

/*             IT IS HERE UP TO THE SUBRN TO TAKE CARE OF THE ARGS */

L3290:
    ll = l - b_1.subr3;
    switch (ll) {
	case 1:  goto L16000;
	case 2:  goto L16010;
	case 3:  goto L16040;
	case 4:  goto L16070;
	case 5:  goto L16080;
    }
/*          CONCAT LIST  PLUS SYSFLA TIMES */

/* RETURN CHANNELS (3105 ALSO) */
L3300:
    if (b_1.iflg2 - b_1.nil != 0) {
	goto L16005;
    } else {
	goto L998;
    }
/* ----------------------------------------------------------------------- */
/*             SUBR 0 */
/* ----------------------------------------------------------------------- */

/* READC */

L10010:
    shift_(&c__2);
L10000:
    if (b_1.cht <= 0) {
	goto L10010;
    }
    if (b_1.cht < 13 || b_1.cht >= 23) {
	goto L10020;
    }
    *ires = b_1.cht - 13 + a_1.numadd;
    goto L10030;
L10020:
    b_1.abuff[0] = b_1.chr;
    *ires = matom_(&c__1);
L10030:
    shift_(&c__2);
    goto L998;

/* ALIST */

L10040:
    local = jaan_1.env;
    formfl = b_1.arg != b_1.nil;
    b_1.temp1 = cons_(&b_1.nil, &b_1.nil);
    b_1.temp2 = b_1.temp1;
    if (local <= 0) {
	goto L10044;
    }
    goto L10042;
L10041:
    if (! formfl) {
	goto L10037;
    }
    if (jaan_1.jack[k - 1] != b_1.sform) {
	goto L10037;
    }
/* *SETC*      CALL SETCDR(TEMP1,CONS(CONS(JACK(K),JILL(K)),NIL)) */
    i__1 = cons_(&jaan_1.jack[k - 1], &jaan_1.jill[k - 1]);
    carcdr_1.cdr[b_1.temp1 - 1] = cons_(&i__1, &b_1.nil);
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
L10037:
    local = -jaan_1.jack[local - 1];
    if (local <= 0) {
	goto L10044;
    }
L10042:
    locale = jaan_1.jill[local - 1] + 2;
    k = local;
L10043:
    --k;
    if (k <= 0) {
	goto L10044;
    }
    if (k < locale) {
	goto L10041;
    }
/* *SETC*      CALL SETCDR(TEMP1,CONS( CONS(JACK(K),JILL(K)),NIL)) */
    i__1 = cons_(&jaan_1.jack[k - 1], &jaan_1.jill[k - 1]);
    carcdr_1.cdr[b_1.temp1 - 1] = cons_(&i__1, &b_1.nil);
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
    goto L10043;
L10044:
    *ires = carcdr_1.cdr[b_1.temp2 - 1];
    goto L998;

/* EJECT */

L10050:
    eject_(&b_1.lunut);
    goto L3090;

/* EXIT */

L10060:
    lspex_();

/* GENSYM */

L10070:
    i__2 = mknum_(&b_1.numgen);
    i__1 = cons_(&i__2, &b_1.nil);
    b_1.arg = cons_(&b_1.a000, &i__1);
    ++b_1.numgen;
    b_1.arg2 = b_1.nil;
    goto L12520;
/*             TO PACK */

/* BTV* */
L10075:
    shostk_();
    *ires = b_1.nil;
    goto L998;

/* CLOCK */

L10080:
    i__1 = mslft_(&i__);
    *ires = mknum_(&i__1);
    goto L998;

/* RATOM */

L10090:
    b_1.brflg = b_1.nil;
    i__ = ratom_(ires, &c__0);
    goto L998;

/* READ */

L10100:
    *ires = iread_(&c__0);
/*                                      ! K5: IREAD HANDS BOTH STACKS BACK AND */
/*                                      ! RAISES ERRTYP 12 WHEN THE DATUM IS   */
/*                                      ! DEEPER THAN THE A-STACK.  SURFACE IT */
/*                                      ! HERE, THE WAY 15150 SURFACES SUBPR'S */
/*                                      ! INTERRUPT, SO ERRORSET CAN CATCH IT. */
/*                                      ! N15: LIKEWISE MAXMES+1, A FILE THAT  */
/*                                      ! ENDS INSIDE A FORM -- BEFORE THE     */
/*                                      ! TRUNCATED DATUM CAN BE EVALUATED.    */
    if (b_1.ibreak && (b_1.errtyp == 12 || b_1.errtyp == a_1.maxmes + 1)) {
	goto L2400;
    }
/*   P9: AND 25 AND 33 -- FLOAT SPACE AND ATOM SPACE EMPTY.  MKREAL HAS THEN */
/*   RETURNED 0 AND MATOM NIL FOR EVERY TOKEN IT COULD NOT MAKE, SO THE      */
/*   DATUM IS WRONG.  LEFT PENDING, THE ERROR FIRED AT THE NEXT EVAL AND     */
/*   BLAMED WHATEVER THAT WAS -- A LINE OF LISPX -- AND INSIDE LOAD THE      */
/*   FILE WAS JUST "ABANDONED" WITH NO REASON GIVEN.  RAISE IT HERE, AS      */
/*   READ'S OWN ERROR, BEFORE THE DATUM CAN BE USED.  THE WARNING 37 IS LEFT */
/*   ALONE: THE DATUM IS GOOD THEN.                                          */
    if (b_1.ibreak && (b_1.errtyp == 25 || b_1.errtyp == 33)) {
	b_1.arg = b_1.nil;
	goto L2400;
    }
    goto L998;

/* READP */
L10105:
    if (b_1.cht > 1) {
	goto L3100;
    }
/*                                      ! K1: "IS THERE ANYTHING LEFT ON THIS */
/*                                      ! LINE" MUST ASK ABOUT THE LINE, NOT  */
/*                                      ! ABOUT THE CARD RDA1 PADDED IT INTO; */
/*                                      ! OTHERWISE SHIFT IS CALLED FOR       */
/*                                      ! PADDING THAT IS NOT THERE AND READS */
/*                                      ! A FRESH LINE, WHICH BLOCKS.         */
    if (! rdpend_()) {
	goto L3090;
    }
    shift_(&c__2);
    goto L10105;

/* RESET = GOTO 1 */


/* TERPRI */

L10110:
    terpri_();
    b_1.prtpos = b_1.lmarg;
    goto L3090;

/* TIME */
L10120:
    mtime_(b_1.buff);
/*                            CHANGE 5 IF YOUR TIME FORMAT IS NOT 5 LONG */
    for (i__ = 1; i__ <= 5 || i__ == 1; ++i__) {
	getch_(b_1.buff, &b_1.temp1, &i__);
	b_1.abuff[i__ - 1] = b_1.temp1;
/* L10125: */
    }
/*                    THE TWO 5'S BELOW MUST ALSO BE CHANGED */
    b_1.abup1 = 5;
    *ires = matom_(&c_n5);
    goto L998;

/* DATE */
L10130:
    mdate_(b_1.buff);
/*              YOU CAN CHANGE THE 10 IN THE DO STATEMENT BELOW IF YOU */
/*              HAVE A DATE FORMAT THAT IS NOT 10 CHARACTERS LONG */
    for (i__ = 1; i__ <= 20 || i__ == 1; ++i__) {
	getch_(b_1.buff, &b_1.temp1, &i__);
	b_1.abuff[i__ - 1] = b_1.temp1;
/* L10135: */
    }
/*              THE TWO OCCURENCES OF 10 BELOW MUST ALSO BE CHANGED */
    b_1.abup1 = 20;
    *ires = matom_(&c_n20);
    goto L998;
/* ----------------------------------------------------------------------- */
/*        SUBR 1 (WITH NUMERICAL ARG IN N) */
/* ----------------------------------------------------------------------- */

/* ADD1 */

L11000:
    ++(*n);
    irflag = b_1.nil;
    goto L3110;

/* ERRORMESS */

L11010:
/*                                      ! N15, N40: MESS KEEPS NXMESS = 2  */
/*                                      ! MORE IN C (LISPF42.C)            */
    if (*n < 1 || *n > a_1.maxmes + 2) {
	goto L25000;
    }
    mess_(n);
    goto L998;

/* RECLAIM */

L11020:
/*   F11: the clearing loop below wipes ARG, which is also what SYSERROR      */
/*   prints as the offending value, so (RECLAIM 5) used to report             */
/*   "RECLAIM - NIL".  Validate first, clear second.                          */
    if (*n < 0 || *n > 3) {
	goto L25000;
    }
    i__1 = b_1.nargs;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	if (i__ == 4) {
	    goto L11030;
	}
	if (i__ != 5) {
	    args[i__ - 1] = b_1.nil;
	}
L11030:
	;
    }
    i__1 = garb_(n);
    *ires = mknum_(&i__1);
    goto L998;

/* ROLLIN */

L11050:
    if (*n < 1 || *n > b_1.maxlun) {
	goto L25000;
    }
/*   G6: an image must come from a file the caller opened.  UNIT 5 WOULD READ */
/*   IT OUT OF THE TERMINAL, AND UNIT 4 OUT OF SYSATOMS; A UNIT THAT IS NOT   */
/*   OPEN AT ALL SILENTLY PRODUCED "NOT AN IMAGE" INSTEAD OF SAYING SO.       */
    if (*n == b_1.lunsys || *n == b_1.lunins || *n == b_1.lunuts
	    || ! f4_isopen(*n)) {
	goto L25000;
    }
    *ires = rollin_(n);
    if (*ires == b_1.nil) {
	goto L998;
    }
    goto L1;

/* ROLLOUT */

L11060:
    if (*n < 1 || *n > b_1.maxlun) {
	goto L25000;
    }
/*   G6: ROLLOU ignores every write error, so a unit that is not open ran a  */
/*   full compacting collection and then answered N as though the image had  */
/*   been written.  Refuse it, and refuse the reserved units -- (ROLLOUT 6)  */
/*   sprayed a binary image at the terminal.                                 */
    if (*n == b_1.lunsys || *n == b_1.lunins || *n == b_1.lunuts
	    || ! f4_isopen(*n)) {
	goto L25000;
    }
/*   N45: ... AND A UNIT THE WRITES FAILED ON (OPENED FOR INPUT, A FULL     */
/*   DISK) IS AN ERROR TOO, NOT A SAVED IMAGE.                              */
    if (rollou_(n) != 0) {
	goto L25000;
    }
    goto L998;

/* SUB1 */

L11070:
    --(*n);
    irflag = b_1.nil;
    goto L3110;

/* REWIND */

L11080:
    if (*n < 1 || *n > b_1.maxlun) {
	goto L25000;
    }
/*   N26: G6 AND F10 REFUSED THE RESERVED UNITS IN THE OTHER I/O BUILTINS    */
/*   AND REWIND WAS MISSED.  (REWIND 5) WITH STANDARD INPUT FROM A FILE      */
/*   REPLAYED THE WHOLE SESSION FOREVER, AND (REWIND 6) OVERWROTE REDIRECTED */
/*   OUTPUT FROM THE TOP.  REFUSE SYSATOMS, THE TERMINAL IN AND OUT.         */
    if (*n == b_1.lunsys || *n == b_1.lunins || *n == b_1.lunuts) {
	goto L25000;
    }
/*                                      ! FAILS IF THE UNIT IS NOT OPEN */
    if (rew_(n) != 0) {
	goto L25000;
    }
    goto L998;
/* ----------------------------------------------------------------------- */
/*       SUBR 1 (OTHERS) */
/* ----------------------------------------------------------------------- */
/* ALIST 10040 */

/* ARRAYSIZE */

L11190:
    for (i__ = 1; i__ <= 3 || i__ == 1; ++i__) {
/* L11195: */
	arrutl_(&b_1.arg, &c__3, &i__, &j, &args[i__ + 4]);
    }
    if (b_1.ibreak) {
	goto L2400;
    }
    i__2 = b_1.temp1 + b_1.temp2 + b_1.temp3;
    i__1 = mknum_(&i__2);
    i__4 = mknum_(&b_1.temp2);
    i__6 = mknum_(&b_1.temp3);
    i__5 = cons_(&i__6, &b_1.nil);
    i__3 = cons_(&i__4, &i__5);
    *ires = cons_(&i__1, &i__3);
    goto L998;
/* ARRAYP */
L11197:
    if (b_1.arg > a_1.natom) {
	goto L3090;
    }
    if (carcdr_1.car[b_1.arg - 1] == b_1.array) {
	goto L998;
    }
    goto L3090;

/* ATOM */

L11200:
    if (b_1.arg > a_1.nfreet) {
	goto L3100;
    }
L11205:
    if (b_1.arg > a_1.natom) {
	goto L3090;
    }
    s__1 = carcdr_1.car[b_1.arg - 1];
    if (s__1 <= b_1.substr && s__1 >= b_1.array) {
	goto L3090;
    }
    goto L3100;

/* C...R */

/*      THE CODE BELOW MUST BE CHANGED IF CAR NO LONGER IS THE */
/*      FIFT NON-NUMERIC SUBR1. */

L11210:
    ll += -3;
L11211:
    if (b_1.arg > a_1.nfreet) {
	goto L25000;
    }
    i__ = ll % 2;
    if (i__ == 0) {
	*ires = carcdr_1.car[b_1.arg - 1];
    }
    if (i__ != 0) {
	*ires = carcdr_1.cdr[b_1.arg - 1];
    }
    ll /= 2;
    if (ll - 1 <= 0) {
	goto L998;
    } else {
	goto L11211;
    }

/* EVAL */
L11215:
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 19;
    goto L1600;

/* EVLIS */

L11220:
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 19;
    goto L2000;

/* FIXP */
L11225:
    if (b_1.arg <= a_1.nfreet) {
	goto L3090;
    }
    if (b_1.arg > a_1.bignum) {
	goto L998;
    }
    goto L3090;

/* FLOATP */
L11227:
    if (b_1.arg <= a_1.nfreet) {
	goto L3090;
    }
    if (b_1.arg <= a_1.bignum) {
	goto L998;
    }
    goto L3090;

/* GETD */

L11230:
    k = get_(&b_1.arg, &b_1.fncell);
    if (k == b_1.nil) {
	goto L11240;
    }
    *ires = k;
    goto L998;
L11240:
    if (b_1.arg > b_1.fsubr) {
	goto L3090;
    }
    if (b_1.arg == b_1.nil) {
	goto L3090;
    }
    if (b_1.arg > b_1.subr) {
	goto L11250;
    }
    *ires = cons_(&b_1.expr, &b_1.arg);
    goto L998;
L11250:
    *ires = cons_(&b_1.fexpr, &b_1.arg);
    goto L998;

/* LAST */
L11255:
/*                                      ! THE STANDARD SAYS LAST OF A NON-LIST */
/*                                      ! IS NIL, NOT THE ARGUMENT ITSELF */
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L3090;
    }
L11256:
/*   I4: EVERY LIST-WALKING BUILTIN BELOW USES THIS POLL.  E12 GAVE EQUAL A   */
/*   CYCLE ESCAPE, BUT THE TWELVE LOOPS THAT WALK A SPINE WITH A BARE GOTO    */
/*   NEVER LOOKED AT THE BREAK FLAG AT ALL, SO A CIRCULAR ARGUMENT MEANT      */
/*   KILL -9.  CIRCULAR STRUCTURE IS NOT EXOTIC HERE: DOCOLLECT BUILDS ONE ON */
/*   PURPOSE AS ITS ACCUMULATOR, SO (LENGTH Q) ON A HALF-BUILT COLLECTOR USED */
/*   TO HANG THE SYSTEM.  L2400 IS SYSERROR, WHICH CLEARS IBREAK ITSELF.      */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    b_1.temp1 = carcdr_1.cdr[b_1.arg - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L998;
    }
    b_1.arg = carcdr_1.cdr[b_1.arg - 1];
    goto L11256;

/* LENGTH */

L11260:
    k = 0;
L11270:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L11280;
    }
    ++k;
    b_1.arg = carcdr_1.cdr[b_1.arg - 1];
    goto L11270;
L11280:
    *ires = mknum_(&k);
    goto L998;

/* LISTP */

L11290:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L3090;
    }
    goto L998;

/* LITATOM = 11205 */

/* NLISTP */

L11310:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L3100;
    }
    goto L3090;

/* NULL */

L11320:
    if (b_1.arg == b_1.nil) {
	goto L3100;
    }
    goto L3090;

/* NUMBERP */

L11330:
    if (b_1.arg <= a_1.nfreet) {
	goto L3090;
    }
    goto L998;

/* OBLIST */

L11340:
    min__ = b_1.arg;
    if (min__ < b_1.nil || min__ > a_1.natomp) {
	goto L25000;
    }
/*                                          ! MUST BE AN ATOM INDEX -- THE */
/*                                          ! ONE-TRIP LOOP BELOW RUNS EVEN */
/*                                          ! WHEN THE BOUND IS ABSURD */
    *ires = b_1.nil;
    i__1 = min__;
    i__2 = a_1.natomp;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	s__1 = carcdr_1.car[i__ - 1];
	if (! (s__1 <= b_1.substr && s__1 >= b_1.array)) {
	    *ires = cons_(&i__, ires);
	}
/* L11350: */
    }
    goto L998;

/*                                           !  PROMPT SHOULD BE A COMMON */
/* PROMPTTEXT (STRING) = OLD STRING          !   BLOCK CONTAINING */
/*                                           !    CURRENT PROMPT CH */
L11355:
    if (b_1.arg > a_1.natom) {
	goto L3090;
    }
/*   H3: HOLD THE ARGUMENT IN A REGISTER THE COLLECTOR RELOCATES, NOT IN A C   */
/*   LOCAL.  THE MATOM BELOW CAN MOVE ATOMS, AND IRES ALIASES ARG, SO BY THE   */
/*   TIME GETPN RUNS THE C COPY NAMED AN INDEX THAT NO LONGER MEANT ANYTHING   */
/*   -- MEASURED AT 1374 WHILE NATOMP HAD DROPPED TO 1078.  TEMP1 IS FREE HERE */
/*   AND IS A GC ROOT.                                                        */
    b_1.temp1 = b_1.arg;
    i__2 = prompt_1.prolen;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
/* L11356: */
	b_1.abuff[i__ - 1] = prompt_1.protxt[i__ - 1];
    }
    *ires = matom_(&prompt_1.prolen);
    if (b_1.temp1 == b_1.nil) {
	goto L998;
    }
    i__ = getpn_(&b_1.temp1, &main, &jb, &prompt_1.prolen);
    if (prompt_1.prolen > 80) {
	prompt_1.prolen = 80;
    }
    i__2 = prompt_1.prolen;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
/* L11357: */
	i__1 = jb + i__ - 1;
	getch_(b_1.pname, &prompt_1.protxt[i__ - 1], &i__1);
    }
    goto L998;

/* PROG1 = GOTO 998 */
/* RETURN = 20150 */

/* REVERSE */

L11360:
    iret = 1;
/*          SEQUENCE USED ALSO BY APPEND */
L11370:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L11410;
    }
    b_1.temp1 = b_1.nil;
L11390:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    icar = carcdr_1.car[b_1.arg - 1];
    b_1.temp1 = cons_(&icar, &b_1.temp1);
    b_1.arg = carcdr_1.cdr[b_1.arg - 1];
    if (! (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet)) {
	goto L11390;
    }
/* L11400: */
    *ires = b_1.temp1;
/*            RETURN LIST */
    switch (iret) {
	case 1:  goto L998;
	case 2:  goto L12070;
    }
/*             RETURN ATOM */
L11410:
    switch (iret) {
	case 1:  goto L998;
	case 2:  goto L12060;
    }

L11415:
    if (b_1.arg > a_1.natom) {
	goto L3090;
    }
    if (carcdr_1.car[b_1.arg - 1] == b_1.string) {
	goto L998;
    }
    if (carcdr_1.car[b_1.arg - 1] == b_1.substr) {
	goto L998;
    }
    goto L3090;
/* ZEROP */

L11420:
    if (b_1.arg == a_1.numadd) {
	goto L3100;
    }
    if (b_1.arg > a_1.nfreet && b_1.arg <= a_1.bignum) {
/*                                          ! A NUMBER IN THE BIGNUM AREA */
	r__ = gtreal_(&b_1.arg, &i__);
	if (r__ == 0.f) {
	    goto L3100;
	}
    }
    goto L3090;
/* ----------------------------------------------------------------------- */
/*             SUBR 2 */
/* ----------------------------------------------------------------------- */

/* ADDLIST */

L12000:
    i__ = b_1.arg2;
L12010:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (i__ <= a_1.natom || i__ > a_1.nfreet) {
	goto L12020;
    }
    if (b_1.arg == carcdr_1.car[i__ - 1]) {
	goto L12030;
    }
    i__ = carcdr_1.cdr[i__ - 1];
    goto L12010;
L12020:
    *ires = cons_(&b_1.arg, &b_1.arg2);
    goto L998;
L12030:
    *ires = b_1.arg2;
    goto L998;

/* ALPHORDER */

/* ** CHANGED BY TR TO BE EQUIVALENT WITH INTERLISP */
L12040:
    if (b_1.arg <= a_1.nfreet || b_1.arg2 <= a_1.nfreet) {
	goto L12041;
    }
    r__ = gtreal_(&b_1.arg, &i__);
    s = gtreal_(&b_1.arg2, &j);
/*   E11: REAL is a 24-bit-mantissa single, while small integers run to     */
/*   ISMALL = 1073690323.  Converting both operands to REAL collapsed every */
/*   pair differing below the 2**24 granule, so the ordering predicates     */
/*   were wrong over most of the integer range -- and disagreed with EQUAL, */
/*   which has always compared integers exactly.  GTREAL returns 0.0 for a  */
/*   small integer and leaves the value in IRETUR, so "both 0.0" is the     */
/*   integer case; the mixed case goes through DOUBLEREAL, which holds      */
/*   every SMALLNUM exactly.                                                */
    if (r__ == 0.f && s == 0.f) {
	if (i__ <= j) {
	    goto L3100;
	} else {
	    goto L3090;
	}
    }
    dr = r__ == 0.f ? (doublereal) i__ : (doublereal) r__;
    ds = s == 0.f ? (doublereal) j : (doublereal) s;
    if (dr - ds <= 0.) {
	goto L3100;
    } else {
	goto L3090;
    }
L12041:
    if (b_1.arg > a_1.nfreet) {
	goto L3100;
    }
    if (b_1.arg2 > a_1.nfreet) {
	goto L3090;
    }
    if (b_1.arg > a_1.natom) {
	goto L3100;
    }
/*            HERE ARG = LITERAL ATOM */
    if (b_1.arg2 > a_1.natom) {
	goto L3100;
    }
/*            HERE ALSO ARG2 = LITERAL ATOM */
    if (comppn_(&b_1.arg, &b_1.arg2) <= 0) {
	goto L3100;
    } else {
	goto L3090;
    }

/* APPEND */

L12050:
    iret = 2;
    goto L11370;
/*             TO REVERSE */
L12060:
    *ires = b_1.arg2;
/*             ATOM RETURNED */
    goto L998;
L12070:
    i__ = carcdr_1.cdr[b_1.arg - 1];
/*             LIST RETURNED */
/* *SETC*      CALL SETCDR(ARG,ARG2) */
    carcdr_1.cdr[b_1.arg - 1] = b_1.arg2;
    if (i__ == b_1.nil) {
	goto L998;
    }
    b_1.arg2 = b_1.arg;
    b_1.arg = i__;
    goto L12070;


/* CONS */

L12090:
    *ires = cons_(&b_1.arg, &b_1.arg2);
    goto L998;

/* DIFFERENCE */

L12100:
    if (b_1.arg <= a_1.nfreet) {
	goto L25020;
    }
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    irflag = b_1.nil;
/*   F4: an operand above BIGNUM is a small integer, one below it is a float. */
/*   The old test was "GTREAL returned 0.0", which a float zero also passes,  */
/*   so (PLUS 0.0 1) came back as the *integer* 1.  And the mixed case used   */
/*   to convert the integer with (real) -- a 24-bit mantissa -- before        */
/*   subtracting, throwing away every bit above 2**24 in advance of the       */
/*   operation rather than after it.  Combine in DOUBLEREAL and let MKREAL do */
/*   the single rounding at L3120.                                            */
    dr = gtreal_(&b_1.arg, &i__);
    ds = gtreal_(&b_1.arg2, &j);
    if (b_1.arg > a_1.bignum && b_1.arg2 > a_1.bignum) {
	*n = i__ - j;
	goto L3110;
    }
/*                                      MIXED, OR BOTH FLOATS (L12105) */
    irflag = b_1.t;
    if (b_1.arg > a_1.bignum) {
	dr = (doublereal) i__;
    }
    if (b_1.arg2 > a_1.bignum) {
	ds = (doublereal) j;
    }
    dr -= ds;
    r__ = (real) dr;
    goto L3110;

/* ELT */

L12112:
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    i__1 = getnum_(&b_1.arg2);
    arrutl_(&b_1.arg, &c__1, &c__1, &i__1, &b_1.temp1);
    if (b_1.ibreak) {
	goto L2400;
    }
    *ires = jpname[b_1.temp1 - 1];
    goto L998;

/* ELTI */

L12114:
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    i__1 = getnum_(&b_1.arg2);
    arrutl_(&b_1.arg, &c__1, &c__2, &i__1, &b_1.temp1);
    if (b_1.ibreak) {
	goto L2400;
    }
    *ires = mknum_(&ipname[b_1.temp1 - 1]);
    goto L998;

/* ELTR */

L12116:
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    i__1 = getnum_(&b_1.arg2);
    arrutl_(&b_1.arg, &c__1, &c__3, &i__1, &b_1.temp1);
    if (b_1.ibreak) {
	goto L2400;
    }
/*   N11: MKREAL READS ITS ARGUMENT ONLY AFTER IT HAS MADE ROOM, AND MAKING */
/*   ROOM CAN RUN GARB(3), WHICH COMPACTS PNAME -- SO A POINTER INTO PNAME   */
/*   WAS STALE BY THE TIME IT WAS READ (ELTR RETURNED ANOTHER STRING'S BYTES */
/*   AS A FLOAT), AND WHEN THOSE BYTES WERE NOT A FINITE FLOAT MKREAL'S CLAMP */
/*   WROTE FLT_MAX THROUGH IT INTO WHATEVER HAD MOVED THERE.  TEMP1 ITSELF IS */
/*   A RAW PNAME INDEX IN A GC ROOT.  COPY THE VALUE OUT FIRST.              */
    eltrv = b_1.pname[b_1.temp1 - 1];
    b_1.temp1 = b_1.nil;
    *ires = mkreal_(&eltrv);
    goto L998;

/* EQ */

L12120:
    if (b_1.arg - b_1.arg2 != 0) {
	goto L3090;
    } else {
	goto L3100;
    }

/* EQUAL */

L12130:
    *ires = equal_(&b_1.arg, &b_1.arg2);
    goto L998;

/* EVALA */

L12140:
    if (b_1.arg2 > a_1.nfreet) {
	goto L25010;
    }
/*                                      ! THE A-LIST MUST BE A LIST */
    iprev = jaan_1.tops;
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.sform;
    jaan_1.jill[jaan_1.tops - 1] = b_1.arg2;
L12141:
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	goto L12142;
    }
/*                                      ! END OF A-LIST, OR A DOTTED TAIL */
    b_1.temp1 = carcdr_1.car[b_1.arg2 - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L12142;
    }
    if (TOPS_FULL()) {
	jaan_1.tops = iprev;
	goto L25095;
    }
    ++jaan_1.tops;
    b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
    jaan_1.jack[jaan_1.tops - 1] = carcdr_1.car[b_1.temp1 - 1];
    jaan_1.jill[jaan_1.tops - 1] = carcdr_1.cdr[b_1.temp1 - 1];
    goto L12141;
L12142:
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = 0;
    jaan_1.jill[jaan_1.tops - 1] = iprev;
/*   N3: ENV IS A FRAME INDEX, NOT A POINTER, BUT THE A-STACK IS A GC ROOT   */
/*   AND GARB'S STEP 6 RELOCATES IT BY NUMERIC RANGE: A COLLECTION INSIDE    */
/*   THE EVALUATION TURNED A SAVED ENV OF 350 INTO 300 AND THE CALLER CAME   */
/*   BACK TO THE WRONG FRAME, READING ANOTHER FRAME'S VARIABLES.  SAVE IT AS */
/*   A SMALL INTEGER (ENV + NUMADD), WHICH IS ABOVE EVERY RELOCATED RANGE.   */
/*   THE SAME AT APPLYA, EVSTK AND APPLYSTK.                                 */
    i__1 = jaan_1.env + a_1.numadd;
    apush_(&i__1);
    jaan_1.env = jaan_1.tops;
    fpush_(&c__20);
    goto L1600;
/* --R20        RETURN FROM EVAL(ARG) */
L12150:
    i__1 = jaan_1.env + a_1.numadd;
    apop_(&i__1);
    jaan_1.env = i__1 - a_1.numadd;
    jaan_1.tops = jaan_1.jill[jaan_1.tops - 1];
    goto L998;

/* EVSTK */
L12160:
    iprev = jaan_1.tops;
/*   E7: GETNUM assumes a number.  For anything at or below BIGNUM it calls  */
/*   GTREAL, which indexes PNAME at I+DPNAME -- for NIL that is ~400 KB      */
/*   below the allocation.  The frame-index range test below is right, it    */
/*   just runs one line too late.                                           */
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25035;
    }
    b_1.temp1 = getnum_(&b_1.arg2);
    if (b_1.temp1 < 0 || b_1.temp1 > jaan_1.tops || (b_1.temp1 != 0 && jaan_1.jack[
	    b_1.temp1 - 1] > 0)) {
	goto L25035;
    }
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = -b_1.temp1;
    jaan_1.jill[jaan_1.tops - 1] = iprev;
/*                                      N3: ENV SAVED AS A SMALL INTEGER */
    i__1 = jaan_1.env + a_1.numadd;
    apush_(&i__1);
    jaan_1.env = jaan_1.tops;
    fpush_(&c__5);
    goto L1600;
/* R-5 */
L12185:
    jaan_1.tops = jaan_1.jill[jaan_1.tops - 1];
    i__1 = jaan_1.env + a_1.numadd;
    apop_(&i__1);
    jaan_1.env = i__1 - a_1.numadd;
    goto L998;
/* GETP */

L12190:
    *ires = get_(&b_1.arg, &b_1.arg2);
    goto L998;

/* GREATERP */

L12200:
    if (b_1.arg <= a_1.nfreet) {
	goto L25020;
    }
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    r__ = gtreal_(&b_1.arg, &i__);
    s = gtreal_(&b_1.arg2, &j);
/*   E11: exact integer comparison, double for the mixed case.  See L12040. */
    if (r__ == 0.f && s == 0.f) {
	if (i__ <= j) {
	    goto L3090;
	} else {
	    goto L3100;
	}
    }
    dr = r__ == 0.f ? (doublereal) i__ : (doublereal) r__;
    ds = s == 0.f ? (doublereal) j : (doublereal) s;
    if (dr - ds <= 0.) {
	goto L3090;
    } else {
	goto L3100;
    }

/* IQUOREM */

L12205:
    if (b_1.arg <= a_1.nfreet) {
	goto L25020;
    }
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
/*   N45: GETNUM SATURATES A FLOAT BEYOND THE INTEGER RANGE TO 2**31-1, SO   */
/*   (IQUOREM 3.0E9 7) DIVIDED 2147483647, AND FIX -- (CAR (IQUOREM N 1)) -- */
/*   TURNED 3.0E9 INTO 2.1474836E9 WITHOUT A WORD.  SUCH A FLOAT IS ALREADY  */
/*   A WHOLE NUMBER, AND AN INTEGER THAT LARGE IS A FLOAT HERE ANYWAY ((FIX   */
/*   2.0E9) IS 2.E9), SO DIVIDE IN DOUBLE AND HAND BACK A FLOAT WHERE THE    */
/*   RESULT DOES NOT FIT.  BOTH ARGUMENTS ARE TRUNCATED FIRST, AS GETNUM     */
/*   TRUNCATES THEM BELOW.                                                   */
    r__ = gtreal_(&b_1.arg, &i__1);
    s = gtreal_(&b_1.arg2, &j);
    if (abs(r__) >= a_1.bigmax || abs(s) >= a_1.bigmax) {
	iqa = b_1.arg > a_1.bignum ? (doublereal) i__1 : trunc((doublereal) r__);
	iqb = b_1.arg2 > a_1.bignum ? (doublereal) j : trunc((doublereal) s);
	if (iqb == 0.) {
	    goto L25010;
	}
	iqr = fmod(iqa, iqb);
	iqa = (iqa - iqr) / iqb;
/*   P4: THE QUOTIENT WAS HELD IN A C LOCAL WHILE THE REMAINDER WAS MADE.   */
/*   BOTH CAN BE FLOATS, AND THE SECOND MKREAL CAN RUN GARB(2): THE FIRST    */
/*   FLOAT, UNMARKED, WAS LEFT BELOW THE NEW NUMBP IN FREE SPACE, AND THE    */
/*   PAIR POINTED AT IT -- RIGHT UNTIL FLOAT SPACE FILLED DOWN TO THAT SLOT  */
/*   AGAIN, THEN WHATEVER WAS ALLOCATED THERE ((3.3333332E9 . R) BECAME      */
/*   (1.5 . R)).  KEEP IT IN TEMP1, A GC ROOT; A FLOAT OR SMALL INTEGER      */
/*   THERE IS RELOCATED CORRECTLY.  CONS PROTECTS ITS OWN TWO ARGUMENTS.     */
	if (abs(iqa) < a_1.bigmax) {
	    i__3 = (integer) iqa;
	    b_1.temp1 = mknum_(&i__3);
	} else {
	    r__ = (real) iqa;
	    b_1.temp1 = mkreal_(&r__);
	}
	if (abs(iqr) < a_1.bigmax) {
	    i__5 = (integer) iqr;
	    b_1.temp2 = mknum_(&i__5);
	} else {
	    r__ = (real) iqr;
	    b_1.temp2 = mkreal_(&r__);
	}
	*ires = cons_(&b_1.temp1, &b_1.temp2);
	b_1.temp1 = b_1.nil;
	b_1.temp2 = b_1.nil;
	goto L998;
    }
    j = getnum_(&b_1.arg2);
    if (j == 0) {
	goto L25010;
    }
    i__1 = getnum_(&b_1.arg);
    i__3 = i__1 / j;
    i__2 = mknum_(&i__3);
    i__5 = i__1 % j;
    i__4 = mknum_(&i__5);
    *ires = cons_(&i__2, &i__4);
    goto L998;

/* LESSP */

L12210:
    if (b_1.arg <= a_1.nfreet) {
	goto L25020;
    }
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    r__ = gtreal_(&b_1.arg, &i__);
    s = gtreal_(&b_1.arg2, &j);
/*   E11: exact integer comparison, double for the mixed case.  See L12040. */
    if (r__ == 0.f && s == 0.f) {
	if (i__ >= j) {
	    goto L3090;
	} else {
	    goto L3100;
	}
    }
    dr = r__ == 0.f ? (doublereal) i__ : (doublereal) r__;
    ds = s == 0.f ? (doublereal) j : (doublereal) s;
    if (dr - ds >= 0.) {
	goto L3090;
    } else {
	goto L3100;
    }

/* MAPC (ARG, ARG2, ARG3) */

L12220:
    i__ = 1;
L12230:
/*   N45: MAP AND MAPC TAKE FOUR A-STACK SLOTS (THIS ONE AND L12240'S       */
/*   THREE), MAPCAR AND MAPLIST SIX (L12320'S THREE TOO), AND WRITE THEM    */
/*   BEFORE THE FIRST FPUSH TESTS IP AGAINST JP.  NOT REPRODUCED: A MAP     */
/*   FUNCTION IS REACHED THROUGH EVAL, WHICH KEEPS A 150-SLOT MARGIN, OR    */
/*   THROUGH A CHAIN OF APPLYS, WHICH RUNS OUT OF THE JILL STACK FIRST.     */
/*   TEST ANYWAY, AND OVERFLOW THE WAY FPUSH'S LABEL 16 DOES.               */
    if (b_1.jp - 4 <= b_1.ip) {
	goto L25090;
    }
    --b_1.jp;
    b_1.stack[b_1.jp - 1] = i__;
/*             SEQUENCE USED ALSO BY MAP, MAPCAR, MAPLIST */
L12240:
    b_1.jp += -3;
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L12300;
    }
    b_1.stack[b_1.jp + 1] = b_1.arg2;
    b_1.stack[b_1.jp] = b_1.arg3;
    b_1.stack[b_1.jp - 1] = b_1.arg;
L12250:
    icar = b_1.arg;
    if (b_1.stack[b_1.jp + 2] == 1 || b_1.stack[b_1.jp + 2] == 3) {
	icar = carcdr_1.car[b_1.arg - 1];
    }
    b_1.arg3 = b_1.stack[b_1.jp];
    b_1.arg = b_1.stack[b_1.jp + 1];
    b_1.arg2 = cons_(&icar, &b_1.nil);
    fpush_(&c__14);
    goto L1500;

/* --R14        RETURN FROM APPLY */

L12260:
    if (b_1.stack[b_1.jp + 2] < 3) {
	goto L12270;
    }
    ist = b_1.stack[b_1.jp + 3];
/* *SETC*      CALL SETCDR(IST,CONS(IRES,NIL)) */
    carcdr_1.cdr[ist - 1] = cons_(ires, &b_1.nil);
    b_1.stack[b_1.jp + 3] = carcdr_1.cdr[ist - 1];
L12270:
    b_1.arg2 = b_1.stack[b_1.jp - 1];
    b_1.arg = b_1.stack[b_1.jp];
    if (b_1.arg == b_1.nil) {
	goto L12280;
    }
/*        THIRD ARGUMENT NOT NIL. APPLY STEP FUNCTION */
    b_1.arg2 = cons_(&b_1.arg2, &b_1.nil);
    fpush_(&c__21);
    goto L1500;
L12280:
    b_1.arg = carcdr_1.cdr[b_1.arg2 - 1];

/* --R21        RETURN FROM APPLY(ARG,ARG2) */

L12290:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L12300;
    }
    b_1.stack[b_1.jp - 1] = b_1.arg;
    goto L12250;
L12300:
    b_1.jp += 4;
    if (b_1.stack[b_1.jp - 2] < 3) {
	goto L3090;
    }
    icar = b_1.stack[b_1.jp - 1];
/*   P11: THIS WAS SETCDR(ICAR,ARG), AND ARG IS WHATEVER STOPPED THE WALK:   */
/*   THE ARGUMENT ITSELF WHEN IT WAS NOT A LIST -- (MAPCAR 'FOO 'CAR) WAS    */
/*   FOO, (MAPCAR 5 'ADD1) WAS 5 -- OR A DOTTED TAIL, SO (MAPCAR '(1 2 . 3)  */
/*   'ADD1) WAS (2 3 . 3).  THE RESULT OF MAPCAR AND MAPLIST IS A PROPER     */
/*   LIST OF WHAT THE FUNCTION RETURNED, AS IN INTERLISP.                    */
    carcdr_1.cdr[icar - 1] = b_1.nil;
    icar = b_1.stack[b_1.jp];
    *ires = carcdr_1.cdr[icar - 1];
    b_1.jp += 2;
    goto L998;

/* MAPCAR */

L12310:
    i__ = 3;
L12320:
/*                                      ! N45: SEE L12230 */
    if (b_1.jp - 6 <= b_1.ip) {
	goto L25090;
    }
    b_1.jp += -3;
    b_1.stack[b_1.jp + 1] = cons_(&b_1.nil, &b_1.nil);
    b_1.stack[b_1.jp] = b_1.stack[b_1.jp + 1];
    b_1.stack[b_1.jp - 1] = i__;
    goto L12240;

/* MAP */

L12330:
    i__ = 2;
    goto L12230;

/* MAPLIST */

L12340:
    i__ = 4;
    goto L12320;

/* OPEN0 */

L12345:
    i__2 = cons_(&b_1.arg2, &b_1.arg3);
    i__1 = cons_(&b_1.arg, &i__2);
    i__ = openf_(&i__1);
    if (i__ > 0) {
	*ires = mknum_(&i__);
    }
    if (i__ <= 0) {
	*ires = b_1.nil;
    }
    goto L998;


/* MEMB */

L12350:
    i__ = b_1.arg;
    *ires = b_1.arg2;
L12360:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (*ires <= a_1.natom || *ires > a_1.nfreet) {
	goto L3090;
    }
    if (i__ == carcdr_1.car[*ires - 1]) {
	goto L998;
    }
    *ires = carcdr_1.cdr[*ires - 1];
    goto L12360;

/* MEMBER */

L12390:
    i__ = b_1.arg;
    *ires = b_1.arg2;
L12400:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (*ires <= a_1.natom || *ires > a_1.nfreet) {
	goto L3090;
    }
    icar = carcdr_1.car[*ires - 1];
    if (equal_(&i__, &icar) != b_1.nil) {
	goto L998;
    }
/*   I4: EQUAL HAS A POLL OF ITS OWN, AND IT CLEARS F4_BREAK_PENDING AND THEN */
/*   RETURNS NIL -- WHICH THIS LOOP READ AS "NOT THIS ELEMENT" AND CARRIED ON.*/
/*   THAT MADE MEMBER *WORSE* THAN A LOOP WITH NO POLL AT ALL: THE FIRST      */
/*   CTRL-C WAS SWALLOWED AND EVERY LATER ONE MET A FLAG THE PREVIOUS         */
/*   ITERATION HAD ALREADY CLEARED.  IBREAK IS EQUAL'S WAY OF SAYING WHICH    */
/*   OF THE TWO NILS IT MEANT.                                               */
    if (b_1.ibreak) {
	goto L2400;
    }
/*   AND EQUAL ANSWERS NIL WITH THE MARKER 16 IN THE F-STACK WHEN IT RUNS OUT */
/*   OF A-STACK OR OF ITS NODE BUDGET.  WITHOUT THIS TEST THE WALK CARRIED ON */
/*   AND PAID THAT COST ONCE PER ELEMENT BEFORE 999 GOT TO REPORT IT.         */
    if (b_1.stack[b_1.ip - 1] == 16) {
	goto L998;
    }
    *ires = carcdr_1.cdr[*ires - 1];
    goto L12400;

/* NCHARS */

L12430:
    if (b_1.arg > a_1.natom) {
	goto L12431;
    }
    if (b_1.arg2 == b_1.nil && carcdr_1.car[b_1.arg - 1] != b_1.array) {
	goto L12460;
    }
L12431:
    i__1 = cons_(&b_1.arg, &b_1.nil);
    *ires = nchars_(&i__1, &b_1.arg2);
/* 12440 = RETURN ALSO FROM PACK, UNPACK, PUTINT, CONCAT */
L12440:
/*                                      ! N1 AUDIT: SAVED AS PRTPOS + NUMADD */
/*                                      ! (NCHARS_); A FAILED POP LEAVES     */
/*                                      ! PRTPOS AS IT IS                     */
    i__ = b_1.prtpos + a_1.numadd;
    apop_(&i__);
    b_1.prtpos = i__ - a_1.numadd;
/*   N27: THE WHOLE BUFFER, AS NCHARS_ SAVED IT -- NOT JUST 1..MARG.         */
    i__1 = (integer) (sizeof b_1.prbuff / sizeof b_1.prbuff[0]);
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L12450: */
	b_1.prbuff[i__ - 1] = b_1.buff[i__ - 1];
    }
/*   I4: NCHARS WALKS ITS ARGUMENT'S SPINE WITH A BARE GOTO AND SO USED TO   */
/*   HANG ON A CIRCULAR LIST.  ITS POLL ONLY RAISES IBREAK AND LETS NCHARS   */
/*   RETURN THE NORMAL WAY, BECAUSE PRBUFF AND PRTPOS MUST BE PUT BACK FIRST */
/*   -- WHICH IS WHAT THE LOOP ABOVE DOES.  PACK, UNPACK, CONCAT AND NCHARS  */
/*   ALL RETURN THROUGH HERE.  ONLY ERRTYP 26 (KEYBOARD INTERRUPT) IS TAKEN: */
/*   PRIN1 ALSO RAISES IBREAK FROM IN HERE, FOR A BAD SUBSTRING, AND THAT ONE*/
/*   HAS ALWAYS BEEN LEFT TO SURFACE AT THE CALLING LISP FUNCTION.           */
    if (b_1.ibreak && b_1.errtyp == 26) {
	goto L2400;
    }
    goto L998;
L12460:
    if (0 > getpn_(&b_1.arg, &main, &jb, &ipl)) {
	goto L25020;
    }
    *ires = mknum_(&ipl);
    goto L998;

/* NCONC */

L12470:
    i__ = 0;
    b_1.temp1 = b_1.arg;
L12480:
/*                                      ! K4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L12490;
    }
    i__ = b_1.temp1;
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
    goto L12480;
L12490:
    if (i__ == 0) {
	goto L12060;
    }
/* *SETC*      CALL SETCDR(I, ARG2) */
    carcdr_1.cdr[i__ - 1] = b_1.arg2;
    goto L998;

/* NCONC1 */

L12500:
    b_1.arg2 = cons_(&b_1.arg2, &b_1.nil);
    goto L12470;

/* NEQ */

L12510:
    if (b_1.arg - b_1.arg2 != 0) {
	goto L3100;
    } else {
	goto L3090;
    }

/* NTH */
L12515:
    if (b_1.arg2 <= a_1.bignum) {
	goto L25020;
    }
    if (b_1.arg2 <= a_1.numadd) {
	goto L12519;
    }
    *n = b_1.arg2 - 1;
L12516:
    if (*n <= a_1.numadd) {
	goto L998;
    }
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
/*                                      ! U3.5: THE LIST RAN OUT WITH N STILL  */
/*                                      ! TO GO.  THE ANSWER IS NIL, NOT THE   */
/*                                      ! ATOM A DOTTED LIST ENDS IN:          */
/*                                      ! (NTH '(A . B) 2) IS B, WITH 3 NIL.   */
	*ires = b_1.nil;
	goto L998;
    }
    b_1.arg = carcdr_1.cdr[b_1.arg - 1];
    --(*n);
    goto L12516;
/*     INTERLISP GIVES (CONS NIL ARG) FOR N<=0 */
L12519:
    *ires = cons_(&b_1.nil, &b_1.arg);
    goto L998;

/* PACK */

L12520:
/*             PRBUFF IS A *LINE* BUFFER: AS SOON AS PRTPOS PASSES MARG, */
/*             PRIN1 CALLS TERPRI, WHICH FLUSHES AND CLEARS IT.  READING THE */
/*             TEXT BACK OUT OF PRBUFF THEREFORE USED TO LOSE EVERY CHARACTER */
/*             PAST THE PRINT MARGIN, SILENTLY.  COLLECT IT IN A PRINT NAME */
/*             INSTEAD, THE WAY CONCAT DOES (IFLG2 = T MAKES TERPRI APPEND */
/*             EACH FLUSHED LINE TO PNAME), THEN HAND THAT TO IREAD. */
/*                                      P2: CCPRINT MAKES THE STRING IN     */
/*                                      TEMP1, AN ARGS SLOT, AND COLLECTS   */
/*                                      BEFORE THE PRINT, NEVER DURING IT   */
    if (ccprint_(&b_1.arg, &b_1.arg2) == b_1.nil) {
	*ires = b_1.nil;
	goto L998;
    }
/*                                      NOT VIA 12440: NCHARS HAS NOT RUN, SO */
/*                                      THERE IS NO PUSHED PRTPOS TO POP */
    b_1.arg2 = 0;
    if (0 <= getpn_(&b_1.temp1, &main, &jb, &ipl)) {
	b_1.arg2 = ipl;
    }
/*                                       SAVE CHT,CHR */
/*                                      ALSO FROM GETINT */
/* L12530: */
    if (b_1.arg2 > 0) {
	goto L12525;
    }
    *ires = matom_(&c__0);
    goto L12440;
L12525:
    if (b_1.arg2 <= b_1.iobuff) {
	goto L12530;
    }
/*                                      RATOM COLLECTS A LITERAL ATOM IN */
/*                                      ABUFF, WHICH HOLDS IOBUFF BYTES, SO */
/*                                      A LONGER RESULT CANNOT BE AN ATOM. */
/*                                      RETURN THE STRING WE JUST BUILT -- */
/*                                      SAME CHARACTERS, NOTHING LOST -- */
/*                                      RATHER THAN A TRUNCATION. */
    *ires = b_1.temp1;
    goto L12440;
L12530:
    i__1 = jb;
    i__2 = b_1.arg2;
    for (i__ = 1; i__ <= i__2; ++i__) {
	getch_(b_1.pname, &ic, &i__1);
	b_1.prbuff[i__ - 1] = ic;
	++i__1;
    }
/* L12535: */
    n1 = b_1.cht;
    n2 = b_1.chr;
    b_1.cht = 0;
    b_1.prtpos = 1;
    b_1.iflg2 = b_1.t;
    *ires = iread_(&c__1);
    b_1.iflg2 = b_1.nil;
    b_1.cht = n1;
    b_1.chr = n2;
/*                                      ! K5: SEE 10100 */
    if (b_1.ibreak && b_1.errtyp == 12) {
	goto L2400;
    }
    goto L12440;

/* QUOTIENT */

L12540:
    if (b_1.arg <= a_1.nfreet) {
	goto L25020;
    }
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    irflag = b_1.nil;
/*   F4: see L12100. */
    dr = gtreal_(&b_1.arg, &i__);
    ds = gtreal_(&b_1.arg2, &j);
    if (b_1.arg > a_1.bignum && b_1.arg2 > a_1.bignum) {
	if (j == 0) {
	    goto L25010;
	}
	*n = i__ / j;
	goto L3110;
    }
/*                                      MIXED, OR BOTH FLOATS (L12545) */
    irflag = b_1.t;
    if (b_1.arg > a_1.bignum) {
	dr = (doublereal) i__;
    }
    if (b_1.arg2 > a_1.bignum) {
	ds = (doublereal) j;
    }
    if (ds == 0.) {
	goto L25010;
    }
    dr /= ds;
    r__ = (real) dr;
    goto L3110;

/* RPLACA */

L12570:
    iret = 1;
L12580:
    if (b_1.arg == b_1.nil || b_1.arg == b_1.t) {
	goto L25020;
    }
    if (b_1.arg > a_1.nfreet) {
	goto L25020;
    }
    if (b_1.arg > a_1.natom) {
	goto L12590;
    }
    s__1 = carcdr_1.car[b_1.arg - 1];
    if (s__1 <= b_1.substr && s__1 >= b_1.array) {
	goto L25020;
    }
/*   I1: A LITERAL ATOM'S CAR IS BOTH ITS VALUE CELL AND ITS TYPE TAG -- */
/*   CAR(X) == ARRAY *IS* THE DEFINITION OF "X IS AN ARRAY", SO STORING THE */
/*   MARKER ATOM AS A VALUE MAKES AN ORDINARY ATOM ANSWER THAT TEST AND ITS */
/*   PRINT NAME IS THEN DECODED AS AN ARRAY HEADER.  SETQ, SET, SETTOPVAL AND */
/*   RPAQ ALL ARRIVE HERE, WHICH IS WHY THE TEST IS HERE RATHER THAN IN EACH */
/*   OF THEM.  A CONS CELL'S CAR IS NOT A TYPE TAG, SO THE 12590 ENTRY -- THE */
/*   ONE TAKEN WHEN ARG IS A LIST -- IS DELIBERATELY LEFT ALONE.  ARRUTL      */
/*   VALIDATES THE HEADER IT DECODES AS WELL; EITHER TEST CLOSES THIS ALONE.  */
/*   NOBIND IS NOT INCLUDED: IT IS A VALUE-CELL SENTINEL RATHER THAN A TYPE   */
/*   TAG, FORGING IT ONLY MAKES A VARIABLE READ AS UNBOUND, AND REFUSING IT   */
/*   WOULD REMOVE THE ONLY WAY TO UNBIND ONE.                                */
    if (b_1.arg2 <= b_1.substr && b_1.arg2 >= b_1.array) {
	goto L25010;
    }
/* *SETC*12590 CALL SETCAR(ARG, ARG2) */
L12590:
    carcdr_1.car[b_1.arg - 1] = b_1.arg2;
    if (iret == 2) {
	b_1.arg = b_1.arg2;
    }
    goto L998;

/* RPLACD */

L12600:
    if (b_1.arg == b_1.nil) {
/*                                      ! U1.14: RPLACD[NIL;NIL] IS ALLOWED */
/*                                      ! (AND IS A NO-OP); ANYTHING ELSE   */
/*                                      ! INTO NIL IS STILL AN ERROR.       */
	if (b_1.arg2 == b_1.nil) {
	    goto L998;
	}
	goto L25020;
    }
    if (b_1.arg > a_1.nfreet) {
	goto L25020;
    }
    if (b_1.arg > a_1.natom) {
	goto L12610;
    }
    s__1 = carcdr_1.car[b_1.arg - 1];
    if (s__1 <= b_1.substr && s__1 >= b_1.array) {
	goto L25020;
    }
/* *SETC*12610 CALL SETCDR(ARG, ARG2) */
L12610:
    carcdr_1.cdr[b_1.arg - 1] = b_1.arg2;
    goto L998;

/* RPT */

L12620:
    if (b_1.arg <= a_1.bignum) {
	goto L25020;
    }
    apush_(&b_1.arg);
    *n = b_1.arg;
    b_1.arg = b_1.arg2;
    apush_(&b_1.arg2);
/*                                      ! THE STANDARD SAYS RPT RETURNS THE */
/*                                      ! VALUE OF THE LAST EVALUATION (NIL IF */
/*                                      ! THE BODY NEVER RUNS).  KEEP IT ON THE */
/*                                      ! A-STACK SO IT SURVIVES A GBC. */
/*                                      ! SLOTS: JP-1 = LAST VALUE, JP = FORM, */
/*                                      !        JP+1 = COUNT */
    apush_(&b_1.nil);
L12630:
    if (*n <= a_1.numadd) {
	goto L12650;
    }
    fpush_(&c__22);
    goto L1600;

/* --R22       RETURN FROM EVAL(ARG) */

L12640:
    b_1.stack[b_1.jp - 1] = *ires;
    *n = b_1.stack[b_1.jp + 1] - 1;
    b_1.stack[b_1.jp + 1] = *n;
    b_1.arg = b_1.stack[b_1.jp];
    goto L12630;
L12650:
    *ires = b_1.stack[b_1.jp - 1];
    b_1.jp += 3;
    goto L998;

/* SASSOC */
L12655:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	goto L12659;
    }
    b_1.temp1 = carcdr_1.car[b_1.arg2 - 1];
/*   E6: the spine is checked, the element is not.  InterLisp ignores a     */
/*   non-pair entry in an a-list; walking into it reads wild memory, and    */
/*   here it would then be handed to EQUAL as a structure.                  */
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
	goto L12655;
    }
    if41 = carcdr_1.car[b_1.temp1 - 1];
    if (equal_(&b_1.arg, &if41) != b_1.nil) {
	goto L12658;
    }
/*                                      ! I4: SEE THE NOTE AT 12400 -- EQUAL */
/*                                      ! SWALLOWS THE INTERRUPT OTHERWISE, */
/*                                      ! AND ITS OVERFLOW/BUDGET MARKER IS  */
/*                                      ! PAID FOR ONCE PER ELEMENT OTHERWISE */
    if (b_1.ibreak) {
	goto L2400;
    }
    if (b_1.stack[b_1.ip - 1] == 16) {
	goto L998;
    }
    b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
    goto L12655;
L12658:
    *ires = b_1.temp1;
    goto L998;
L12659:
/*   U1.11: NOT FOUND IS NIL.  THIS USED TO RETURN THE TAIL THE WALK STOPPED */
/*   ON, WHICH IS NIL FOR A PROPER LIST AND THE ATOM FOR A DOTTED ONE, SO    */
/*   (SASSOC 'Z 'B) WAS B.                                                   */
    *ires = b_1.nil;
    goto L998;

/* SET */

L12660:
    iret = 2;
    if (b_1.arg > a_1.natom) {
	goto L25020;
    }
    local = jaan_1.env;
    if (local <= 0) {
	goto L12580;
    }
/*                                      ! TO RPLACA */
    goto L12675;
L12670:
    local = -jaan_1.jack[local - 1];
    if (local <= 0) {
	goto L12580;
    }
L12675:
    locale = jaan_1.jill[local - 1] + 2;
    k = local;
L12680:
    --k;
    if (k < locale) {
	goto L12670;
    }
    if (jaan_1.jack[k - 1] != b_1.arg) {
	goto L12680;
    }
    jaan_1.jill[k - 1] = b_1.arg2;
    *ires = b_1.arg2;
    goto L998;
/* STRALLOC */

L12690:
    if (b_1.arg <= a_1.nfreet) {
	goto L25020;
    }
    i__ = getnum_(&b_1.arg);
    if (i__ < 0) {
	goto L25020;
    }
/*                                      ! MATOM READS A POSITIVE LENGTH AS */
/*                                      ! "INTERN FROM ABUFF" -- NEVER LET A */
/*                                      ! NEGATIVE COUNT GET THAT FAR */
    if (0 > getpn_(&b_1.arg2, &main, &jb, &ipl)) {
	goto L25010;
    }
/*   N30: THE FILL IS THE FIRST CHARACTER OF C.  AN EMPTY STRING OR AN ARRAY */
/*   HAS NONE, AND THE BYTE AT JB THEN BELONGS TO WHATEVER FOLLOWS IT.       */
    if (i__ > 0 && (ipl < 1 || carcdr_1.car[b_1.arg2 - 1] == b_1.array)) {
	goto L25010;
    }
    i__1 = -i__;
    *ires = matom_(&i__1);
    if (*ires == b_1.nil || i__ == 0) {
	goto L998;
    }
/*   H3: RE-FETCH.  THE MATOM ABOVE CAN RUN THE ATOM-COMPACTING COLLECTOR,     */
/*   WHICH MOVES PRINT NAMES, SO THE JB TAKEN BEFORE IT IS AN OFFSET INTO THE  */
/*   OLD LAYOUT.  IT HAPPENED TO STILL READ THE RIGHT BYTE ONLY BECAUSE STEP 4 */
/*   COMPACTS DOWNWARD AND LEAVES WHAT IT VACATES INTACT.  SUBSTRING, TWENTY   */
/*   LINES DOWN, ALREADY DOES IT THIS WAY.                                    */
    if (0 > getpn_(&b_1.arg2, &main, &jb, &ipl)) {
	goto L25010;
    }
    getch_(b_1.pname, &ich, &jb);
    i__1 = i__;
    for (j = 1; j <= i__1; ++j) {
	putch_(b_1.pname, &ich, &a_1.jbp);
/* L12710: */
	++a_1.jbp;
    }
    goto L998;

/* ASSOC */

L12715:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	goto L12719;
    }
    b_1.temp1 = carcdr_1.car[b_1.arg2 - 1];
/*   E6: skip a non-pair a-list entry rather than walking into it.  */
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
	goto L12715;
    }
    if (b_1.arg == carcdr_1.car[b_1.temp1 - 1]) {
	goto L12718;
    }
    b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
    goto L12715;
L12718:
    *ires = b_1.temp1;
    goto L998;
L12719:
/*                                      ! U1.11: SEE THE NOTE AT 12659 */
    *ires = b_1.nil;
    goto L998;


/* CHTAB */

L12720:
    if (b_1.arg > a_1.natom) {
	goto L25020;
    }
/*   N30: THIS READ THE FIRST BYTE AT THE ATOM'S OWN PNP.  FOR A SUBSTRING   */
/*   THAT IS THE FIRST CHARACTER OF THE WHOLE STRING, NOT OF THE WINDOW --   */
/*   (CHTAB (SUBSTRING "A(C" 2 2)) ANSWERED 10, NOT 2 -- AND FOR AN EMPTY    */
/*   STRING OR AN ARRAY IT IS A NEIGHBOURING BYTE.  DECODE WITH GETPN, AS    */
/*   EVERY OTHER STRING OPERATION DOES, AND REFUSE WHAT HAS NO FIRST         */
/*   CHARACTER.                                                              */
    if (carcdr_1.car[b_1.arg - 1] == b_1.array
	    || 0 > getpn_(&b_1.arg, &main, &jb, &ipl) || ipl < 1) {
	goto L25020;
    }
    getch_(b_1.pname, &ich, &jb);
    *ires = getcht_(&ich) + a_1.numadd;
    if (b_1.arg2 == b_1.nil) {
	goto L998;
    }
    *n = b_1.arg2 - a_1.numadd;
    if (*n < 1 || *n > a_1.nchtyp) {
	goto L25010;
    }
    setcht_(&ich, n);
    goto L998;

/* IOTAB */

L12730:
    n1 = b_1.arg - a_1.numadd;
    if (n1 < 1 || n1 > 10) {
	goto L25020;
    }
    *ires = mknum_(&iotab[n1 - 1]);
    if (n1 == 2) {
	--(*ires);
    }
    if (b_1.arg2 == b_1.nil) {
	goto L998;
    }
    *n = b_1.iobuff;
/*                                      ! PRINT MARGINS (LMARG=7, MARG=8) MUST */
/*                                      ! LEAVE PRIINT'S 19-DIGIT SCRATCH AREA */
/*                                      ! INSIDE PRBUFF */
    if (n1 == 7 || n1 == 8) {
	*n = b_1.iobuff - 20;
    }
    if (n1 != 1) {
	goto L12735;
    }
    if (b_1.arg2 == b_1.t) {
	b_1.arg2 = b_1.lunins + a_1.numadd;
    }
    goto L12740;
L12735:
    if (n1 != 5) {
	goto L12745;
    }
    if (b_1.arg2 == b_1.t) {
	b_1.arg2 = b_1.lunuts + a_1.numadd;
    }
L12740:
    *n = b_1.maxlun;
L12745:
    if (n1 >= 9) {
	*n = a_1.maxint;
    }
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25010;
    }
    n2 = getnum_(&b_1.arg2);
/*                                      ! N45: A FLOAT MUST BE A WHOLE NUMBER */
/*                                      ! -- (IOTAB 8 78.9) SET 78 WITHOUT A  */
/*                                      ! WORD.  A WHOLE ONE STAYS LEGAL: AN  */
/*                                      ! INTEGER PAST THE SMALL RANGE IS A   */
/*                                      ! FLOAT, SO (PRINTLEVEL OLD) MUST TAKE */
/*                                      ! ONE BACK.                           */
    if (b_1.arg2 <= a_1.bignum) {
	r__ = gtreal_(&b_1.arg2, &i__);
	if (r__ != (real) n2) {
	    goto L25010;
	}
    }
    if (n2 < 1 || n2 > *n) {
	goto L25010;
    }
/*                                      ! A LEFT MARGIN PAST ITS RIGHT MARGIN */
/*                                      ! MAKES SHIFT DISCARD A WHOLE INPUT */
/*                                      ! LINE PER CALL AND NEVER YIELD A */
/*                                      ! CHARACTER (LMARGR=3, MARGR=4, */
/*                                      ! LMARG=7, MARG=8) */
    if (n1 == 3 && n2 > b_1.margr) {
	goto L25010;
    }
    if (n1 == 4 && n2 < b_1.lmargr) {
	goto L25010;
    }
    if (n1 == 7 && n2 > b_1.marg) {
	goto L25010;
    }
    if (n1 == 8 && n2 < b_1.lmarg) {
	goto L25010;
    }
/*                                      ! DON'T SELECT A UNIT THAT IS NOT OPEN */
/*                                      ! (N1=1 IS LUNIN, N1=5 IS LUNUT) */
    if ((n1 == 1 || n1 == 5) && ! f4_isopen(n2)) {
	goto L25010;
    }
/*   P18: ... NOR THE TERMINAL THE WRONG WAY ROUND.  (IOTAB 5 5) SELECTED    */
/*   STANDARD INPUT FOR OUTPUT AND EVERY VALUE PRINTED AFTER IT VANISHED;    */
/*   (IOTAB 1 6) READ AN END-OF-FILE FROM STANDARD OUTPUT.  THE SYSATOMS     */
/*   UNIT IS NEITHER.                                                        */
    if ((n1 == 1 && n2 == b_1.lunuts) || (n1 == 5 && n2 == b_1.lunins)
	    || ((n1 == 1 || n1 == 5) && n2 == b_1.lunsys)) {
	goto L25010;
    }
/*   U2.12: EACH OUTPUT UNIT KEEPS ITS OWN UNFINISHED LINE (SEE F4_PRBUF_SAVE   */
/*   IN AUXILLARY.C).  A UNIT WITH NOTHING PARKED STARTS A FRESH LINE.          */
    if (n1 == 5 && n2 != b_1.lunut) {
	f4_prbuf_save((int) b_1.lunut, b_1.prbuff, b_1.prtpos);
	if (! f4_prbuf_load((int) n2, b_1.prbuff, &b_1.prtpos)) {
	    i__1 = (integer) (sizeof b_1.prbuff / sizeof b_1.prbuff[0]);
	    for (i__ = 1; i__ <= i__1; ++i__) {
		b_1.prbuff[i__ - 1] = chars_1.space;
	    }
	    b_1.prtpos = b_1.lmarg;
	}
    }
    iotab[n1 - 1] = n2;
    if (n1 == 2) {
	rdseek_();
	shift_(&c__2);
    }
    goto L998;
/* TAILP */
L12746:
/*                                      ! I4: SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	goto L3090;
    }
/*                                      ! X IS A TAIL OF Y IF IT IS EQ TO SOME */
/*                                      ! NUMBER OF CDRS *GREATER OR EQUAL TO */
/*                                      ! ZERO* OF Y, SO TEST BEFORE CDR'ING; */
/*                                      ! OTHERWISE (TAILP L L) WRONGLY FAILS */
    if (b_1.arg == b_1.arg2) {
	goto L998;
    }
    b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
    goto L12746;

/* UNPACK */

L12750:
/*             SEE PACK (L12520): PRBUFF ONLY EVER HELD THE LAST LINE, SO */
/*             ANYTHING PAST THE PRINT MARGIN WAS SILENTLY DROPPED.  BUILD */
/*             THE WHOLE TEXT AS A PRINT NAME AND WALK THAT INSTEAD -- NO */
/*             LINE BUFFER, AND SO NO LENGTH LIMIT. */
/*   P2: THE ONE-ELEMENT LIST USED TO BE KNOWN ONLY TO A C LOCAL, SO A      */
/*   COLLECTION WHILE NCHARS WALKED IT FREED IT.  IT LIVES IN TEMP2 NOW, AND */
/*   CCPRINT COLLECTS BEFORE THE PRINT, NEVER DURING IT.                    */
    b_1.temp2 = cons_(&b_1.arg, &b_1.nil);
    if (ccprint_(&b_1.temp2, &b_1.arg2) == b_1.nil) {
	b_1.temp2 = b_1.nil;
	*ires = b_1.nil;
	goto L998;
    }
    b_1.temp2 = b_1.nil;
    *ires = b_1.nil;
    nch = 0;
    if (0 <= getpn_(&b_1.temp1, &main, &jb, &ipl)) {
	nch = ipl;
    }
L12760:
    if (nch < 1) {
	goto L12440;
    }
/*                               12440 = RETURN TO NCHARS AND RESET PRBUF */
/*                                      REFETCH EVERY TIME: THE CONS AND THE */
/*                                      MATOM BELOW CAN COLLECT AND MOVE THE */
/*                                      PRINT NAME OUT FROM UNDER US */
    getpn_(&b_1.temp1, &main, &jb, &ipl);
    i__1 = jb + nch - 1;
    getch_(b_1.pname, &ic, &i__1);
    --nch;
    ict = getcht_(&ic);
    if (ict < 13 || ict > 22) {
	goto L12770;
    }
    i__1 = ict - 13 + a_1.numadd;
    *ires = cons_(&i__1, ires);
    goto L12760;
L12770:
    b_1.abuff[0] = ic;
    i__1 = matom_(&c__1);
    *ires = cons_(&i__1, ires);
    goto L12760;

/* XCALL */

L12780:
    if (b_1.arg <= a_1.nfreet) {
	goto L25020;
    }
    i__1 = getnum_(&b_1.arg);
    *ires = xcall_(&i__1, &b_1.arg2);
    goto L998;
/* ----------------------------------------------------------------------- */
/*             SUBR 3 */
/* ----------------------------------------------------------------------- */

/* APPLYA */

L15000:
    if (b_1.arg3 > a_1.nfreet) {
	goto L25026;
    }
/*                                      ! THE A-LIST MUST BE A LIST */
    iprev = jaan_1.tops;
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.sform;
    jaan_1.jill[jaan_1.tops - 1] = b_1.arg3;
L15001:
    if (b_1.arg3 <= a_1.natom || b_1.arg3 > a_1.nfreet) {
	goto L15002;
    }
/*                                      ! END OF A-LIST, OR A DOTTED TAIL */
    b_1.temp1 = carcdr_1.car[b_1.arg3 - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L15002;
    }
    if (TOPS_FULL()) {
	jaan_1.tops = iprev;
	goto L25095;
    }
    ++jaan_1.tops;
    b_1.arg3 = carcdr_1.cdr[b_1.arg3 - 1];
    jaan_1.jack[jaan_1.tops - 1] = carcdr_1.car[b_1.temp1 - 1];
    jaan_1.jill[jaan_1.tops - 1] = carcdr_1.cdr[b_1.temp1 - 1];
    goto L15001;
L15002:
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = 0;
    jaan_1.jill[jaan_1.tops - 1] = iprev;
/*                                      N3: ENV SAVED AS A SMALL INTEGER */
    i__1 = jaan_1.env + a_1.numadd;
    apush_(&i__1);
    jaan_1.env = jaan_1.tops;
    fpush_(&c__18);
    goto L1500;

/* --R18    RETURN FROM APPLY */

L15010:
    i__1 = jaan_1.env + a_1.numadd;
    apop_(&i__1);
    jaan_1.env = i__1 - a_1.numadd;
    jaan_1.tops = jaan_1.jill[jaan_1.tops - 1];
    goto L998;
/*  APPLYSTK */
L15012:
    iprev = jaan_1.tops;
/*   E7: as at L12160 -- validate before handing the value to GETNUM.  */
    if (b_1.arg3 <= a_1.nfreet) {
	goto L25036;
    }
    b_1.temp1 = getnum_(&b_1.arg3);
    if (b_1.temp1 < 0 || b_1.temp1 > jaan_1.tops || (b_1.temp1 != 0 && jaan_1.jack[
	    b_1.temp1 - 1] > 0)) {
	goto L25036;
    }
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = -b_1.temp1;
    jaan_1.jill[jaan_1.tops - 1] = iprev;
/*                                      N3: ENV SAVED AS A SMALL INTEGER */
    i__1 = jaan_1.env + a_1.numadd;
    apush_(&i__1);
    jaan_1.env = jaan_1.tops;
    fpush_(&c__1);
    goto L1500;
/* R-1 */
L15013:
    jaan_1.tops = jaan_1.jill[jaan_1.tops - 1];
    i__1 = jaan_1.env + a_1.numadd;
    apop_(&i__1);
    jaan_1.env = i__1 - a_1.numadd;
    goto L998;

/* ARRAY */

L15015:
    b_1.i1cons = b_1.arg;
    for (ireg = 1; ireg <= 3 || ireg == 1; ++ireg) {
	b_1.arg = args[ireg - 1];
/*   P18: AN OMITTED INTEGER OR REAL PART IS EMPTY -- (ARRAY 5) IS A         */
/*   FIVE-POINTER ARRAY, NOT "ILLEGAL ARGUMENT - NIL".                       */
	if (ireg > 1 && b_1.arg == b_1.nil) {
	    args[ireg + 4] = 0;
	    continue;
	}
	if (b_1.arg <= a_1.nfreet) {
	    goto L25030;
	}
	args[ireg + 4] = getnum_(&b_1.arg);
/*                                      ! NO PART CAN EXCEED THE WHOLE PNAME */
/*                                      ! AREA.  BOUNDING EACH DIMENSION HERE */
/*                                      ! IS WHAT KEEPS THE SUBTRACTION AND */
/*                                      ! THE BYTE-SIZE EXPRESSION BELOW FROM */
/*                                      ! OVERFLOWING AND WRAPPING PAST THEIR */
/*                                      ! OWN SANITY CHECKS. */
	if (args[ireg + 4] < 0 || args[ireg + 4] > a_1.npname) {
	    goto L25030;
	}
/* L15016: */
    }
    b_1.temp1 = b_1.temp1 - b_1.temp2 - b_1.temp3;
    if (b_1.temp1 >= 0) {
	goto L15017;
    }
    b_1.arg = b_1.i1cons;
    goto L25030;
L15017:
/*   N1: TEMP1-TEMP3 NOW HOLD RAW PART SIZES, AND TEMP1-TEMP3 ARE GC ROOTS   */
/*   (ARGS(6..8)).  MATOM BELOW CAN COLLECT, AND GARB'S STEP 6 RELOCATES A   */
/*   ROOT BY ITS NUMERIC RANGE ALONE: A SIZE IN THE ATOM RANGE WENT THROUGH  */
/*   HTAB AND ONE IN THE CELL RANGE THROUGH THE FORWARDING CDR, SO 3500 CAME */
/*   BACK AS 89102 AND ARRUTL WROTE THAT MANY NILS PAST THE END OF PNAME.    */
/*   KEEP THE SIZES IN C LOCALS, WHICH THE COLLECTOR NEVER SEES.            */
    adim[0] = b_1.temp1;
    adim[1] = b_1.temp2;
    adim[2] = b_1.temp3;
    i__1 = -((adim[0] + 3) * a_1.jbytes + (adim[1] + 1) * a_1.ibytes + (
	    adim[2] + 1) * a_1.bytes - 3);
    *ires = matom_(&i__1);
    if (*ires == b_1.nil) {
	goto L998;
    }
/* *SETC*      CALL SETCAR(IRES, ARRAY) */
    carcdr_1.car[*ires - 1] = b_1.array;
    a_1.jbp = b_1.pnp[*ires - 1];
    for (ireg = 1; ireg <= 3 || ireg == 1; ++ireg) {
/* L15019: */
	arrutl_(ires, &c__4, &ireg, &c__0, &adim[ireg - 1]);
    }
    goto L998;

/* PRIN0 */

L15020:
    b_1.temp1 = b_1.dreg[4];
    b_1.temp2 = b_1.dreg[1];
    b_1.temp3 = b_1.dreg[6];
    b_1.dreg[4] = b_1.arg2;
    b_1.dreg[1] = b_1.nil;
    b_1.dreg[6] = b_1.nil;
    if (b_1.arg3 == b_1.nil) {
	goto L15030;
    }
    b_1.dreg[1] = b_1.t;
    if (b_1.arg3 > a_1.nfreet) {
	b_1.dreg[6] = b_1.t;
    }
L15030:
    prin1_(&b_1.arg);
    b_1.dreg[4] = b_1.temp1;
    b_1.dreg[1] = b_1.temp2;
    b_1.dreg[6] = b_1.temp3;
/*                                      ! M2: WITH SYSFLAG 6 OFF, PRIN1 GIVES */
/*                                      ! UP RATHER THAN WRITE ... OR --- (OR  */
/*                                      ! #NNN FOR AN ARRAY, M9) INTO OUTPUT  */
/*                                      ! THAT IS MEANT TO BE READ BACK.  IT  */
/*                                      ! LEAVES ERRTYP 9 AND SAYS WHY IN     */
/*                                      ! F4_PRFAIL; REPORT IT HERE, THE WAY  */
/*                                      ! 15150 SURFACES SUBPR'S INTERRUPT,   */
/*                                      ! WITH AN ARG THAT NAMES THE LIMIT    */
/*                                      ! AND THE FIGURE THAT WAS IN FORCE -- */
/*                                      ! (PRINTLEVEL 288) IS THE A-STACK     */
/*                                      ! CLAMP AT -S1500, WHICH PRINTLEVEL   */
/*                                      ! ITSELF CANNOT RAISE.  THE ARG IS    */
/*                                      ! DELIBERATELY SMALL: SYSERROR PRINTS */
/*                                      ! IT, AND THE STRUCTURE THAT FAILED   */
/*                                      ! WOULD FAIL AGAIN.  EVERY INTERMEDIATE*/
/*                                      ! SITS IN A REGISTER, SO A COLLECTION */
/*                                      ! INSIDE CONS CANNOT LOSE IT.         */
/*                                      ! N7: 4 = A CYCLE, 5 = THE NODE      */
/*                                      ! BUDGET, (NODES N)                  */
    if (f4_prfail != 0) {
	if (f4_prfail == 3) {
	    b_1.arg = f4_prfval;
	} else if (f4_prfail == 4) {
	    b_1.arg = cname_("CIRCULAR");
	} else {
	    b_1.arg = cname_(f4_prfail == 1 ? "PRINTLEVEL" :
			     f4_prfail == 2 ? "PRINTLENGTH" : "NODES");
	    b_1.arg2 = mknum_(&f4_prfval);
	    b_1.arg2 = cons_(&b_1.arg2, &b_1.nil);
	    b_1.arg = cons_(&b_1.arg, &b_1.arg2);
	}
	f4_prfail = 0;
	goto L2400;
    }
    goto L998;

/* MAPC = 12220 */

/* MAPCAR = 12290 */


/* PUT */

L15040:
    b_1.temp1 = b_1.arg;
    if (b_1.temp1 == b_1.nil || b_1.temp1 > a_1.nfreet) {
	goto L25030;
    }
    s__1 = carcdr_1.car[b_1.temp1 - 1];
    if (s__1 <= b_1.substr && s__1 >= b_1.array) {
	goto L25030;
    }
L15050:
/*                                      ! K4: A PROPERTY LIST IS AS EASY TO */
/*                                      ! MAKE CIRCULAR AS ANY OTHER LIST -- */
/*                                      ! RPLACD ON A LITERAL ATOM IS THE    */
/*                                      ! PLIST SETTER.  SEE THE NOTE AT 11256 */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L2400;
    }
    i__ = carcdr_1.cdr[b_1.temp1 - 1];
    if (! (i__ <= a_1.natom || i__ > a_1.nfreet)) {
	goto L15060;
    }
/* *SETC*      CALL SETCDR(TEMP1, CONS(ARG2,CONS(ARG3,NIL))) */
    i__1 = cons_(&b_1.arg3, &b_1.nil);
    carcdr_1.cdr[b_1.temp1 - 1] = cons_(&b_1.arg2, &i__1);
    goto L15070;
L15060:
    b_1.temp1 = i__;
    i__ = carcdr_1.cdr[b_1.temp1 - 1];
/*   E2: I is the value cell of this property.  In a malformed plist -- */
/*   (BAR . 5) say -- it is a number, and the SETCAR below would then    */
/*   store a caller-chosen value at a caller-chosen offset from CAR.     */
    if (i__ <= a_1.natom || i__ > a_1.nfreet) {
	goto L25030;
    }
    if (carcdr_1.car[b_1.temp1 - 1] != b_1.arg2) {
	goto L15080;
    }
/* *SETC*      CALL SETCAR(I, ARG3) */
    carcdr_1.car[i__ - 1] = b_1.arg3;
L15070:
    *ires = b_1.arg3;
    goto L998;
L15080:
    b_1.temp1 = i__;
    goto L15050;

/* RPLSTRING */

L15130:
    b_1.temp1 = b_1.arg;
    if (1 != getpn_(&b_1.arg, &main, &jb, &ipl)) {
	goto L25030;
    }
    b_1.arg = b_1.arg2;
    if (b_1.arg <= a_1.nfreet) {
	goto L25030;
    }
    i__ = getnum_(&b_1.arg);
    if (i__ <= 0) {
	goto L25030;
    }
/*   N44: TEST THE START AGAINST THE LENGTH BEFORE MOVING JB.  A FLOAT     */
/*   START LIKE 3.0E9 COMES BACK FROM GETNUM AS 2**31-1, AND JB + I - 1    */
/*   OVERFLOWED (UNDEFINED BEHAVIOUR) BEFORE IPL <= 0 SENT IT HOME.        */
    if (i__ - 1 >= ipl) {
	goto L3080;
    }
    jb += i__ - 1;
    ipl -= i__ - 1;
    b_1.arg = b_1.arg3;
    if (1 != getpn_(&b_1.arg, &main, &jb2, &ipl2)) {
	goto L25030;
    }
/*                                      NEVER RPL OUTSIDE GOAL STRING */
    if (ipl > ipl2) {
	ipl = ipl2;
    }
    if (ipl == 0) {
	goto L3080;
    }
    imax = jb2 + ipl - 1;
    i__1 = jb2;
    i__2 = imax;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	getch_(b_1.pname, &ich, &i__);
	putch_(b_1.pname, &ich, &jb);
/* L15140: */
	++jb;
    }
    goto L3080;

/* SETA */

L15142:
    jndex = (a_1.numbp - 1) * a_1.bytes / a_1.jbytes;
    jpname[jndex - 1] = b_1.arg3;
    ireg = 1;
    goto L15148;

/* SETI */

L15144:
    if (b_1.arg3 <= a_1.nfreet) {
	goto L25026;
    }
/*   N45: AN INTEGER SLOT CANNOT HOLD A FLOAT BEYOND THE INTEGER RANGE;     */
/*   GETNUM WOULD STORE 2**31-1 IN ITS PLACE WITHOUT A WORD.                */
    if (b_1.arg3 <= a_1.bignum) {
	r__ = gtreal_(&b_1.arg3, &i__);
	if (abs(r__) >= a_1.bigmax) {
	    goto L25026;
	}
    }
    jndex = (a_1.numbp - 1) * a_1.bytes / a_1.ibytes;
    ipname[jndex - 1] = getnum_(&b_1.arg3);
    ireg = 2;
    goto L15148;

/* SETR */

L15146:
    if (b_1.arg3 <= a_1.nfreet) {
	goto L25026;
    }
    jndex = a_1.numbp - 1;
/*   F4: an array's real part is a REAL slot, so narrowing is unavoidable    */
/*   here -- but it should be one correctly-rounded conversion of the        */
/*   integer, not a rounding of an already-rounded value, and a float zero   */
/*   argument must not be mistaken for an integer.                           */
    dr = gtreal_(&b_1.arg3, &i__);
    if (b_1.arg3 > a_1.bignum) {
	dr = (doublereal) i__;
    }
    b_1.pname[jndex - 1] = (real) dr;
    ireg = 3;
L15148:
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25025;
    }
    i__2 = getnum_(&b_1.arg2);
    arrutl_(&b_1.arg, &c__2, &ireg, &i__2, &jndex);
    if (b_1.ibreak) {
	goto L2400;
    }
    *ires = b_1.arg3;
    goto L998;

/* SUBPAIR (OLD NEW S) */

L15150:
    *ires = subpr_(&b_1.arg, &b_1.arg2, &b_1.arg3);
/*                                      ! I4: SUBPR RESTORES BOTH STACKS AND */
/*                                      ! RAISES ERRTYP 26 WHEN ITS MEMB WALK */
/*                                      ! IS INTERRUPTED.  THE A-STACK        */
/*                                      ! OVERFLOW EXIT USES THE F-STACK       */
/*                                      ! MARKER AND STILL GOES THROUGH        */
/*                                      ! 998/999; SO DOES CONS'S "SPACE       */
/*                                      ! ALMOST EXHAUSTED" WARNING.           */
    if (b_1.ibreak && b_1.errtyp == 26) {
	goto L2400;
    }
    goto L998;

/* SUBSTRING */

L15160:
    if (1 != getpn_(&b_1.arg, &main, &jb, &ipl)) {
	goto L25030;
    }
/*                                      LOOK AT 2ND ARG */
    b_1.temp1 = b_1.arg;
    b_1.arg = b_1.arg2;
    if (b_1.arg2 <= a_1.nfreet) {
	goto L25030;
    }
/*   N10: THE INDICES ARE KEPT IN C LOCALS, NOT IN ARG2/ARG3.  THOSE ARE GC */
/*   ROOTS, AND GARB'S STEP 6 RELOCATES A ROOT BY NUMERIC RANGE: THE MATOM  */
/*   BELOW CAN COLLECT, AND AN INDEX OF 3501 CAME BACK AS SOMETHING ELSE --  */
/*   "BAD SUBSTRING" TODAY, A WILD READ OF PNAME IN THE SHIPPED BUILD.       */
    sbeg = getnum_(&b_1.arg2);
/*                                      ! M8: A NEGATIVE INDEX COUNTS BACK   */
/*                                      ! FROM THE END, FOR BOTH ARGUMENTS.  */
/*                                      ! 0 USED TO DO SO FOR THE START ONLY, */
/*                                      ! WHICH MADE (SUBSTRING S 0 6) THE    */
/*                                      ! EMPTY STRING WHILE (SUBSTRING S 1 0)*/
/*                                      ! WAS THE SAME AND (SUBSTRING S 2 0)  */
/*                                      ! WAS NIL.  0 IS NOT A POSITION IN A  */
/*                                      ! 1-BASED STRING: REFUSE IT, AS THE   */
/*                                      ! END ARGUMENT ALREADY DID.           */
    if (sbeg < 0) {
	sbeg = ipl + 1 + sbeg;
    }
    if (sbeg < 1 || sbeg > ipl + 1) {
	goto L3090;
    }
/*                                      LOOK AT 3RD ARG */
    b_1.arg = b_1.arg3;
    if (b_1.arg3 == b_1.nil) {
	b_1.arg3 = mknum_(&ipl);
    }
    if (b_1.arg3 <= a_1.nfreet) {
	goto L25030;
    }
    send = getnum_(&b_1.arg3);
    if (send < 0) {
	send = ipl + 1 + send;
    }
    if (send < sbeg - 1 || send > ipl) {
	goto L3090;
    }
/*                                      MAKE THE SUBSTRING */
    *ires = matom_(&c__0);
    i__ = getpn_(&b_1.temp1, &main, &jb, &ipl);
    if (*ires == b_1.nil) {
	goto L998;
    }
/* *SETC*      CALL SETCAR(IRES, SUBSTR) */
    carcdr_1.car[*ires - 1] = b_1.substr;
/* *SETC*      CALL SETCDR(IRES, CONS (MAIN, CONS */
    i__3 = sbeg + jb - b_1.pnp[main - 1];
    i__1 = mknum_(&i__3);
    i__5 = send + 1 - sbeg;
    i__4 = mknum_(&i__5);
    i__2 = cons_(&i__1, &i__4);
    carcdr_1.cdr[*ires - 1] = cons_(&main, &i__2);
/* *SETC*     *) */

    goto L998;


/* SYSERROR */

L15190:
    i__2 = b_1.arg - a_1.numadd;
    mess_(&i__2);
    iprint_(&b_1.arg2);
    iprint_(&b_1.arg3);
    goto L1;
/* ----------------------------------------------------------------------- */
/*               SUBR N */
/* ----------------------------------------------------------------------- */

/* CONCAT */

L16000:
    b_1.iflg2 = b_1.t;
    goto L16010;
/*      (FROM LIST)                     ARG NOW = ARGLIST */
L16005:
/*                                      P2: SEE CCPRINT.  IFLG2 WAS ONLY    */
/*                                      THE "COME HERE AFTER LIST" FLAG     */
    b_1.iflg2 = b_1.nil;
    if (ccprint_(&b_1.arg, &b_1.nil) == b_1.nil) {
	*ires = b_1.nil;
	goto L998;
    }
    *ires = b_1.temp1;
    goto L12440;

/* LIST */

L16010:
    *ires = b_1.nil;
    if (iargs == 0) {
	goto L3300;
    }
    max__ = index + iargs - 1;
    i__2 = index;
    i__1 = max__;
    for (kalle = i__2; kalle <= i__1 || kalle == i__2; ++kalle) {
	i__ = max__ - kalle + index;
	b_1.temp1 = jaan_1.jill[i__ - 1];
/* L16020: */
	*ires = cons_(&b_1.temp1, ires);
    }
    goto L3300;

/* PLUS */

L16040:
    *n = 0;
    dr = 0.;
    irflag = b_1.nil;
    if (iargs == 0) {
	goto L3105;
    }
    max__ = index + iargs - 1;
    i__1 = index;
    i__2 = max__;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	ist = jaan_1.jill[i__ - 1];
	if (ist <= a_1.nfreet) {
	    goto L25040;
	}
/*   F4: see L12100.  The running total used to live in R -- a 24-bit        */
/*   mantissa -- so a long sum rounded at every step instead of once at the  */
/*   end, and a float zero argument was mistaken for an integer.             */
	ds = gtreal_(&ist, &j);
	if (ist <= a_1.bignum || irflag != b_1.nil) {
	    goto L16044;
	}
	if ((j > 0 && *n > a_1.maxbig - j) || (j < 0 && *n < -a_1.maxbig - j)) {
	    goto L16044;
	}
/*                                      ! WOULD OVERFLOW -- GO FLOATING */
	*n += j;
	goto L16060;
L16044:
	if (irflag != b_1.nil) {
	    goto L16046;
	}
	irflag = b_1.t;
	dr = (doublereal) (*n);
L16046:
	if (ist > a_1.bignum) {
	    ds = (doublereal) j;
	}
	dr += ds;
L16060:
	;
    }
    if (irflag != b_1.nil) {
	r__ = (real) dr;
    }
    goto L3105;

/* SYSFLAG */

L16070:
    *ires = b_1.nil;
    if (iargs == 0) {
	goto L3300;
    }
    *n = jaan_1.jill[index - 1] - a_1.numadd;
    max__ = iargs + index - 1;
    if (*n < 1 || *n > 7) {
	goto L25040;
    }
    *ires = b_1.dreg[*n - 1];
    if (iargs == 1) {
	goto L3300;
    }
    b_1.temp1 = jaan_1.jill[index];
/*   N45: A FLAG IS NIL OR T.  THE TEST WAS TEMP1 > T, WHICH LET THROUGH    */
/*   EVERY ATOM BEFORE T IN SYSATOMS -- (SYSFLAG 6 'READ) WAS ACCEPTED --   */
/*   AND THE C TESTS THE FLAGS TWO WAYS (DREG(4) == T FOR UPSHIFT, != NIL    */
/*   OR == NIL FOR THE REST), SO SUCH A VALUE WAS ON FOR SOME AND OFF FOR    */
/*   OTHERS.  WITH ONLY NIL AND T STORABLE THE TWO TESTS AGREE.              */
    if (b_1.temp1 != b_1.nil && b_1.temp1 != b_1.t) {
	goto L25040;
    }
    b_1.dreg[*n - 1] = b_1.temp1;
    goto L3300;

/* TIMES */

L16080:
    *n = 1;
    dr = 1.;
    irflag = b_1.nil;
    if (iargs == 0) {
	goto L3105;
    }
    max__ = iargs + index - 1;
    i__2 = index;
    i__1 = max__;
    for (i__ = i__2; i__ <= i__1 || i__ == i__2; ++i__) {
	ist = jaan_1.jill[i__ - 1];
	if (ist <= a_1.nfreet) {
	    goto L25040;
	}
/*   F4: see L12100 and L16040. */
	ds = gtreal_(&ist, &j);
	if (ist <= a_1.bignum || irflag != b_1.nil) {
	    goto L16084;
	}
	if (j != 0) {
	    ii = a_1.maxbig / (j > 0 ? j : -j);
	    if (*n > ii || *n < -ii) {
		goto L16084;
	    }
	}
/*                                      ! WOULD OVERFLOW -- GO FLOATING */
	*n *= j;
	goto L16090;
L16084:
	if (irflag != b_1.nil) {
	    goto L16086;
	}
	irflag = b_1.t;
	dr = (doublereal) (*n);
L16086:
	if (ist > a_1.bignum) {
	    ds = (doublereal) j;
	}
	dr *= ds;
L16090:
	;
    }
    if (irflag != b_1.nil) {
	r__ = (real) dr;
    }
    goto L3105;
/* ----------------------------------------------------------------------- */
/*             FSUBR */
/*             THIS IS A SEPARATE ENTRYPOINT ACCESSED DIRECTLY FROM EVAL */
/*               L = FSUBR, ARG2 = ARGUMENT LIST. */
/* ----------------------------------------------------------------------- */
L18000:
    ll = l - b_1.subr;
    b_1.form = b_1.arg;
    b_1.arg = b_1.arg2;
/* L18003: */
    switch (ll) {
	case 1:  goto L18070;
	case 2:  goto L18135;
	case 3:  goto L2100;
	case 4:  goto L18010;
	case 5:  goto L18030;
	case 6:  goto L18020;
	case 7:  goto L18140;
	case 8:  goto L20060;
	case 9:  goto L2600;
	case 10:  goto L18040;
	case 11:  goto L18200;
	case 12:  goto L18050;
    }
/*         AND  BINDENV COND  FUNCTION GO   GO*   OR PROG PROGN */
/*        QUOTE SELECTQ SETQ */

/* COND = GOTO 2100 */

/* FUNCTION */

L18010:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    icar = carcdr_1.car[b_1.arg - 1];
    icdr = carcdr_1.cdr[b_1.arg - 1];
    if (! (icdr <= a_1.natom || icdr > a_1.nfreet)) {
	goto L18011;
    }
    *ires = icar;
    goto L999;
/*                                    ! THE FUNCTION */
L18011:
    apush_(&icar);
    icdr = carcdr_1.car[icdr - 1];
/*                                    ! THE LIST */
    if (icdr <= a_1.natom || icdr > a_1.nfreet) {
	icdr = b_1.nil;
    }
/*      ICDR=CAR(ICDR)   THIS LINE REMOVED   20 October 1984 */
    apush_(&icdr);
    b_1.arg = icdr;
    fpush_(&c__27);
    goto L2000;
/* R--27 */

L18012:
    apop_(&icdr);
    apop_(&icar);
    if (icdr == b_1.nil) {
	goto L18017;
    }
    b_1.temp1 = cons_(&b_1.nil, &b_1.nil);
    b_1.temp2 = b_1.temp1;
L18013:
    if (*ires <= a_1.natom || *ires > a_1.nfreet) {
	goto L18015;
    }
    if41 = carcdr_1.car[icdr - 1];
    if42 = carcdr_1.car[*ires - 1];
/* *SETC*      CALL SETCDR(TEMP1,CONS(CONS(IF41,IF42),NIL)) */
    i__1 = cons_(&if41, &if42);
    carcdr_1.cdr[b_1.temp1 - 1] = cons_(&i__1, &b_1.nil);
    b_1.temp1 = carcdr_1.cdr[b_1.temp1 - 1];
    icdr = carcdr_1.cdr[icdr - 1];
    *ires = carcdr_1.cdr[*ires - 1];
    goto L18013;
L18015:
    b_1.temp2 = carcdr_1.cdr[b_1.temp2 - 1];
    i__2 = cons_(&b_1.temp2, &b_1.nil);
    i__1 = cons_(&icar, &i__2);
    *ires = cons_(&b_1.funarg, &i__1);
    goto L999;
L18017:
/*   G5: an explicitly empty variable list used to build the two-element block */
/*   (FUNARG f), and every consumer wants three -- L1818 answers "Faulty       */
/*   funarg block" for it.  Emit (FUNARG f NIL), the same shape the non-empty  */
/*   case builds; L1821 skips a NIL a-list and L1830's write-back loop ends    */
/*   immediately, so it applies exactly like the plain function.               */
    i__2 = cons_(&b_1.nil, &b_1.nil);
    i__1 = cons_(&icar, &i__2);
    *ires = cons_(&b_1.funarg, &i__1);
    goto L999;

/* GO* */

L18020:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    iret = 2;
    b_1.arg = carcdr_1.car[b_1.arg - 1];
    goto L20000;

/* GO */

L18030:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    b_1.arg = carcdr_1.car[b_1.arg - 1];
    iret = 1;
    goto L20000;

/* QUOTE */

L18040:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    *ires = carcdr_1.car[b_1.arg - 1];
    goto L999;

/* SETQ */

L18050:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    icar = carcdr_1.car[b_1.arg - 1];
    apush2_(&l, &icar);
    icdr = carcdr_1.cdr[b_1.arg - 1];
    if (icdr <= a_1.natom || icdr > a_1.nfreet) {
	icdr = b_1.nil;
    }
    b_1.arg = carcdr_1.car[icdr - 1];
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 10;
/*                                          ! CALL FPUSH(10) */
    goto L1600;

/* --R10        RETURN FROM EVAL */

L18060:
    b_1.arg2 = *ires;
    apop2_(&b_1.arg, &l);
    ++jaan_1.tops;
    jaan_1.jill[jaan_1.tops - 1] = jaan_1.tops - 1;
    goto L12660;
/*             TO SET */

/* AND */

L18069:
    b_1.arg = b_1.t;
    goto L999;
L18070:
    if (b_1.arg == b_1.nil) {
	goto L18069;
    }
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    apush_(&b_1.arg);
    k = b_1.arg;
L18090:
    b_1.arg = carcdr_1.car[k - 1];
    fpush_(&c__12);
    goto L1600;

/* --R12        RETURN FROM EVAL */

L18100:
    if (*ires <= b_1.nil) {
	goto L18120;
    }
    k = b_1.stack[b_1.jp - 1];
    k = carcdr_1.cdr[k - 1];
    if (! (k <= a_1.natom || k > a_1.nfreet)) {
	goto L18130;
    }
L18120:
    ++b_1.jp;
    goto L999;
L18130:
    b_1.stack[b_1.jp - 1] = k;
    goto L18090;

/* BINDENV */
L18135:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L18139;
    }
    b_1.arg = carcdr_1.car[b_1.arg - 1];
    local = jaan_1.env;
    if (local <= 0) {
	goto L18139;
    }
    goto L18137;
L18136:
    local = -jaan_1.jack[local - 1];
    if (local <= 0) {
	goto L18139;
    }
L18137:
    locale = jaan_1.jill[local - 1] + 2;
    k = local;
L18138:
    --k;
    if (k < locale) {
	goto L18136;
    }
    if (jaan_1.jack[k - 1] != b_1.arg) {
	goto L18138;
    }
    b_1.temp1 = -jaan_1.jack[local - 1];
    *ires = mknum_(&b_1.temp1);
    goto L999;
L18139:
    *ires = a_1.numadd;
    goto L999;


/* OR */

L18140:
/*   N25: (OR) WAS "ILLEGAL ARGUMENT (FSUBR)" -- AND SPECIAL-CASES AN EMPTY  */
/*   ARGUMENT LIST (L18070) BUT OR DID NOT.  THE EMPTY OR IS NIL, AND ARG    */
/*   (= IRES) ALREADY HOLDS NIL, SO JUST RETURN IT.  GENERATED CODE BUILDS  */
/*   (CONS 'OR CLAUSES) WITH NO CLAUSES.                                     */
    if (b_1.arg == b_1.nil) {
	goto L999;
    }
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    apush_(&b_1.arg);
    k = b_1.arg;
L18160:
    b_1.arg = carcdr_1.car[k - 1];
    fpush_(&c__13);
    goto L1600;

/* --R13        RETURN FROM EVAL */

L18170:
    if (*ires > b_1.nil) {
	goto L18120;
    }
    icdr = b_1.stack[b_1.jp - 1];
    k = carcdr_1.cdr[icdr - 1];
    if (k <= a_1.natom || k > a_1.nfreet) {
	goto L18120;
    }
    b_1.stack[b_1.jp - 1] = k;
    goto L18160;

/* SELECTQ */

L18200:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    b_1.arg = carcdr_1.car[b_1.arg - 1];
    apush_(&b_1.form);
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 15;
    goto L1600;

/* --R15        RETURN FROM EVAL */

L18210:
    apop_(&b_1.form);
    b_1.arg2 = carcdr_1.cdr[b_1.form - 1];
L18220:
    b_1.arg2 = carcdr_1.cdr[b_1.arg2 - 1];
/*   E10: D4 guarded the FSUBR entry at L18200, which covers (SELECTQ . 5), */
/*   but this interior walk runs after the key has been evaluated and kept  */
/*   none of it.  A dotted tail anywhere in the clause list reaches here.   */
    if (b_1.arg2 <= a_1.natom || b_1.arg2 > a_1.nfreet) {
	goto L25080;
    }
    if (carcdr_1.cdr[b_1.arg2 - 1] == b_1.nil) {
	goto L18280;
    }
/*             TEST IF ARG EQ OR MEMB CAAR (ARG2) */
/*             EQ-TEST */
    icar = carcdr_1.car[b_1.arg2 - 1];
    if (icar <= a_1.natom || icar > a_1.nfreet) {
	goto L25080;
    }
    icar = carcdr_1.car[icar - 1];
    if (b_1.arg == icar) {
	goto L18270;
    }
L18240:
    if (icar <= a_1.natom || icar > a_1.nfreet) {
	goto L18220;
    }
/*             MEMB-TEST */
    if (b_1.arg == carcdr_1.car[icar - 1]) {
	goto L18270;
    }
    icar = carcdr_1.cdr[icar - 1];
    goto L18240;
/*             SUCCESS. SET-UP ARG AND JUMP TO EVLAST */
L18270:
    icar = carcdr_1.car[b_1.arg2 - 1];
    b_1.arg = carcdr_1.cdr[icar - 1];
    goto L2600;
/*             FAILURE. SET-UP ARG AND JUMP TO EVAL */
L18280:
    b_1.arg = carcdr_1.car[b_1.arg2 - 1];
    goto L1600;
/* ----------------------------------------------------------------------- */
/*             PROG FEATURES */

/* PROGN = 2600 (EVLAST) */

/* GO */

L20000:
    i__ = b_1.ipp;
    j = b_1.jpp;
L20010:
    if (i__ <= 0) {
	goto L20050;
    }
    k = b_1.stack[j - 2];
L20020:
    if (k <= a_1.natom || k > a_1.nfreet) {
	goto L20040;
    }
    if (b_1.arg == carcdr_1.car[k - 1]) {
	goto L20030;
    }
    k = carcdr_1.cdr[k - 1];
    goto L20020;
/*               LABEL FOUND. RESET TO PROG STATUS AND */
/*               CONTINUE PROG LOOP. */
L20030:
    b_1.ipp = i__;
    b_1.jpp = j;
    b_1.ip = b_1.ipp + 3;
    b_1.jp = b_1.jpp - 2;
    jaan_1.tops = b_1.stack[b_1.ip - 1];
    jaan_1.env = jaan_1.tops;
    b_1.arg = carcdr_1.cdr[k - 1];
    b_1.stack[b_1.jp - 1] = b_1.arg;
    goto L20110;
/*               LABEL NOT FOUND */
L20040:
    j = b_1.stack[i__ + 1];
    i__ = b_1.stack[i__];
    goto L20010;
/*     PROG LABEL NOT FOUND, TEST IF GO OR GO* */
L20050:
    if (iret == 2) {
	goto L999;
    }
/*              GO*, NORMAL RETURN */
    b_1.errtyp = 5;
    goto L2400;
/*              GO, CALL SYSERROR */

/* PROG */

/*             PROLOGUE OF PROG */
L20060:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L25080;
    }
/*                                          ! FSUBR ARGLIST MUST BE A LIST */
    iprev = jaan_1.tops;
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.sform;
    jaan_1.jill[jaan_1.tops - 1] = b_1.form;
    icar = carcdr_1.car[b_1.arg - 1];
/*                                     ! THATS VARLIST */
    b_1.jp += -2;
/*                                     ! MAKE PLACE FOR 2 ITEMS ON STACK */
    b_1.stack[b_1.jp] = carcdr_1.cdr[b_1.arg - 1];
/*                                     ! THE PROGBODY */
/*   P18: THE OTHER SLOT IS FILLED AT 20100, AFTER THE VARIABLES' INITIAL    */
/*   VALUES HAVE BEEN EVALUATED.  UNTIL THEN IT HELD WHATEVER WAS LEFT THERE */
/*   AND A COLLECTION DURING THOSE EVALUATIONS MARKED AND RELOCATED IT AS A  */
/*   ROOT.                                                                   */
    b_1.stack[b_1.jp - 1] = b_1.nil;

/*        SPREAD ARGS ON STACK */
/*        ==================== */

L20070:
    if (icar <= a_1.natom || icar > a_1.nfreet) {
	goto L20093;
    }
/*                                     ! READY */
    b_1.temp1 = carcdr_1.car[icar - 1];
    if (b_1.temp1 <= a_1.natom || b_1.temp1 > a_1.nfreet) {
	goto L20090;
    }
/*                                     ! SET VAR TO NIL */
    if (TOPS_FULL()) {
	goto L20092;
    }
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = carcdr_1.car[b_1.temp1 - 1];
    b_1.temp2 = carcdr_1.cdr[b_1.temp1 - 1];
/*   E9: (PROG ((X 1)) ...) and (PROG (X) ...) were both handled; the shape */
/*   a typo produces, (PROG ((X . 5)) ...), was a wild read.  Bind such a   */
/*   variable to NIL, as the plain (X) form does.                           */
    if (b_1.temp2 <= a_1.natom || b_1.temp2 > a_1.nfreet) {
	jaan_1.jill[jaan_1.tops - 1] = b_1.nil;
    } else {
	jaan_1.jill[jaan_1.tops - 1] = carcdr_1.car[b_1.temp2 - 1];
    }
    goto L20091;
L20090:
    if (TOPS_FULL()) {
	goto L20092;
    }
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = b_1.temp1;
    jaan_1.jill[jaan_1.tops - 1] = b_1.nil;
L20091:
    icar = carcdr_1.cdr[icar - 1];
    goto L20070;
/*        PARAMETER STACK FULL WHILE SPREADING THE PROG VARIABLES */
L20092:
    jaan_1.tops = iprev;
    b_1.jp += 2;
    goto L25095;
/*        READY FIX BLOCK */
L20093:
    ++jaan_1.tops;
    jaan_1.jack[jaan_1.tops - 1] = -iprev;
    jaan_1.jill[jaan_1.tops - 1] = iprev + 1;


/*      EVAL PROGVARS */
/*      ============= */

L20094:
    ++jaan_1.jill[jaan_1.tops - 1];
    if (jaan_1.jill[jaan_1.tops - 1] == jaan_1.tops) {
	goto L20099;
    }
/*                                            ! READY */
    b_1.arg = jaan_1.jill[jaan_1.jill[jaan_1.tops - 1] - 1];
    fpush_(&c__23);
    goto L1600;
/* R--23 */
L20095:
    if41 = jaan_1.jill[jaan_1.tops - 1];
    jaan_1.jill[if41 - 1] = *ires;
    goto L20094;
L20099:
    jaan_1.jill[jaan_1.tops - 1] = -jaan_1.jack[jaan_1.tops - 1];
    jaan_1.jack[jaan_1.tops - 1] = -jaan_1.env;
    jaan_1.env = jaan_1.tops;

/*               ENTER PROG. NEW STACK POSITIONS ARE */
/*               CURRENT BODY, BODY, TOPS */
/*               JP            JP+1  JP+2 */

/* L20100: */
    b_1.arg = b_1.stack[b_1.jp];
    b_1.stack[b_1.jp - 1] = b_1.arg;
    b_1.stack[b_1.ip + 2] = jaan_1.tops;
    b_1.stack[b_1.ip + 1] = b_1.jpp;
    b_1.stack[b_1.ip] = b_1.ipp;
    b_1.ip += 3;
    b_1.ipp = b_1.ip - 3;
    b_1.jpp = b_1.jp + 2;
/*               START PROG LOOP */
L20110:
    if (b_1.arg <= a_1.natom || b_1.arg > a_1.nfreet) {
	goto L20150;
    }
    b_1.arg = carcdr_1.car[b_1.arg - 1];
    if (b_1.arg <= a_1.natom) {
	goto L20130;
    }
/*                                           ! A LABEL */
/*             FPUSH(11) */
    ++b_1.ip;
    b_1.stack[b_1.ip - 1] = 11;
    goto L1600;

/* --R11        RETURN FROM EVAL */

L20130:
    icdr = b_1.stack[b_1.jp - 1];
    b_1.arg = carcdr_1.cdr[icdr - 1];
    b_1.stack[b_1.jp - 1] = b_1.arg;
    if (b_1.arg != b_1.nil) {
	goto L20110;
    }
    goto L20170;

/* RETURN */

L20150:
    if (b_1.ipp < 0) {
	goto L25130;
    } else if (b_1.ipp == 0) {
	goto L20160;
    } else {
	goto L20165;
    }
L20160:
    b_1.errtyp = 6;
    goto L2400;
L20165:
    jaan_1.tops = jaan_1.jill[jaan_1.tops - 1];
L20170:
    b_1.ip = b_1.ipp;
    if (b_1.ipp < 0) {
	goto L25130;
    }
    b_1.jp = b_1.jpp;
    jaan_1.tops = b_1.stack[b_1.ip + 2];
    b_1.jpp = b_1.stack[b_1.ip + 1];
    b_1.ipp = b_1.stack[b_1.ip];
    goto L997;
/* ----------------------------------------------------------------------- */

/*             RESET AND ERROR RETURNS. */

/* ----------------------------------------------------------------------- */

/*             ERRORS WHICH APPLY ERROR FUNCTION */

/* SUBR1 ERRORS */

L25000:
    b_1.errtyp = 7;
    goto L25045;

/* SUBR2 ERRORS */

L25010:
    b_1.arg = b_1.arg2;
L25020:
    b_1.errtyp = 8;
    goto L25045;

/* SUBR3 ERRORS */

L25025:
    b_1.arg = b_1.arg2;
    goto L25030;
L25026:
    b_1.arg = b_1.arg3;
L25030:
    b_1.errtyp = 9;
    goto L25045;
/* ENVIRONMENT ERRORS */
L25035:
    b_1.arg = b_1.arg2;
    goto L25037;
L25036:
    b_1.arg = b_1.arg3;
L25037:
    b_1.errtyp = 18;
    goto L2400;

/* SUBRN ERROR ON ENTRY HERE, ARGS ARE ON THE A-STACK */
/*             MAX POINTS TO THE FIRST ARG,JP POINTS TO THE LAST. */
/*             IARGS=NR AF ARGS */
/*             BEFORE CALLING ERRORFUNCTION RESET ARG TO THE LIST OF ARGS */
L25040:
    b_1.errtyp = 10;
/* L25050: */
    b_1.arg = b_1.nil;
    if (iargs == 0) {
	goto L25045;
    }
    i__1 = max__;
    i__2 = index;
    for (i__ = i__1; i__ >= i__2 || i__ == i__1; --i__) {
/* L25070: */
	b_1.arg = cons_(&jaan_1.jill[i__ - 1], &b_1.arg);
    }
/*   U1.17: A SUBR THAT REJECTS AN ARGUMENT COMES HERE WITH ITS OWN BLOCK    */
/*   STILL ON TOP OF THE JACK/JILL STACK -- 1712 BUILT IT, AND ONLY THE      */
/*   NORMAL EXIT AT 998 DROPS IT.  SYSERROR IS THEN APPLIED ON TOP OF IT AND */
/*   ITS VALUE RETURNED TO WHOEVER CALLED THE SUBR, WITH THE DEAD BLOCK      */
/*   STILL THERE; THE CALLER (R-8, SAY, STORING AN EVALUATED ARGUMENT) TOOK  */
/*   IT FOR ITS OWN, COUNTED "ALL ARGUMENTS EVALUATED" AND DISPATCHED THE    */
/*   FAILED SUBR A SECOND TIME.  SO "RETURN 7" IN THE BREAK RAISED THE SAME  */
/*   ERROR AGAIN INSTEAD OF SUPPLYING 7.  PUSH RETURN CHANNEL 19 (= 998) SO  */
/*   THAT WHEN SYSERROR RETURNS THE BLOCK IS DROPPED AND ITS VALUE BECOMES   */
/*   THE SUBR'S.  THE TEST IS THE SHAPE 1712/1713 LEAVE: JACK(TOPS) = 0 AND  */
/*   THE FORM SLOT AS NOTED BELOW.  A NON-LOCAL EXIT (GO* ERRORSET, "!") UNWINDS   */
/*   IP ITSELF, SO THE EXTRA ENTRY COSTS NOTHING THERE.                      */
L25045:
    if (jaan_1.tops > 1 && jaan_1.jack[jaan_1.tops - 1] == 0) {
	i__ = jaan_1.jill[jaan_1.tops - 1];
/*                                      ! THE FORM SLOT IS SFORM WHEN EVAL  */
/*                                      ! CALLED THE SUBR (1712) AND STILL  */
/*                                      ! THE SUBR ATOM WHEN APPLY DID (1713) */
	if (i__ >= 0 && i__ < jaan_1.tops
		&& (jaan_1.jack[i__] == b_1.sform
		    || (jaan_1.jack[i__] > 0 && jaan_1.jack[i__] <= b_1.subr))) {
	    fpush_(&c__19);
	}
    }
    goto L2400;

/* FSUBR ERROR */

L25080:
    l = carcdr_1.car[b_1.form - 1];
    b_1.arg = carcdr_1.cdr[b_1.form - 1];
    b_1.errtyp = 23;
    goto L2400;

/*             ERRORS THAT RESTART THE SYSTEM */

/* PDL FULL */
/* --R16 */

L25090:
    b_1.errtyp = 12;
    if (b_1.middl < 10) {
	goto L1;
    }
    b_1.middl /= 2;
    goto L2400;
L25095:
    b_1.errtyp = 15;
    jaan_1.hillw += 65;
    if (jaan_1.hillw > jaan_1.hill - 20) {
	goto L25096;
    }
    goto L2400;
L25096:
    mess_(&c__11);
    goto L1;

/* PDL EMPTY */
/* --R17 */

L25100:
    b_1.errtyp = 13;
    b_1.form = b_1.nil;
    b_1.arg = b_1.nil;
    l = b_1.lispx;
    goto L2400;

/* INTERNAL TROUBLE (INVALID STACK POINTER) */

L25130:
    mess_(&c__16);
/*                                      DUMMY RETURN */
    if (FALSE_) {
	return 0;
    }
    goto L1;
} /* lispf4_ */

#undef jpname
#undef ipname
#undef rargs
#undef iotab
#undef n
#undef ires
#undef narr
#undef args



/* Subroutine */ static int shostk_(void)
{
    /* Local variables */
    extern /* Subroutine */ int mess_(integer *), prin1_(integer *);
    static integer isav9, k;
#define iotab ((integer *)&b_1.lunin)	/*  ((integer *)&b_1 + 65)  */
    static integer isav10;
    extern /* Subroutine */ int priint_(integer *), terpri_(void), iprint_(
	    integer *);

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    isav10 = iotab[9];
    isav9 = iotab[8];
/*                                             ! WE SAVE OLD PRINT LEVEL */
/*                                             ! AND LENGTH. WE USE 2 AND 3 */
/*                                             ! IN THIS OUTPUT. */
    iotab[9] = 2;
    iotab[8] = 3;
    k = jaan_1.tops;

    mess_(&c__40);
    b_1.prtpos = 6;
    priint_(&jaan_1.env);
    b_1.prtpos = 17;
    priint_(&jaan_1.tops);
    terpri_();
L1212:
    if (k <= 0) {
	goto L9999;
    }
    b_1.temp2 = jaan_1.jill[k - 1];
    b_1.temp1 = jaan_1.jack[k - 1];
    if (b_1.temp1 <= 0) {
	goto L777;
    }
    b_1.prtpos = 1;
    b_1.prbuff[b_1.prtpos - 1] = chars_1.nochar;
    ++b_1.prtpos;
    priint_(&k);
    b_1.prtpos = 6;
/* L1213: */
    prin1_(&b_1.temp1);
    ++b_1.prtpos;
    iprint_(&b_1.temp2);
    --k;
    goto L1212;
L777:
    if (b_1.ibreak) {
	goto L9999;
    }
    b_1.prtpos = 1;
    b_1.prbuff[b_1.prtpos - 1] = chars_1.nochar;
    ++b_1.prtpos;
    priint_(&k);
    b_1.prtpos = 6;
    b_1.prbuff[b_1.prtpos - 1] = chars_1.ilbchr;
    ++b_1.prtpos;
    priint_(&b_1.temp1);
    b_1.prtpos += 2;
    priint_(&b_1.temp2);
    b_1.prbuff[b_1.prtpos - 1] = chars_1.irbchr;
    ++b_1.prtpos;
    terpri_();
    --k;
    goto L1212;
L9999:
    mess_(&c__14);
    terpri_();
    iotab[9] = isav10;
    iotab[8] = isav9;
    return 0;
} /* shostk_ */

#undef iotab


