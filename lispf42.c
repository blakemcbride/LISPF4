/* lispf42.f -- translated by f2c (version 20000704).
   You must link the resulting object file with the libraries:
	-lf2c -lm   (in that order)
*/

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include <signal.h>
#include <math.h>
#include <float.h>
#include "f2c.h"

#include "lispf4.h"

extern time_t start_time;
extern clock_t f4_gc_ticks;
extern long f4_clock_ms(int);

/*  Set by the SIGINT handler; polled by the interpreter.  */
volatile sig_atomic_t f4_break_pending = 0;

/*  See lispf4.h: the interpreter's reset point, for GARB's list-space-empty
    path.  */
jmp_buf f4_reset;
int     f4_reset_ready = 0;

#define SHOWINT(x)	fprintf(stderr, #x " = %d\n", x)

/*  Marks the two-word trailer ROLLOUT appends to an image: this word and
    then NATOM.  The image header records NFRETO but not NATOM, and ROLLIN
    needs BIGNUM = NFREET + NATOM as it was at ROLLOUT time to relocate the
    floating-point encodings.  An image written before the trailer existed
    simply ends after the character table; ROLLIN's probe fails, and it falls
    back to assuming NATOM is unchanged.  Older interpreters ignore the two
    extra words, so images stay readable in both directions.  */

#define ROLLMAGIC	((integer) 0x4C463441)	/*  "LF4A"  */

/*  Fixed part of PRIN1's per-call node budget -- see the H1 comment there.
    PRINTLEVEL and PRINTLENGTH bound the shape of the printed image but not
    its total size; this bounds the size.  It is deliberately far larger than
    any structure the default 100 000 cons cells can hold without sharing, so
    only a cycle or heavy sharing can reach it.  */

#define PRNODES		((integer) 100000)

/*  N7: THE BUDGET FOR A STRUCTURE PRCYC_ HAS PROVED ACYCLIC.  PRINTING FOR
    READ-BACK (SYSFLAG 6 OFF) MUST NOT CUT A STRUCTURE SHORT, SO THE LENGTH
    LIMIT DOES NOT APPLY TO ONE; BUT A DAG THAT SHARES ITS SUBLISTS UNFOLDS
    EXPONENTIALLY -- (SETQ X (LIST X X)) FORTY TIMES IS 2**40 NODES -- AND
    THAT STILL NEEDS A CEILING.  TEN MILLION NODES IS A FILE OF ROUGHLY A
    HUNDRED MEGABYTES.  */

#define PRACYC		((integer) 10000000)

/*  EQUAL's per-call node budget -- see the note in EQUAL.  E12 gave EQUAL a
    break poll and made it notice APUSH2's overflow marker, which bounded the
    CAR-circular case; a CDR-circular pair never grows the A-stack at all and
    so still ran forever, killable only with Ctrl-C.  This is PRIN1's H1 answer
    applied to the comparison: bound the work, and report running out the same
    way an A-stack overflow is reported.  100 times the default cons-cell count
    -- a comparison of *unshared* structure can visit no more nodes than there
    are cells in the system, so only a cycle, or sharing with a hundredfold
    blow-up, can reach it.  It costs about a twentieth of a second to spend.  */

#define EQNODES		((integer) 10000000)

/*  Non-zero while INIT2 is reading SYSATOMS.  End-of-file there always means
    a truncated or corrupt SYSATOMS, but SHIFT's normal reaction to EOF on a
    non-terminal unit is to switch the reader back to LUNINS and carry on --
    which quietly consumes the build script as though it were part of the
    atom table, and then exits 0 having written no image at all.  */

static int sysgen = 0;

static void usage(char *);

/*  Parse a numeric command-line size.  Rejects junk, zero, negatives and
    values large enough to overflow the derived quantities in INIT1.  */

static integer parse_size(const char *opt, const char *s)
{
	char	*end;
	long	v;

	if (!s  ||  !*s) {
		fprintf(stderr, "Option -%s requires a number.\n", opt);
		exit(1);
	}
	v = strtol(s, &end, 10);
	if (end == s  ||  *end != '\0'  ||  v <= 0  ||  v > 200000000L) {
		fprintf(stderr, "Invalid value '%s' for option -%s.\n", s, opt);
		exit(1);
	}
	return (integer) v;
}


//#define FORTRAN_LIB

/* Common Block Declarations */

extern struct {
    integer narea, jbytes, ibytes, bytes, chdiv, maxint, maxbig, maxrec, 
	    natomp, nfreep, jbp, numbp, nfreet, numadd, npname, nfreeb, natom,
	     nstack, nhtab, bignum, ismall, dpnp, dpname, ipromp, nathsh, 
	    nbytes, nchtyp, nbmess, maxmes, iresol, ipower;
    real bigmax, fuzz;
    integer garbs, cgarbs, ngarbs, agarbs;
    real rmax;
} a_;

#define a_1 a_

extern struct {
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

extern struct {
    integer *car, *cdr, chtab[256];
} carcdr_;

#define carcdr_1 carcdr_

extern struct {
    integer space, lpar, rpar, ilbchr, irbchr, strchr, iqchr, ubr, dot, itchr,
	     iplus, iminus, ifig[10], atend, softbr, echar, nochar;
} chars_;

#define chars_1 chars_

extern struct {
    integer *jill, *jack, env, tops, hill, hillw;
} jaan_;

#define jaan_1 jaan_

extern struct {
    integer protxt[80], prolen;
} prompt_;

#define prompt_1 prompt_

/* Table of constant values */

static integer c__1 = 1;
static struct { integer fill; char val[0+1]; char fill2[3]; } c_b3_st = { 0,
	"" };
#define c_b3 c_b3_st.val
static struct { integer fill; char val[12+1]; char fill2[3]; } c_b4_st = { 0,
	"LISPF4.IMG  " };
#define c_b4 c_b4_st.val
static struct { integer fill; char val[4+1]; char fill2[3]; } c_b5_st = { 0,
	"OLD " };
#define c_b5 c_b5_st.val
static struct { integer fill; char val[12+1]; char fill2[3]; } c_b6_st = { 0,
	"UNFORMATTED " };
#define c_b6 c_b6_st.val
static integer c__10 = 10;
static integer c__0 = 0;
static integer c__2 = 2;
static integer c__3 = 3;
static struct { integer fill; char val[8+1]; char fill2[3]; } c_b98_st = { 0,
	"SYSATOMS" };
#define c_b98 c_b98_st.val
static integer c__15 = 15;
/*   F2: C_B239 held the constant 1.0 that PRIFLO's digit loop took FMOD by.  */
/*   That loop now works in DOUBLEREAL and uses the literal 1., so the REAL   */
/*   constant has no remaining use.                                          */
static integer c__4 = 4;
static integer c__24 = 24;
static integer c__32 = 32;
static integer c__36 = 36;
static integer c__39 = 39;
static integer c__30 = 30;

/*   K1: THE READER IS A CARD READER: RDA1 FILLS RDBUFF FROM LMARGR TO MARGR
     AND CALLS THAT A LINE.  A SHORT PHYSICAL LINE WAS BLANK PADDED TO THE
     MARGIN -- SO A STRING SPANNING A NEWLINE SWALLOWED THE PADDING -- AND A
     LONG ONE WAS SIMPLY CUT, THE SURPLUS BEING PICKED UP BY THE NEXT CALL AS
     A FRESH LINE, SO A TOKEN CROSSING COLUMN 150 ARRIVED AS TWO ATOMS WITH NO
     DIAGNOSTIC.  RDA1 NOW RECORDS WHAT IT ACTUALLY SAW AND SHIFT ACTS ON IT:
     RD_LINEEND IS THE COLUMN OF THE LAST CHARACTER REALLY ON THE LINE, AND
     RD_LINECUT SAYS THE LINE WAS LONGER THAN THE CARD, IN WHICH CASE SHIFT
     REFILLS AND CARRIES ON INSTEAD OF DELIVERING AN END-OF-LINE.  THIS IS
     TRANSIENT READER STATE: IT DESCRIBES THE CARD IN RDBUFF, WHICH NO IMAGE
     CARRIES, SO IT DOES NOT BELONG IN THE SAVED COMMON BLOCK.  */

static integer rd_lineend = 0;
static logical rd_linecut = FALSE_;
static logical rd_eolsent = FALSE_;
/*   P19: RD_INSTR IS SET WHILE RATOM IS INSIDE A STRING, RD_LONGTOK ONCE ANY */
/*   OTHER TOKEN HAS OUTGROWN ABUFF AND IS BEING COLLECTED IN A STRING.  SEE  */
/*   SHIFT'S L1001.                                                           */
static logical rd_instr = FALSE_;
static logical rd_longtok = FALSE_;
/*   P26: SET BY IREAD WHEN A QUOTE MET A ) -- THE ) HAS BEEN CONSUMED AS    */
/*   THE QUOTE'S ARGUMENT AND RATOM MUST DELIVER IT ONCE MORE TO CLOSE THE   */
/*   LIST.                                                                   */
static logical rd_reclose = FALSE_;

/*  N15: END-OF-FILE ON A FILE UNIT USED TO BE INVISIBLE TO READ -- SHIFT
    SWITCHED TO THE TERMINAL AND THE READ CARRIED ON FROM THERE -- SO LOAD
    AND READFILE, WHICH STOP ONLY AT STOP, EVALUATED WHATEVER WAS TYPED NEXT
    AS THE REST OF A FILE THAT HAD NO STOP, AND A FILE CUT OFF INSIDE A FORM
    OR A STRING HAD IT FINISHED FROM THE KEYBOARD.  THE TOP-LEVEL REDIRECT
    (IOTAB 1 N) RELIES ON THAT SWITCH, SO THE NEW RULE IS OPT-IN, PER UNIT:
    (XCALL 3 N) NAMES THE UNIT WHOSE END-OF-FILE ENDS THE READ IN PROGRESS
    (0 = NONE) AND RETURNS THE PREVIOUS ONE.  SHIFT STILL SWITCHES TO THE
    TERMINAL, BUT SETS RD_EOFHIT, AND RATOM THEN READS NOTHING MORE: BETWEEN
    DATA IT RETURNS THE ATOM STOP; INSIDE A FORM IT RAISES ERRTYP
    MAXMES+1 ("--- END OF FILE INSIDE A FORM") AND CLOSES THE OPEN LEVELS
    ITSELF; INSIDE A STRING IT ENDS THE STRING WITH THE SAME ERROR.  IREAD
    CLEARS THE FLAG WHEN THE DATUM IS DONE.  */

static integer rd_eofunit = 0;
static logical rd_eofhit = FALSE_;

/*  THE MESSAGE TABLE IS PART OF THE IMAGE AND HOLDS EXACTLY MAXMES LINES,
    SO A NEW MESSAGE CANNOT GO THERE WITHOUT CHANGING THE IMAGE FORMAT.
    MESSAGES PAST MAXMES ARE KEPT HERE INSTEAD; MESS AND ERRORMESS TAKE
    MAXMES+1 .. MAXMES+NXMESS.  */

#define NXMESS 2
static const char *const xmess[NXMESS] = {
    "--- End of file inside a form",
/*  N40: MAXMES+2, PRIN1 GIVING UP ON OUTPUT MEANT TO BE READ BACK (M2).  IT  */
/*  WAS ERRTYP 9, "ILLEGAL ARGUMENT (SUBR3)", NEXT TO AN ARG LIKE             */
/*  (PRINTLENGTH 10000) -- WHICH SAID NOTHING ABOUT WHAT HAD HAPPENED.        */
    "--- Cannot print for read-back"
};

/*  M2: WHY THE LAST PRIN1 GAVE UP, WHEN SYSFLAG 6 IS NIL AND IT DID.
    0 = IT DID NOT; 1 = THE DEPTH LIMIT (F4_PRFVAL = THE LEVEL IN FORCE,
    WHICH IS THE SMALLER OF PRINTLEVEL AND WHAT THE A-STACK ALLOWS);
    2 = THE LENGTH LIMIT (F4_PRFVAL = THE COUNT);
    3 = AN ARRAY, WHICH HAS NO READABLE FORM (F4_PRFVAL = THE ARRAY);
    4 = A CYCLE, FOUND BEFORE PRINTING BY PRCYC_ (N7);
    5 = THE NODE BUDGET (F4_PRFVAL = THE BUDGET), REPORTED AS (NODES N).
    PRIN1 SETS IT AND RAISES ERRTYP MAXMES+2 ("CANNOT PRINT FOR READ-BACK";
    9 BEFORE N40); PRIN0'S ENTRY IN LISPF4 TURNS IT
    INTO A SYSERROR WHOSE ARG SAYS WHICH.  TRANSIENT, LIKE THE READER
    STATE ABOVE: IT DESCRIBES ONE CALL AND NO IMAGE CARRIES IT.  */

integer f4_prfail = 0;
/*   P2: CONCAT, PACK AND UNPACK PRINT INTO A STRING, AND TERPRI ADDS EACH   */
/*   FINISHED LINE TO IT WITH MATOM.  MATOM CAN RUN GARB(3), WHICH MOVES     */
/*   EVERY CELL, ATOM AND PRINT NAME -- IN THE MIDDLE OF PRIN1, WHICH KEEPS  */
/*   ITS LIST CURSOR (X, X2) AND PRINAT ITS PNAME OFFSET (JB) IN C STATICS.  */
/*   SO THE PRINTER MUST NEVER COLLECT.  WHILE CC_DEFER IS SET, TERPRI LOOKS */
/*   AT THE SPACE FIRST AND, IF MATOM WOULD COLLECT, DROPS THE TEXT AND SETS */
/*   CC_SHORT INSTEAD; CCPRINT THEN COLLECTS AT A POINT WHERE EVERYTHING IS  */
/*   IN A REGISTER AND PRINTS AGAIN FROM THE START.                          */
/*     CC_DEFER  0 = OFF, 1 = FIRST PASS (ANY SHORTAGE IS A RETRY),          */
/*               2 = SECOND PASS (ONLY A REAL SHORTAGE STOPS IT)             */
/*     CC_SHORT  0 = IT FITTED, 1 = MATOM WOULD HAVE COLLECTED,              */
/*               2 = NO ROOM, 3 = NO ATOM LEFT                               */
/*     CC_WARN   THE "ALMOST EXHAUSTED" WARNING MATOM WOULD HAVE RAISED      */
static integer cc_defer = 0;
static integer cc_short = 0;
static logical cc_warn = FALSE_;
integer f4_prfval = 0;

/*  Intern a C string as a literal atom, the way READC makes a one-character
    atom: through ABUFF and MATOM.  Only used from the error paths, where no
    token is being read.  */

integer cname_(const char *s)
{
    extern integer matom_(integer *);
    integer i, n;

    n = (integer) strlen(s);
    for (i = 1; i <= n; ++i) {
	getch_((void *) s, &b_1.abuff[i - 1], &i);
    }
    return matom_(&n);
}

/*  Non-zero while an unread character of the current line is still in
    RDBUFF.  READP asks, so that skipping the rest of a line does not run
    off the end of what was really typed and block on a fresh read.  */

integer rdpend_(void)
{
    return b_1.rdpos <= b_1.margr && b_1.rdpos <= rd_lineend;
}

/*  N9: READPOS (IOTAB 2) MOVES THE READ POSITION BACK INTO A LINE WHOSE
    END-OF-LINE SHIFT HAS ALREADY DELIVERED.  RD_EOLSENT STILL SAID SO, SO
    WHEN THE SCANNER REACHED THE END OF THE LINE THE SECOND TIME IT WENT
    STRAIGHT ON TO THE NEXT CARD WITH NO SEPARATOR, AND THE LAST TOKEN OF
    THE REWOUND LINE AND THE FIRST OF THE NEXT WERE READ AS ONE ATOM.  A
    REPOSITIONED LINE HAS NOT HAD ITS END DELIVERED.  (RD_LINECUT IS LEFT
    ALONE: IT DESCRIBES THE CARD, NOT THE POSITION IN IT.)  */

void rdseek_(void)
{
    rd_eolsent = FALSE_;
}

/*  N15: A RESET ABANDONS EVERY LOAD AND READFILE IN PROGRESS WITHOUT ITS
    CLEANUP, AND PUTS LUNIN BACK TO THE TERMINAL; NO UNIT'S END-OF-FILE
    SHOULD END A READ AFTER THAT.  */

void rdreset_(void)
{
    rd_instr = FALSE_;
    rd_longtok = FALSE_;
    rd_reclose = FALSE_;
    rd_eofunit = 0;
    rd_eofhit = FALSE_;
}

/* ******FLOSOR      (AUX ROUTINES FOR INTERPRETER) */
/* *********************************************************************** */
/* *                                                                     * */
/* *                           LISP F4 (FLOATING)                        * */
/* *                           -------                                   * */
/* *                                                                     * */
/* *       THE SYSTEM WAS WRITTEN BY    UPDATED BY                       * */
/* *       DR. MATS NORDSTROM           HANS ERIKSSON AND                * */
/* *                                    KRISTINA JOHANSSON               * */
/* *                                    DR. TORE RISCH                   * */
/* *       READER, PRINTER, ARRAYS, AND FLONUMS                          * */
/* *       WERE ADDED BY                MATS CARLSSON                    * */
/* *       THE STACK-VARIANT OF THE                                      * */
/* *       INTERPRETER WAS WRITTEN BY   JAAN KOORT                       * */
/* *                                                                     * */
/* *       UPMAIL                                                        * */
/* *       STUREGATAN 2A                                                 * */
/* *       S-752 23  UPPSALA                                             * */
/* *       SWEDEN                                                        * */
/* *                                                                     * */
/* *        THE WORK WAS SUPPORTED BY THE SWEDISH BOARD                  * */
/* *        FOR TECHNICAL DEVELOPMENT (STU) NO 76-4253.                  * */
/* *                                                                     * */
/* *********************************************************************** */
/* *IBM SUPPLIED MACHINE CODE*      EXTERNAL BRSERV */
#ifdef FORTRAN_LIB
/* Main program */ int MAIN__(void)
#else
int	main(int argc, char *argv[])
#endif
{
    /* Initialized data */

#ifdef FORTRAN_LIB
    static integer istart = 0;  /*  0=SYSATOMS,  1=LISPF4.IMG  */
#else
     integer istart;  /*  0=SYSATOMS,  1=argv[1]  */
#endif

    /* System generated locals */
    olist o__1;
    cllist cl__1;

    /* Builtin functions */
    /* Subroutine */ int s_stop(char *, ftnlen);
    integer f_open(olist *), f_clos(cllist *);

    /* Local variables */
    static integer ixcc;
    extern /* Subroutine */ int init1_(void), init2_(void), brset_(void), 
	    lspex_(void), lispf4_(integer *);
    extern integer rollin_(integer *);

    char *progname = argv[0];	/*  argv walks forward below  */

    start_time = time(NULL);
    (void) f4_clock_ms(1);
/* -- SET UP INTERRUPT HANDLER */
    brset_();

    a_1.nfreet = CELLS;
    a_1.natom = ATOMS;
    a_1.nstack = STACK;
    jaan_1.hill = STACK;
    a_1.npname = ARRAY;
    istart = 1;  /*  require image file  */
#ifndef	FORTRAN_LIB
    while (argc > 1 &&  *argv[1] == '-') {
	    switch (argv[1][1]) {
	    case 'c':  /*  car/cdr cells  */
		    if (argv[1][2])
			    a_1.nfreet = parse_size("c", argv[1]+2);
		    else if (argc > 2) {
			    argc--;
			    argv++;
			    a_1.nfreet = parse_size("c", argv[1]);
		    } else
			    a_1.nfreet = parse_size("c", NULL);
		    break;
	    case 'a':  /*  atoms  */
		    if (argv[1][2])
			    a_1.natom = parse_size("a", argv[1]+2);
		    else if (argc > 2) {
			    argc--;
			    argv++;
			    a_1.natom = parse_size("a", argv[1]);
		    } else
			    a_1.natom = parse_size("a", NULL);
		    break;
	    case 's':  /*  stack space  */
		    if (argv[1][2]) {
			    a_1.nstack = parse_size("s", argv[1]+2);
		    } else if (argc > 2) {
			    argc--;
			    argv++;
			    a_1.nstack = parse_size("s", argv[1]);
		    } else
			    a_1.nstack = parse_size("s", NULL);
		    jaan_1.hill = a_1.nstack;
		    break;
	    case 'p':  /*  print names / strings / reals  / arrays  */
		    if (argv[1][2])
			    a_1.npname = parse_size("p", argv[1]+2);
		    else if (argc > 2) {
			    argc--;
			    argv++;
			    a_1.npname = parse_size("p", argv[1]);
		    } else
			    a_1.npname = parse_size("p", NULL);
		    break;
	    case 'x':
		    istart = 0; /* no image file but requires SYSATOMS  */
		    break;
	    case 'h':
	    case '?':
		    usage(progname);
		    return 0;
	    case '-':
		    if (!strcmp(argv[1], "--help")) {
			    usage(progname);
			    return 0;
		    }
		    /* FALLTHROUGH */
	    default:
/*  E18: an unrecognised option used to print the usage text and return 0,
    so `lispf4 -z basic.img` reported success to make or to a script.  Only
    -h/-?/--help are a successful request for the usage text.  */
		    fprintf(stderr, "Unknown option '%s'.\n", argv[1]);
		    usage(progname);
		    exit(1);
	    }
	    argc--;
	    argv++;
    }
/*  E18: the option loop stops at the first argument that does not begin with
    a '-', so anything after the image file name used to be dropped without a
    word -- `lispf4 basic.img -c200000` silently ran with the default cell
    count.  And -x builds from SYSATOMS, so an image file given with it was
    ignored just as silently.  */
    if (istart == 0 && argc > 1) {
	    fprintf(stderr, "-x builds a bare system from SYSATOMS; "
			    "remove the image file '%s'.\n", argv[1]);
	    exit(1);
    }
    if (istart != 0 && argc > 2) {
	    fprintf(stderr, "Unexpected argument '%s' after the image file "
			    "name; options must come first.\n", argv[2]);
	    usage(progname);
	    exit(1);
    }
#endif
/*  Reject degenerate configurations before allocating.  NPNAME must exceed
    NATOM because DPNP = NPNAME-NATOM maps atom indices into PNAME, and
    NFREET must leave room for the cons cells above the atoms.  The last
    test keeps BIGNUM = NFREET+NATOM and ISMALL well inside INTEGER range.

    G4: NSTACK used to be allowed down to 100, and the interpreter cannot run
    in that.  LISPF4 reserves a fixed 150-slot margin (HILLW = HILL - 150) and
    tests it on every EVAL, so at 150 or less an *empty* parameter stack already
    reads as full: the overflow handler escalates, hits "fatal", resets to L1,
    which puts HILLW back where it was -- an infinite stream of "Parameter stack
    owerflow" that never reads standard input and never exits.  Above 150 it no
    longer loops but still reports overflow on programs that fit easily; 300 was
    the smallest value that ran (FIB 10) cleanly, so 500 leaves real headroom.
    -c/-a/-p do not need a bound like this because ROLLIN rejects a
    configuration too small for the image; the stack is not part of the image.  */
    if (a_1.natom  < 100                    ||
	a_1.nstack < 500                    ||
	a_1.npname < a_1.natom + 100        ||
	a_1.nfreet < a_1.natom + 1000       ||
	(double) a_1.nfreet + (double) a_1.natom > 1.0e9) {
	    fprintf(stderr, "Invalid memory configuration "
			    "(cells=%d atoms=%d stack=%d pnames=%d):\n",
		    (int) a_1.nfreet, (int) a_1.natom,
		    (int) a_1.nstack, (int) a_1.npname);
/*  N39: say which rule failed.  The NPNAME one is the easy one to trip --  */
/*  -a5000 with the default -p5000 -- and was stated nowhere but above.     */
	    if (a_1.natom < 100)
		fprintf(stderr, "\tatoms (-a) must be at least 100\n");
	    if (a_1.nstack < 500)
		fprintf(stderr, "\tstack (-s) must be at least 500\n");
	    if (a_1.npname < a_1.natom + 100)
		fprintf(stderr, "\tprint names (-p) must be at least atoms (-a) + 100\n");
	    if (a_1.nfreet < a_1.natom + 1000)
		fprintf(stderr, "\tcells (-c) must be at least atoms (-a) + 1000\n");
	    if ((double) a_1.nfreet + (double) a_1.natom > 1.0e9)
		fprintf(stderr, "\tcells (-c) + atoms (-a) must not exceed 1000000000\n");
	    fprintf(stderr, "\n");
	    usage(progname);
	    exit(1);
    }

    carcdr_1.car = (integer *) calloc(a_1.nfreet, sizeof(integer));
    carcdr_1.cdr = (integer *) calloc(a_1.nfreet, sizeof(integer));
    b_1.pnp = (integer *) calloc(a_1.natom+1, sizeof(integer));
    a_1.nhtab = (integer)(1.5 * (double) a_1.natom);
    b_1.htab = (integer *) calloc(a_1.nhtab, sizeof(integer));
    b_1.stack = (integer *) calloc(a_1.nstack, sizeof(integer));
    jaan_1.jill = (integer *) calloc(jaan_1.hill, sizeof(integer));
    jaan_1.jack = (integer *) calloc(jaan_1.hill, sizeof(integer));
    b_1.pname = (real *) calloc(a_1.npname+2, sizeof(real));
    if (!carcdr_1.car  ||
	!carcdr_1.cdr  ||
	!b_1.pnp       ||
	!b_1.htab      ||
	!b_1.stack     ||
	!jaan_1.jill   ||
	!jaan_1.jack   ||
	!b_1.pname) {
	    fprintf(stderr, "Out of memory\n");
	    exit(-1);
    }
    if (istart && argc <= 1) {
	    fprintf(stderr, "Image file required. For help:  %s -h\n", progname);
	    exit(-1);
    }


    init1_();
    if (istart != 0) {
	goto L10;
    }
    init2_();
    istart = 1;
    lispf4_(&c__1);
    lspex_();
#ifdef FORTRAN_LIB
    s_stop(c_b3, (ftnlen)0);
#else
    exit(0);
#endif
/* -- IN CASE OF INTERRUPT AND RESTART THE VARIABLE ISTART */
/* -- TELLS IF WE HAVE DONE THE INIT, THEN WE CAN CALL THE INTERPRETER */
/* -- DIRECTLY */
/* -- ON COMPUTERS WHERE YOU SAVE CORE IMAGES (E.G. DEC20) YOU CAN */
/* -- START THE LISPF4 SYSTEM, READ ALL LISPCODE YOU WANT AND THEN */
/* -- EXIT AND SAVE THE CORE IMAGE. THIS WAY YOU DONT HAVE TO USE ROLLFILES */
/* -- */
L10:
#ifdef FORTRAN_LIB
    o__1.oerr = 0;
    o__1.ounit = 10;
    o__1.ofnmlen = 10;
    o__1.ofnm = c_b4;
    o__1.orl = 0;
    o__1.osta = c_b5;
    o__1.oacc = 0;
    o__1.ofm = c_b6;
    o__1.oblnk = 0;
    f_open(&o__1);
    ixcc = rollin_(&c__10);
    cl__1.cerr = 0;
    cl__1.cunit = 10;
    cl__1.csta = 0;
    f_clos(&cl__1);
#else
    if (f4_open(10, argv[1], "rb") != 0) {
	    fprintf(stderr, "Cannot open image file '%s'\n", argv[1]);
	    exit(1);
    }
    ixcc = rollin_(&c__10);
    f4_close(10);
    if (ixcc == b_1.nil) {
	    fprintf(stderr,
		    "'%s' is not a valid Lisp F4 image, or does not fit the "
		    "current memory configuration\n", argv[1]);
	    exit(1);
    }
#endif
    lispf4_(&c__1);
    lspex_();
#ifdef FORTRAN_LIB
    s_stop(c_b3, (ftnlen)0);
#else
    exit(0);
#endif
    return 0;
} /* MAIN__ */


/* Subroutine */ int apush_(integer *i__)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    --b_1.jp;
    if (b_1.ip >= b_1.jp) {
	goto L2;
    }
    b_1.stack[b_1.jp - 1] = *i__;
    return 0;
L2:
    b_1.stack[b_1.ip - 1] = 16;
    ++b_1.jp;
    return 0;
} /* apush_ */

/* Subroutine */ int apush2_(integer *i__, integer *j)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    b_1.jp += -2;
    if (b_1.ip >= b_1.jp) {
	goto L2;
    }
    b_1.stack[b_1.jp] = *i__;
    b_1.stack[b_1.jp - 1] = *j;
    return 0;
L2:
    b_1.stack[b_1.ip - 1] = 16;
    b_1.jp += 2;
    return 0;
} /* apush2_ */

/* Subroutine */ int apop_(integer *i__)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    if (b_1.jp > a_1.nstack) {
	goto L2;
    }
    *i__ = b_1.stack[b_1.jp - 1];
    ++b_1.jp;
    return 0;
L2:
    b_1.stack[b_1.ip - 1] = 17;
    b_1.jp = b_1.ip + 1;
    return 0;
} /* apop_ */

/* Subroutine */ int apop2_(integer *i__, integer *j)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*                                      TWO SLOTS ARE READ, SO TWO MUST BE */
/*                                      THERE -- NOT JUST THE FIRST */
    if (b_1.jp + 1 > a_1.nstack) {
	goto L2;
    }
    *i__ = b_1.stack[b_1.jp - 1];
    *j = b_1.stack[b_1.jp];
    b_1.jp += 2;
    return 0;
L2:
    b_1.stack[b_1.ip - 1] = 17;
    b_1.jp = b_1.ip + 1;
    return 0;
} /* apop2_ */

/* Subroutine */ int apush3_(integer *i__, integer *j, integer *k)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    b_1.jp += -3;
    if (b_1.ip >= b_1.jp) {
	goto L2;
    }
    b_1.stack[b_1.jp + 1] = *i__;
    b_1.stack[b_1.jp] = *j;
    b_1.stack[b_1.jp - 1] = *k;
    return 0;
L2:
    b_1.stack[b_1.ip - 1] = 16;
    b_1.jp += 3;
    return 0;
} /* apush3_ */

/* Subroutine */ int apop3_(integer *i__, integer *j, integer *k)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*                                      THREE SLOTS ARE READ, SO THREE MUST */
/*                                      BE THERE -- NOT JUST THE FIRST */
    if (b_1.jp + 2 > a_1.nstack) {
	goto L2;
    }
    *i__ = b_1.stack[b_1.jp - 1];
    *j = b_1.stack[b_1.jp];
    *k = b_1.stack[b_1.jp + 1];
    b_1.jp += 3;
    return 0;
L2:
    b_1.stack[b_1.ip - 1] = 17;
    b_1.jp = b_1.ip + 1;
    return 0;
} /* apop3_ */

/* Subroutine */ int fpush_(integer *i__)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    ++b_1.ip;
    if (b_1.ip >= b_1.jp) {
	goto L2;
    }
/* L1: */
    b_1.stack[b_1.ip - 1] = *i__;
    return 0;
L2:
    --b_1.ip;
    b_1.stack[b_1.ip - 1] = 16;
    return 0;
} /* fpush_ */

/* Subroutine */ int fpop_(integer *i__)
{
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*                                      IP = 0 WOULD READ STACK(0).  SIGNAL */
/*                                      "PDL EMPTY" (17) THE WAY APOP DOES. */
    if (b_1.ip < 1) {
	*i__ = 17;
	return 0;
    }
    *i__ = b_1.stack[b_1.ip - 1];
    --b_1.ip;
    return 0;
} /* fpop_ */

integer cons_(integer *i1, integer *i2)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    extern integer garb0_(integer *, integer *);
    static integer icons;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    if (a_1.nfreep == b_1.nil) {
	goto L3;
    }
    icons = a_1.nfreep;
    ret_val = icons;
    a_1.nfreep = carcdr_1.cdr[a_1.nfreep - 1];
/* *SETC*      CALL SETCAR(ICONS,I1) */
    carcdr_1.car[icons - 1] = *i1;
/* *SETC*      CALL SETCDR(ICONS,I2) */
    carcdr_1.cdr[icons - 1] = *i2;
    return ret_val;
L3:
    ret_val = garb0_(i1, i2);
    return ret_val;
} /* cons_ */

integer garb0_(integer *i1, integer *i2)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    extern integer garb_(integer *);
    static integer i__, icons;

/*                                      PERFORM A FREE CELL GARB */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/* L3: */
    b_1.i1cons = *i1;
    b_1.i2cons = *i2;
    i__ = garb_(&c__0);
    icons = a_1.nfreep;
    ret_val = icons;
    a_1.nfreep = carcdr_1.cdr[a_1.nfreep - 1];
/* *SETC*      CALL SETCAR(ICONS,I1CONS) */
    carcdr_1.car[icons - 1] = b_1.i1cons;
/* *SETC*      CALL SETCDR(ICONS,I2CONS) */
    carcdr_1.cdr[icons - 1] = b_1.i2cons;
    if (i__ > b_1.isplft) {
	return ret_val;
    }
    b_1.isplft /= 2;
    b_1.ibreak = TRUE_;
    b_1.errtyp = 34;
    return ret_val;
} /* garb0_ */

integer subpr_(integer *ix, integer *iy, integer *is)
{
    /* System generated locals */
    integer ret_val=0;

    /* Local variables */
    static integer icdr;
    extern /* Subroutine */ int apop_(integer *);
    extern integer cons_(integer *, integer *);
    static integer i__, j, k;
#define s ((integer *)&b_1.temp2)  /*  ((integer *)&b_1 + 6)  */
    extern integer equal_(integer *, integer *);
    extern /* Subroutine */ int fpush_(integer *), apush_(integer *);
#define res ((integer *)&b_1.temp1)  /*  ((integer *)&b_1 + 5)  */
    static integer ipe, jpe;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*   I5: EVAL REFUSES TO DESCEND ONCE THE A-STACK IS WITHIN MIDDL SLOTS OF */
/*   FULL, AND THAT MARGIN IS WHAT LEAVES ROOM FOR SYSERROR TO RUN.  APUSH */
/*   AND FPUSH STOP ONLY AT 100% FULL, SO A C ROUTINE THAT OVERFLOWS MUST   */
/*   GIVE THE SPACE BACK ITSELF -- PRIN1 BOUNDS ITS OWN DEPTH AND EQUAL     */
/*   RESTORES JP AT L60.  SUBPR DID NEITHER, SO L25090 COULD NEVER REPORT   */
/*   THE OVERFLOW: EVAL FAILED THE MARGIN TEST AGAIN, MIDDL HALVED FIVE     */
/*   TIMES AND THE SESSION RESET WITH NO MESSAGE AND NOTHING FOR ERRORSET   */
/*   TO CATCH.  (COPY IS (SUBPAIR NIL NIL X), SO IT SHOWED THERE TOO.)      */
    ipe = b_1.ip;
    jpe = b_1.jp;
    *s = *is;
    fpush_(&c__1);
/* -- MEMB TEST OF S IN IX */
L5:
    j = *ix;
    k = *iy;
L6:
/*   I4: A CIRCULAR OLD-LIST SENDS THIS ROUND FOREVER.  EQUAL'S OWN POLL     */
/*   ONLY ANSWERS "NOT EQUAL", WHICH THIS LOOP READS AS "KEEP LOOKING", SO   */
/*   THE POLL HAS TO BE HERE TOO.  L90 IS THE OVERFLOW EXIT, WHICH RESTORES  */
/*   BOTH STACKS AND LEAVES A MARKER FOR LISPF4 -- EXACTLY WHAT IS WANTED    */
/*   HERE AS WELL, EXCEPT THAT THE MARKER MUST SAY "INTERRUPT" INSTEAD.      */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	b_1.ip = ipe;
	b_1.jp = jpe;
	return ret_val;
    }
    if (j <= a_1.natom || j > a_1.nfreet) {
	goto L7;
    }
    if (k <= a_1.natom || k > a_1.nfreet) {
	k = b_1.nil;
    }
    if (equal_(&carcdr_1.car[j - 1], s) == b_1.t) {
	goto L8;
    }
    if (b_1.ibreak && b_1.errtyp == 26) {
	b_1.ip = ipe;
	b_1.jp = jpe;
	return ret_val;
    }
/*   INSIDE SUBPR THE F-STACK TOP IS ALWAYS ONE OF ITS OWN MARKERS 1, 2 OR 3, */
/*   SO ANYTHING LARGER IS AN ERROR MARKER EQUAL PLANTED WHEN IT RAN OUT OF   */
/*   A-STACK OR OF ITS NODE BUDGET.  SAME TEST L20 MAKES; TAKE THE SAME EXIT. */
    i__ = b_1.stack[b_1.ip - 1];
    if (i__ > 3) {
	goto L90;
    }
    j = carcdr_1.cdr[j - 1];
    k = carcdr_1.cdr[k - 1];
    goto L6;
L7:
    if (j == b_1.nil || j != *s) {
	goto L10;
    }
/* --   (SUBPAIR '(X Y . Z) '(A B C D E) '(X Y Z))= */
/* --     (A B C D E) */
    *res = k;
    goto L20;
L8:
    *res = carcdr_1.car[k - 1];
    goto L20;
L10:
    if (*s > a_1.natom && *s <= a_1.nfreet) {
	goto L30;
    }
/* L16: */
    *res = *s;
L20:
    i__ = b_1.stack[b_1.ip - 1];
    if (i__ > 3) {
	goto L90;
    }
/* L25: */
    --b_1.ip;
    switch (i__) {
	case 1:  goto L50;
	case 2:  goto L35;
	case 3:  goto L40;
    }
L30:
    icdr = carcdr_1.cdr[*s - 1];
    apush_(&icdr);
    fpush_(&c__2);
    *s = carcdr_1.car[*s - 1];
    goto L5;
L35:
    *s = b_1.stack[b_1.jp - 1];
    b_1.stack[b_1.jp - 1] = *res;
    fpush_(&c__3);
    goto L5;
L40:
    apop_(s);
    *res = cons_(s, res);
    goto L20;
L50:
    ret_val = *res;
    return ret_val;
/*             PDL OVERFLOW. LEAVE OFLO ADDRESS (16) IN F-STACK */
L90:
/*   I5: HAND BACK BOTH STACKS AND RE-PLANT THE MARKER WHERE LISPF4'S RETURN */
/*   DISPATCHER WILL READ IT.  I IS 16 (OVERFLOW) OR 17 (UNDERFLOW); WRITING */
/*   IT AT THE ENTRY F-STACK TOP IS EXACTLY WHAT FPUSH ALREADY DOES WHEN THE */
/*   VERY FIRST PUSH FAILS, SO THE HANDLER SEES THE SAME SHAPE EITHER WAY.   */
    b_1.ip = ipe;
    b_1.jp = jpe;
    if (b_1.ip < 1) {
	b_1.ip = 1;
    }
    b_1.stack[b_1.ip - 1] = i__;
    return ret_val;
} /* subpr_ */

#undef res
#undef s


integer equal_(integer *ii, integer *jj)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    extern /* Subroutine */ int apop2_(integer *, integer *);
    static integer i__, j;
    extern /* Subroutine */ int apush2_(integer *, integer *);
    static integer in, jn;
    extern integer comppn_(integer *, integer *);
    extern integer getpn_(integer *, integer *, integer *, integer *);
    extern doublereal gtreal_(integer *, integer *);
    static integer jpe, nodes, budget;
/*   K8: SCRATCH FOR THE LITATOM/STRING TYPE TEST AT L80. */
    static integer m1, b1, l1, m2, b2, l2;
    static doublereal d__1;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    jpe = b_1.jp;
    nodes = 0;
/*   THE BUDGET IS A HUNDRED TIMES THE CELL COUNT, NEVER LESS THAN EQNODES.  */
/*   COMPUTED IN DOUBLEREAL AND CLAMPED, BECAUSE -C ACCEPTS UP TO 200 000 000 */
/*   AND 100 * THAT DOES NOT FIT AN INTEGER.  AT THE DEFAULT -C THAT IS TEN   */
/*   MILLION NODES, WHICH THIS LOOP SPENDS IN ABOUT A FIFTIETH OF A SECOND.   */
    d__1 = (doublereal) a_1.nfreet * 100.;
    if (d__1 > (doublereal) a_1.maxint) {
	d__1 = (doublereal) a_1.maxint;
    }
    budget = (integer) d__1;
    if (budget < EQNODES) {
	budget = EQNODES;
    }
    i__ = *ii;
    j = *jj;
L10:
/*   E12: EQUAL has no cycle detection.  A CDR-circular pair of arguments   */
/*   goes round the ring forever without even growing the A-stack, and the  */
/*   loop never polled the break flag, so the only way out was kill -9.     */
/*   RPLACA/RPLACD/NCONC make circular structure easy to build by accident, */
/*   and MEMBER and SASSOC are built on EQUAL.                              */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L60;
    }
/*   E12 BOUNDED THE CAR-CIRCULAR CASE, BECAUSE THAT ONE GROWS THE A-STACK    */
/*   AND APUSH2'S MARKER STOPS IT.  A CDR-CIRCULAR PAIR PUSHES AND POPS IN    */
/*   STEP, SO THE STACK NEVER MOVES AND THE WALK RAN FOREVER -- CTRL-C GOT    */
/*   YOU OUT, BUT NOTHING ELSE DID.  BOUND THE WORK INSTEAD, THE WAY PRIN1    */
/*   BOUNDS ITS OWN OUTPUT (H1), AND REPORT RUNNING OUT EXACTLY AS AN         */
/*   A-STACK OVERFLOW IS REPORTED: PLANT MARKER 16 AND ANSWER NIL.  THAT IS   */
/*   ALREADY WHAT THE CAR-CIRCULAR CASE DOES, SO BOTH NOW GIVE                */
/*   "--- STACK OVERFLOW", ERRORSET CATCHES THEM, AND NO NEW SYSTEM MESSAGE   */
/*   IS NEEDED (SYSATOMS HOLDS EXACTLY MAXMES OF THEM).                       */
    ++nodes;
    if (nodes > budget) {
	b_1.stack[b_1.ip - 1] = 16;
	goto L60;
    }
    if (i__ == j) {
	goto L50;
    }
    if (i__ <= a_1.natom) {
	goto L80;
    }
    if (i__ > a_1.nfreet) {
	goto L70;
    }
    if (j <= a_1.natom || j > a_1.nfreet) {
	goto L60;
    }
/*             I NOT EQ J. I AND J ARE LISTS */
/* L15: */
    apush2_(&i__, &j);
/*   E12: APUSH2 signals A-stack overflow by leaving the marker 16 in the   */
/*   F-stack and restoring JP, so an unnoticed overflow made this loop spin */
/*   on CAR-circular arguments.  SUBPR and PRIN1 both test the marker;      */
/*   EQUAL never did.  Answering "not equal" leaves the marker in place,    */
/*   so LISPF4 still reports the PDL overflow.                              */
    if (b_1.stack[b_1.ip - 1] == 16) {
	goto L60;
    }
    i__ = carcdr_1.car[i__ - 1];
    j = carcdr_1.car[j - 1];
    goto L10;
L20:
    apop2_(&j, &i__);
    i__ = carcdr_1.cdr[i__ - 1];
    j = carcdr_1.cdr[j - 1];
    goto L10;
L50:
    if (b_1.jp < jpe) {
	goto L20;
    }
/* L51: */
    ret_val = b_1.t;
    return ret_val;
L60:
    b_1.jp = jpe;
    ret_val = b_1.nil;
    return ret_val;
/*               I = NUMBER */
L70:
    if (j <= a_1.nfreet) {
	goto L60;
    }
    if (gtreal_(&i__, &in) != gtreal_(&j, &jn)) {
	goto L60;
    }
    if (in != jn) {
	goto L60;
    }
    goto L50;
/*                                      I = LITERAL/STRING */
L80:
/*   K8: COMPPN COMPARES PRINT NAMES AND NOTHING ELSE, SO "AB" AND THE ATOM  */
/*   AB CAME BACK EQUAL WHILE EQ SAID NIL, AND EVERYTHING BUILT ON EQUAL --  */
/*   MEMBER, SUBST, REMOVE -- CONFLATED THE TWO.  GETPN ALREADY RETURNS THE  */
/*   DISCRIMINATOR: 0 FOR A LITERAL ATOM, 1 FOR A STRING OR SUBSTRING, -1    */
/*   FOR SOMETHING THAT IS NEITHER.  STREQUAL IS THE DELIBERATELY TYPE-BLIND */
/*   COMPARISON AND IS UNAFFECTED.                                           */
    if (getpn_(&i__, &m1, &b1, &l1) != getpn_(&j, &m2, &b2, &l2)) {
	goto L60;
    }
    if (0 == comppn_(&i__, &j)) {
	goto L50;
    }
    goto L60;
} /* equal_ */

integer get_(integer *j, integer *i__)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    static integer k;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    if (*j > a_1.nfreet) {
	goto L40;
    }
    k = carcdr_1.cdr[*j - 1];
L8:
/*   K4: E4 MADE THIS LOOP TOLERATE A MALFORMED PROPERTY LIST; IT DID NOT     */
/*   MAKE IT TERMINATE ON A CIRCULAR ONE, AND RPLACD ON A LITERAL ATOM IS THE */
/*   PLIST SETTER, SO A RING IS AS EASY TO BUILD HERE AS ANYWHERE.  GET IS    */
/*   CALLED FROM C (GETPROP, GETD AND THE FUNCTION-CELL LOOKUP) WITH NO ERROR */
/*   PATH, SO RAISE IBREAK AND ANSWER NIL, THE WAY NCHARS DOES.               */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L40;
    }
    if (k <= a_1.natom || k > a_1.nfreet) {
	goto L40;
    }
    if (carcdr_1.car[k - 1] == *i__) {
	goto L20;
    }
/* L12: */
/*   E4: the loop steps two cells at a time because a property list is an  */
/*   even-length proper list -- but nothing enforces that, and RPLACD can  */
/*   break it.  A malformed plist answers "no such property", which is     */
/*   what L40 already answers for a missing one.                           */
    k = carcdr_1.cdr[k - 1];
    if (k <= a_1.natom || k > a_1.nfreet) {
	goto L40;
    }
    k = carcdr_1.cdr[k - 1];
    goto L8;
L20:
    k = carcdr_1.cdr[k - 1];
    if (k <= a_1.natom || k > a_1.nfreet) {
	goto L40;
    }
    ret_val = carcdr_1.car[k - 1];
    return ret_val;
L40:
    ret_val = b_1.nil;
    return ret_val;
} /* get_ */

integer getpn_(integer *x, integer *main, integer *jb, integer *ipl)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    static integer l, ii;
/*   F1: the substring's own offset and length, and the length of the string  */
/*   it is a substring of.                                                    */
    static integer ioff, ilen, imax;
    extern integer getnum_(integer *);

/* ----- */
/*     DECODES THE LITATOM/STRING/SUBSTRING X */
/*     MAIN   <-- POINTER TO MAIN STRING, IF SUBSTRING */
/*     JB     <-- BYTE OFFSET TO PRINTNAME */
/*     IPL    <-- BYTE LENGTH OF PRINTNAME */
/*     GETPN <-- -1 = X INVALID, 0 = LITATOM, 1 = STRING/SUBSTRING */
/* ----- */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    if (*x > a_1.natom) {
	goto L9010;
    }
    *jb = b_1.pnp[*x - 1];
    *ipl = b_1.pnp[*x] - *jb;
    *main = *x;
    if (carcdr_1.car[*x - 1] == b_1.string) {
	goto L9030;
    }
    if (carcdr_1.car[*x - 1] != b_1.substr) {
	goto L9020;
    }
/*                                      TAKE CARE OF THE SUBSTR CASE */
/*   F1: A SUBSTRING'S DESCRIPTOR -- (MAIN OFFSET . LENGTH) -- IS THREE       */
/*   ORDINARY CONS CELLS, AND (CDR S) HANDS THEM TO LISP.  RPLACA/RPLACD      */
/*   REFUSE THE SUBSTRING *ATOM*, BUT NOT ITS DESCRIPTOR CELLS, SO ANY        */
/*   PROGRAM CAN CHOOSE THE OFFSET AND LENGTH THIS ROUTINE HANDS TO EVERY     */
/*   STRING OPERATION IN THE SYSTEM.  GETPN IS THE SINGLE DECODER, SO ONE     */
/*   BOUNDS TEST HERE CLOSES PRINT/UNPACK/PACK/CONCAT/NTHCHAR/MKATOM (READS)  */
/*   AND RPLSTRING (A WRITE AT A CALLER-CHOSEN ADDRESS) AT ONCE.              */
    l = carcdr_1.cdr[*x - 1];
    if (l <= a_1.natom || l > a_1.nfreet) {
	goto L9010;
    }
    *main = carcdr_1.car[l - 1];
    if (*main < b_1.nil || *main > a_1.natom) {
	goto L9010;
    }
    if (carcdr_1.car[*main - 1] != b_1.string) {
	goto L9010;
    }
    l = carcdr_1.cdr[l - 1];
    if (l <= a_1.natom || l > a_1.nfreet) {
	goto L9010;
    }
/*                                      OFFSET AND LENGTH MUST BE GENUINE */
/*                                      SMALL INTEGERS.  THE OLD TEST WAS */
/*                                      "> NFREET", WHICH A FLOAT PASSES -- */
/*                                      AND GETNUM THEN CLAMPS IT TO MAXBIG. */
    if (carcdr_1.car[l - 1] <= a_1.bignum || carcdr_1.cdr[l - 1] <=
	    a_1.bignum) {
	goto L9010;
    }
    ii = carcdr_1.car[l - 1];
    ioff = getnum_(&ii);
    ii = carcdr_1.cdr[l - 1];
    ilen = getnum_(&ii);
/*                                      AND THE WINDOW MUST LIE INSIDE THE */
/*                                      STRING IT IS A WINDOW ONTO, WHOSE */
/*                                      LENGTH IS RIGHT HERE IN PNP. */
    imax = b_1.pnp[*main] - b_1.pnp[*main - 1];
    if (ioff < 1 || ilen < 0 || ilen > imax || ioff - 1 > imax - ilen) {
	goto L9010;
    }
/*                                      GET BYTE ADDR */
    *jb = b_1.pnp[*main - 1] + ioff - 1;
/*                                      GET BYTE LENGTH */
    *ipl = ilen;
    goto L9030;
/*                                      EXITS. */
L9010:
    ret_val = -1;
    return ret_val;
L9020:
    ret_val = 0;
    return ret_val;
L9030:
    ret_val = 1;
    return ret_val;
} /* getpn_ */

integer comppn_(integer *x, integer *y)
{
    /* System generated locals */
    integer ret_val, i__1;

    /* Local variables */
    static integer main, i__;
    extern integer getpn_(integer *, integer *, integer *, integer *);
    static integer jb, jb2, ich, jch, min__, ipl, ipl2;

/* ----- */
/*     COMPARES THE PRINTNAMES OF ITS ARGUMENTS */
/*     COMPPN <-- -2 IF X ILLEGAL;  <-- 2 IF Y IS ILLEGAL; */
/*            <-- -1 IF X < Y;      <-- 1 IF X > Y; */
/*            <--  0 IF X = Y; */
/* ----- */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    ret_val = -2;
    if (0 > getpn_(x, &main, &jb, &ipl)) {
	return ret_val;
    }
    ret_val = 2;
    if (0 > getpn_(y, &main, &jb2, &ipl2)) {
	return ret_val;
    }
    ret_val = 0;
    min__ = ipl;
    if (ipl > ipl2) {
	min__ = ipl2;
    }
    if (min__ == 0) {
	goto L20;
    }
/*                                      COMPARE BYTE BY BYTE */
    i__1 = min__;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	getch_(b_1.pname, &ich, &jb);
	getch_(b_1.pname, &jch, &jb2);
	if (ich < jch) {
	    goto L30;
	}
	if (ich > jch) {
	    goto L40;
	}
	++jb;
/* L10: */
	++jb2;
    }
L20:
    if ((i__1 = ipl - ipl2) < 0) {
	goto L30;
    } else if (i__1 == 0) {
	goto L50;
    } else {
	goto L40;
    }
L30:
    ret_val = -1;
    goto L50;
L40:
    ret_val = 1;
L50:
    return ret_val;
} /* comppn_ */

/* Subroutine */ int arrutl_(integer *iptr, integer *iactn, integer *ipart, 
	integer *ifirst, integer *ilen)
{
    /* System generated locals */
    integer i__1;
    static integer equiv_3[3], equiv_6[3];

    /* Local variables */
#define llen (equiv_6)
#define llen1 (equiv_6)
#define llen2 (equiv_6 + 1)
#define llen3 (equiv_6 + 2)
    static integer j;
#define lword (equiv_3)
    static integer lbyte1, lbyte2, lbyte3;
#define lword1 (equiv_3)
#define lword2 (equiv_3 + 1)
#define lword3 (equiv_3 + 2)
#define jpname ((integer *) b_1.pname)   /*  ((integer *)&b_1 + 1122)  */
#define ipname ((integer *) b_1.pname)   /*  ((integer *)&b_1 + 1122)  */
    static integer jfirst, ind;

/* ---- */

/* + TAKES CARE OF THE SYSTEM'S ARRAY HANDLING. */
/*   ARRAYS ARE REPRESENTED AS FOLLOWS: */

/*             +--------------+ */
/*             !              ! */
/* PNAME:...(Z * * (POINTERS) Z (INTEGERS) Z (REALS)) (NEXT ATOM)... */
/*          !    !                         !          ! */
/*          !    +-------------------------+          ! */
/* PNP:(IPTR)                                  (IPTR+1) */

/* CAR(IPTR) = ARRAY                    (BYTE POINTERS) */
/* CDR(IPTR) = NIL                      (Z = 0 OR MORE SLACK BYTES) */

/* + PARAMETERS: */

/*   IPTR       LISP POINTER TO ARRAY (AS ABOVE) */

/*   IACTN  = 1 GET ARRAY ELEMENT */
/*          = 2 SET ARRAY ELEMENT */
/*          = 3 SET IFIRST AND ILEN TO ARRAY PART BOUNDS */
/*          = 4 MAKE AN ARRAY PART, INITTED TO IFIRST */

/*   IPART  = 1 POINTER PART IS REFERRED TO */
/*          = 2 INTEGER PART */
/*          = 3 REAL PART */

/*   IFIRST:    ARRAY PART RELATIVE INDEX (IACTN = 1,2) OR */
/*              PNAME RELATIVE INDEX      (IACTN = 3,4) */

/*   ILEN:      PNAME RELATIVE INDEX TO VALUE (IACTN = 1,2) OR */
/*              NO. OF ELEMENTS IN PART (IACTN = 3,4) */

/* + NUMERIC ELEMENT VALUES ARE TRANSMITTED VIA IPNAME/PNAME */

/* ----- */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */

/*   G2: A PENDING ERROR MUST STOP ACTIONS 1 AND 2, WHICH READ AND WRITE AN */
/*   ARRAY ELEMENT ON LISP'S BEHALF AND WOULD OTHERWISE OVERWRITE ERRTYP.    */
/*   ACTIONS 3 AND 4 ARE PURE BOOKKEEPING AND THEIR ONLY CALLERS ARE GARB    */
/*   AND MOVE, WHICH HAVE ALREADY ESTABLISHED THAT IPTR IS AN ARRAY.         */
/*   REFUSING THEM MEANT A COLLECTION THAT RAN WITH IBREAK SET GOT NO ARRAY  */
/*   BOUNDS BACK AT ALL, LEFT GARB'S STATIC IND1/LEN AT THEIR STALE VALUES,  */
/*   AND SO NEVER MARKED THE ARRAY'S CONTENTS -- WHICH WERE THEN SWEPT.      */
    if (b_1.ibreak && *iactn <= 2) {
	goto L9000;
    }
/*                                      CHECK PARAMETER IPTR */
    if (*iptr < b_1.nil || *iptr > a_1.natom) {
	goto L8010;
    }
    if (carcdr_1.car[*iptr - 1] != b_1.array) {
	goto L8010;
    }
/*                                      GET ARRAY BOUNDS */
    lbyte1 = b_1.pnp[*iptr - 1];
    lbyte1 = abs(lbyte1);
/*   Round LBYTE1 up to a word boundary the same way step 4100 does, then skip */
/*   the two header words.  The original form (LBYTE1-2)/JBYTES+4 relied on */
/*   truncation of a negative numerator and was one word high when LBYTE1 = 1. */
    *lword1 = (lbyte1 + a_1.jbytes - 2) / a_1.jbytes + 3;
    if (*iactn == 4 && *ipart == 1) {
	goto L4000;
    }
/*   I1: CAR(IPTR) == ARRAY IS THE WHOLE OF THE TYPE TEST ABOVE, AND AN */
/*   ORDINARY LITERAL ATOM'S CAR IS ITS VALUE CELL -- SO (SETQ ZQ 'LISPF4-ARRAY) */
/*   MAKES ZQ ANSWER THAT TEST AND ITS PRINT NAME IS THEN DECODED AS AN ARRAY */
/*   HEADER.  THE TWO HEADER WORDS LIVE AT LWORD1-2 AND LWORD1-1, SO THEY MUST */
/*   BE INSIDE PNAME BEFORE THEY ARE READ; THE PART BOUNDS THEY YIELD ARE */
/*   CHECKED AT L20 BELOW.  THIS IS THE SINGLE DECODER FOR AN ARRAY HEADER, */
/*   THE WAY GETPN IS THE SINGLE DECODER FOR A PRINT NAME, SO ONE TEST HERE */
/*   COVERS ELT/SETA, GARB'S MARK AND COMPACT PASSES AND MOVE'S RELOCATION -- */
/*   THE LAST OF WHICH ALSO MAKES A CORRUPT IMAGE SURVIVABLE.  */
    if (lbyte1 < 1 || *lword1 < 3 || *lword1 > a_1.npname + 1) {
	goto L8010;
    }
    lbyte2 = jpname[*lword1 - 3];
    *llen1 = (lbyte2 - lbyte1) / a_1.jbytes - 2;
    if (*ipart < 2) {
	goto L20;
    }
    *lword2 = (lbyte2 + a_1.ibytes - 2) / a_1.ibytes + 1;
    lbyte3 = jpname[*lword1 - 2];
    *llen2 = (lbyte3 - lbyte2) / a_1.ibytes;
    if (*ipart < 3) {
	goto L20;
    }
    *lword3 = (lbyte3 + a_1.bytes - 2) / a_1.bytes + 1;
    *llen3 = b_1.pnp[*iptr];
    *llen3 = (abs(*llen3) - lbyte3) / a_1.bytes;
L20:
/*   I1: THE PART BOUNDS JUST DECODED ARE ABOUT TO BE USED AS SUBSCRIPTS -- */
/*   AND GARB'S STEP 6 *WRITES* THROUGH THE PAIR IT GETS FROM ACTION 3.  A */
/*   FORGED TYPE TAG, OR A CORRUPT IMAGE, YIELDS WHATEVER THE PRINT NAME */
/*   HAPPENS TO ENCODE, SO REFUSE ANYTHING THAT IS NOT A REAL PART OF PNAME. */
/*   ONLY THE PARTS ACTUALLY COMPUTED ABOVE ARE TESTED; THE OTHERS STILL HOLD */
/*   THE PREVIOUS CALL'S VALUES.  ACTION 4 IS EXCLUDED BECAUSE IT BUILDS THE */
/*   HEADER AS IT GOES, SO ITS LATER WORDS ARE LEGITIMATELY UNWRITTEN.  */
    if (*iactn <= 3) {
	if (*llen1 < 0 || *lword1 + *llen1 - 1 > a_1.npname) {
	    goto L8010;
	}
	if (*ipart >= 2 && (*llen2 < 0 || *lword2 < 1 ||
			    *lword2 + *llen2 - 1 > a_1.npname)) {
	    goto L8010;
	}
	if (*ipart >= 3 && (*llen3 < 0 || *lword3 < 1 ||
			    *lword3 + *llen3 - 1 > a_1.npname)) {
	    goto L8010;
	}
    }
    switch (*iactn) {
	case 1:  goto L1000;
	case 2:  goto L2000;
	case 3:  goto L3000;
	case 4:  goto L4000;
    }

/* GET ARRAY ELEMENT (CALLED BY ELT,ELTI,ELTR) */

L1000:
    if (*ifirst <= 0 || *ifirst > llen[*ipart - 1]) {
	goto L8020;
    }
    *ilen = lword[*ipart - 1] + *ifirst - 1;
    goto L9000;

/* SET ARRAY ELEMENT (CALLED BY SETA,SETI,SETR) */

L2000:
    if (*ifirst <= 0 || *ifirst > llen[*ipart - 1]) {
	goto L8020;
    }
    ind = lword[*ipart - 1] + *ifirst - 1;
    if (*ipart == 1) {
	jpname[ind - 1] = jpname[*ilen - 1];
    }
    if (*ipart == 2) {
	ipname[ind - 1] = ipname[*ilen - 1];
    }
    if (*ipart == 3) {
	b_1.pname[ind - 1] = b_1.pname[*ilen - 1];
    }
    goto L9000;

/* GET ARRAY BOUNDS (CALLED BY ARRAYSIZE AND GARB (STEPS 1,6)) */

L3000:
    *ifirst = lword[*ipart - 1];
    *ilen = llen[*ipart - 1];
    goto L9000;

/* MAKE AN ARRAY (CALLED BY ARRAY AND GARB (STEP 4)) */
/* REQUIRES THAT WE HAVE ENSURED THAT THERE IS ENOUGH SPACE ALREADY */
/* IFIRST = 0 YIELDS DEFAULT VALUES IN THE NEW ARRAY */

L4000:
    jfirst = *ifirst;
    switch (*ipart) {
	case 1:  goto L4100;
	case 2:  goto L4200;
	case 3:  goto L4300;
    }
/* PTR PART */
L4100:
    i__1 = *ilen + 2;
    a_1.jbp = ((a_1.jbp + a_1.jbytes - 2) / a_1.jbytes + i__1) * a_1.jbytes + 
	    1;
    if (*ilen == 0 || *lword1 == jfirst) {
	goto L4410;
    }
    i__1 = *ilen;
    for (j = 1; j <= i__1 || j == 1; ++j) {
	if (jfirst == 0) {
	    goto L4120;
	}
	jpname[*lword1 - 1] = jpname[jfirst - 1];
	++jfirst;
	goto L4150;
L4120:
	jpname[*lword1 - 1] = b_1.nil;
L4150:
	++(*lword1);
    }
    goto L4410;
/* INT PART */
L4200:
    a_1.jbp = ((a_1.jbp + a_1.ibytes - 2) / a_1.ibytes + *ilen) * a_1.ibytes 
	    + 1;
    if (*ilen == 0 || *lword2 == jfirst) {
	goto L4420;
    }
    i__1 = *ilen;
    for (j = 1; j <= i__1 || j == 1; ++j) {
	if (jfirst == 0) {
	    goto L4220;
	}
	ipname[*lword2 - 1] = ipname[jfirst - 1];
	++jfirst;
	goto L4250;
L4220:
	ipname[*lword2 - 1] = 0;
L4250:
	++(*lword2);
    }
    goto L4420;
/* REAL PART */
L4300:
    a_1.jbp = ((a_1.jbp + a_1.bytes - 2) / a_1.bytes + *ilen) * a_1.bytes + 1;
    if (*ilen == 0 || *lword3 == jfirst) {
	goto L4430;
    }
    i__1 = *ilen;
    for (j = 1; j <= i__1 || j == 1; ++j) {
	if (jfirst == 0) {
	    goto L4320;
	}
	b_1.pname[*lword3 - 1] = b_1.pname[jfirst - 1];
	++jfirst;
	goto L4350;
L4320:
	b_1.pname[*lword3 - 1] = 0.f;
L4350:
	++(*lword3);
    }
    goto L4430;
/*                                      SET THE POINTERS */
L4410:
    *lword1 -= *ilen;
    jpname[*lword1 - 3] = a_1.jbp;
L4420:
    jpname[*lword1 - 2] = a_1.jbp;
L4430:
    b_1.pnp[*iptr] = a_1.jbp;
    goto L9000;
/*                                      EXITS */
/* ARG NOT ARRAY */
L8010:
/*   G2: NOW THAT ACTIONS 3 AND 4 RUN WITH A BREAK PENDING, THIS EXIT MUST */
/*   NOT REPLACE THE ERROR THAT IS ALREADY ON ITS WAY TO SYSERROR.         */
    if (! b_1.ibreak) {
	b_1.errtyp = 21;
    }
    b_1.ibreak = TRUE_;
    goto L9000;
/* ARRAY INDEX OUT OF BOUNDS */
L8020:
    b_1.ibreak = TRUE_;
    b_1.errtyp = 28;
    b_1.arg = b_1.arg2;
L9000:
    return 0;
} /* arrutl_ */

#undef ipname
#undef jpname
#undef lword3
#undef lword2
#undef lword1
#undef lword
#undef llen3
#undef llen2
#undef llen1
#undef llen


/* Subroutine */ int init1_(void)
{
    /* System generated locals */
    integer i__1;
    real r__1;

    /* Builtin functions */
    double r_lg10(real *);
    integer pow_ii(integer *, integer *);

    /* Local variables */
    static integer i__;

#ifndef FORTRAN_LIB
    setup();
#endif

/*             AFTER CALLING INIT1 YOU MAY CALL ROLLIN INSTEAD OF INIT2 */
/*             THE FOLLOWING VARIABLES ARE MACHINE DEPENDENT AND ARE TO BE */
/*             SET BY THE IMPLEMENTOR OF LISPF4 */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*    a_1.natom = 3000;  */
/*    a_1.nfreet = 100000;  */
/*    a_1.nstack = 1500;  */
/*    a_1.nhtab = 4000;  */
/*    a_1.npname = 5000;  */
/*    jaan_1.hill = 1500;  */
    a_1.jbytes = 4;
    a_1.ibytes = 4;
    a_1.bytes = 4;
    b_1.lunin = 5;
    b_1.lunut = 6;
    b_1.lunsys = 4;
    b_1.maxlun = 99;
    b_1.iobuff = 160;
    a_1.nbytes = 256;
    a_1.chdiv = 16777216;
    a_1.maxbig = 2147483647;
/*           =2**31-1 */
    a_1.maxint = a_1.maxbig;
    a_1.iresol = 8;
    a_1.ipower = 50;
/*   F2: FUZZ is the rounding nudge PRIFLO adds before its digit loop        */
/*   truncates, and it has to be half a unit in the last digit PRIFLO prints */
/*   -- IRESOL significant ones.  The value is right; what was wrong is that */
/*   PRIFLO evaluated the nudge in REAL, where 5E-8 is below half an ulp of  */
/*   1.0f and so vanished entirely.  See the note in PRIFLO.                 */
    a_1.fuzz = 5e-8f;
/* THE NEAREST 10**N LOWER THAN MAXBIG */
#ifdef FORTRAN_LIB
    r__1 = (real) a_1.maxbig;
    i__1 = (integer) r_lg10(&r__1) - 1;
    a_1.rmax = (real) pow_ii(&c__10, &i__1);
#else
    i__1 = (int) log10((double)a_1.maxbig) - 1;
    a_1.rmax = pow(10.0, (double) i__1);
#endif

/*             THE FOLLOWING VARIABLES BELONGS TO INIT1 BUT MAY NOT */
/*             BE CHANGED BY VARIOUS IMPLEMENTATIONS */
    b_1.nil = 1;
    a_1.nbmess = 40;
    a_1.maxmes = 40;
    a_1.nchtyp = 26;
    a_1.narea = 82;
/*               NAREA = THE LENGTH OF COMMON /B/ FROM ARG TO DREG(7) */
    a_1.nfreeb = a_1.natom + 1;
    b_1.lunins = b_1.lunin;
    b_1.lunuts = b_1.lunut;
    a_1.bignum = a_1.nfreet + a_1.natom;
    a_1.ismall = (a_1.maxint - a_1.bignum - 1) / 2;
    a_1.numadd = a_1.maxint - a_1.ismall;
    a_1.dpnp = a_1.npname - a_1.natom;
    a_1.dpname = a_1.dpnp - a_1.nfreet;
    a_1.bigmax = (real) a_1.maxbig;
/*                   NOW FOLLOW VARIABLE SETTINGS THAT */
/*                   ONLY HAVE TO BE DONE ONCE PER RUN. */
/* STACK */
    b_1.stack[0] = 17;
/* PNP */
    i__1 = a_1.natom;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L10: */
	b_1.pnp[i__ - 1] = 1;
    }
    a_1.garbs = 0;
    a_1.cgarbs = 0;
    a_1.agarbs = 0;
    a_1.ngarbs = 0;
    return 0;
} /* init1_ */

/* Subroutine */ int init2_(void)
{
    /* Format strings */
    static char fmt_5[] = "(1x,\002CANT'T OPEN 'SYSATOMS'\002)";

    /* System generated locals */
    integer i__1, i__2;
    olist o__1;
    cllist cl__1;

    /* Builtin functions */
    integer f_open(olist *), s_wsfe(cilist *), e_wsfe(void);
    /* Subroutine */ int s_stop(char *, ftnlen);
    integer f_clos(cllist *);

    /* Local variables */
    static integer icar, ieof;
#define args ((integer *)&b_1.arg)  /* ((integer *)&b_1) */
    extern /* Subroutine */ int mess_(integer *);
#define isys ((integer *)&b_1.subr0)  /*  ((integer *)&b_1 + 34)  */
#define isys2 ((integer *)&b_1.a000)  /*  ((integer *)&b_1 + 12)  */
    static integer i__;
    extern integer iread_(integer *);
    extern /* Subroutine */ int setcht_(integer *, integer *);
#define ich ((integer *)&chars_1.space)  /*  ((integer *)&chars_1)  */
    extern /* Subroutine */ int rda1_(integer *, integer *, integer *, 
	    integer *, integer *);

    /* Fortran I/O blocks */
    static cilist io___50 = { 0, 0, 0, fmt_5, 0 };


/*             ALL MACHINE INDEPENDENT INITIALIZATIONS ARE DONE HERE */
/*             INIT2 MAY BE REPLACED BY A CALL TO ROLLIN */

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    a_1.natomp = 0;
    b_1.ip = 1;
    b_1.jp = a_1.nstack + 1;
    a_1.jbp = 1;
    a_1.numbp = a_1.npname + 1;
    b_1.abup1 = 0;
    b_1.lmargr = 1;
    b_1.lmarg = 1;
    b_1.margr = 80;
    b_1.marg = 80;
    b_1.levell = 1000;
    b_1.levelp = 1000;
    b_1.maxpar = 3;
    b_1.itabwg = 8;
    b_1.middl = a_1.nstack / 10;
    b_1.unused = -1001;

/*      BELOW IS CODE THAT OPENS SYSATOMS AT RUNTIME SO YOU DON'T NEED */
/*      TO ASSIGN IT. */

#ifdef  FORTRAN_LIB
    o__1.oerr = 1;
    o__1.ounit = b_1.lunsys;
    o__1.ofnmlen = 8;
    o__1.ofnm = c_b98;
    o__1.orl = 0;
    o__1.osta = c_b5;
    o__1.oacc = 0;
    o__1.ofm = 0;
    o__1.oblnk = 0;
    i__1 = f_open(&o__1);
#else
    i__1 = f4_open(b_1.lunsys, c_b98, "r");
#endif
    if (i__1 != 0) {
	goto L3;
    }
    goto L4;
L3:
#ifdef FORTRAN_LIB
    io___50.ciunit = b_1.lunuts;
    s_wsfe(&io___50);
    e_wsfe();
    s_stop(c_b3, (ftnlen)0);
#else
    fprintf(stderr, "Can't open 'SYSATOMS'\n");
    exit(1);
#endif



/*             READ SYSTEM CHARACTERS */
L4:
    rda1_(&b_1.lunsys, ich, &c__1, &a_1.nchtyp, &ieof);
/*   E15: a truncated or mis-parsed SYSATOMS used to build a working-looking */
/*   but subtly wrong image -- a CRLF copy shifted the whole message table   */
/*   and interned three extra atoms, and -x still exited 0, so make would    */
/*   then build BASIC.IMG on top of it without a word.  Every read below is  */
/*   now checked, and system generation stops on the first one that fails.   */
    if (ieof != 1) {
	fprintf(stderr, "SYSATOMS ended while reading the character table.\n");
	exit(1);
    }



/* DEBUG      WRITE(LUNUTS,29)(ICH(IIII),IIII=1,26) */
/* DEBUG29    FORMAT(' ICH=',26A1) */
/*             READ  ()<>"'..T+-0123456789%^E# */
/*             IF YOU GOT THE BCD-CODED VERSION, YOU MUST REPLACE THE */
/*             CHARACTERS FOR PROCENT, LEFT-BRACKET, RIGHT-BRACKET BY */
/*             SOMETHING ELSE */

/*             CLEAR HTAB */
    i__1 = a_1.nhtab;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L30: */
	b_1.htab[i__ - 1] = b_1.unused;
    }

/*             CLEAR CAR AND CDR AND MAKE FREE LISTS */
    a_1.nfreep = b_1.nil;
    i__1 = a_1.nfreeb;
    i__2 = a_1.nfreet;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
/* *SETC*      CALL SETCAR(I,NIL) */
	carcdr_1.car[i__ - 1] = b_1.nil;
/* *SETC*      CALL SETCDR(I,NFREEP) */
	carcdr_1.cdr[i__ - 1] = a_1.nfreep;
/* L180: */
	a_1.nfreep = i__;
    }
/*             INITIALIZE CHTAB */
    i__2 = a_1.nbytes;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
/* L200: */
	carcdr_1.chtab[i__ - 1] = 10;
    }
/*             PUT CHARACTER TYPES IN CHTAB */
    i__2 = a_1.nchtyp;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
/* L220: */
	setcht_(&ich[i__ - 1], &i__);
    }
    i__2 = b_1.iobuff;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
	b_1.buff[i__ - 1] = chars_1.space;
	b_1.rdbuff[i__ - 1] = chars_1.space;
	b_1.prbuff[i__ - 1] = chars_1.space;
/* L225: */
	b_1.abuff[i__ - 1] = chars_1.space;
    }
    b_1.prtpos = 1;
    b_1.rdpos = 1000;
    b_1.cht = 1;

    b_1.nargs = 10;
    b_1.numgen = 0;
    for (i__ = 1; i__ <= 7 || i__ == 1; ++i__) {
/* L250: */
	b_1.dreg[i__ - 1] = b_1.nil;
    }
    b_1.iflg1 = b_1.nil;
    b_1.iflg2 = b_1.nil;
    i__2 = b_1.nargs;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
/* L260: */
	args[i__ - 1] = b_1.nil;
    }
/*             USE LISP READ FUNCTION TO READ LISTS OF FUNCTION NAMES */
/*             FROM LUNSYS THUS CREATING ATOMS FOR THE SYS-FUNCTIONS */

/*             THE INTERVALS SUBR0 - FSUBR ARE EQUIVALENCE TO ISYS */

/*             SUBR0 = LAST FUNCTION WITH 0 ARGS */
/*             SUBR11= LAST FUNCTION WITH 1 NUMERICAL ARG */
/*             SUBR1 = LAST FUNCTION WITH 1 ARG (MAY NOT BE NUM ARG) */
/*             SUBR2 = LAST FUNCTION WITH 2 ARGS */
/*             SUBR3 = LAST FUNCTION WITH 3 ARGS */
/*             SUBR  = LAST FUNCTION WITH N ARGS */
/*             FSUBR= LAST FSUBR */
    b_1.lunin = b_1.lunsys;
    sysgen = 1;
    for (i__ = 1; i__ <= 7 || i__ == 1; ++i__) {
	icar = iread_(&c__0);
/*   SHIFT REACTS TO END-OF-FILE ON LUNSYS BY SWITCHING THE READER BACK TO */
/*   LUNINS, SO A SHORT SYSATOMS QUIETLY CARRIES ON READING THE BUILD       */
/*   SCRIPT FROM STANDARD INPUT.  THAT SWITCH IS THE PRECISE SYMPTOM.       */
	if (icar == b_1.nil || b_1.lunin != b_1.lunsys) {
	    fprintf(stderr, "SYSATOMS ended while reading SUBR group %d.\n",
		    (int) i__);
	    exit(1);
	}
	isys[i__ - 1] = a_1.natomp;
/* DEBUG      WRITE(LUNUTS,500)NATOMP */
/* DEBUG500   FORMAT(' NATOMP =',I4) */
/* DEBUG      WRITE(LUNUTS,501)(PNAME(IIII),IIII=1,20) */
/* DEBUG501   FORMAT(4(' PNAME ',5A5,/)) */
/* L270: */
    }
/*             DEFINE SOME ATOM-INDEX SEPARATELY */
    for (i__ = 1; i__ <= 22 || i__ == 1; ++i__) {
/* L275: */
	isys2[i__ - 1] = iread_(&c__0);
	if (isys2[i__ - 1] == b_1.nil || b_1.lunin != b_1.lunsys) {
	    fprintf(stderr, "SYSATOMS ended while reading system atom %d.\n",
		    (int) i__);
	    exit(1);
	}
    }
    sysgen = 0;
    b_1.lunin = b_1.lunins;
/*                                      SET CAR OF ATOMS */
    i__2 = b_1.nil;
    i__1 = a_1.natomp;
    for (i__ = i__2; i__ <= i__1 || i__ == i__2; ++i__) {
/* *SETC*280      CALL SETCAR(I, UNBOUN) */
/* L280: */
	carcdr_1.car[i__ - 1] = b_1.unboun;
    }
/* *SETC*      CALL SETCAR(NIL,NIL) */
    carcdr_1.car[b_1.nil - 1] = b_1.nil;
/* *SETC*      CALL SETCAR(T,T) */
    carcdr_1.car[b_1.t - 1] = b_1.t;
/*             INITIALIZE MESS (HAVE MESS TO READ MESSAGES FROM LUNSYS) */
    if (mess_(&c__0) != 0) {
	fprintf(stderr, "SYSATOMS: the system message table is short of "
			"%d lines.\n", (int) a_1.maxmes);
	exit(1);
    }
#ifdef FORTRAN_LIB
    cl__1.cerr = 0;
    cl__1.cunit = b_1.lunsys;
    cl__1.csta = 0;
    f_clos(&cl__1);
#else
    f4_close(b_1.lunsys);
#endif
    return 0;
} /* init2_ */

#undef ich
#undef isys2
#undef isys
#undef args


integer rollin_(integer *lun)
{
    /* System generated locals */
    integer ret_val, i__1, i__2;
    static integer equiv_6[15];

    /* Local variables */
#define area  ((integer *)&b_1.arg)  /* ((integer *)&b_1) */
#define cinf (equiv_6)
#define acom  ((integer *)&a_1.narea)  /* ((integer *)&a_1)  */
#define bcom  ((integer *) &chars_1.space)  /*  ((integer *)&chars_1)  */
#define jbpo (equiv_6 + 10)
    extern /* Subroutine */ int move_(integer *, integer *, integer *,
	    integer *, integer *, integer *);
    static integer i__;
    extern /* Subroutine */ int dmpin_(integer *, integer *, integer *,
	    integer *);
    static integer idiff1, idiff2, idiff3, bigold, natomo, trail[2], j;
    extern /* Subroutine */ int dmpin2_(integer *, integer *, integer *, 
	    integer *);
#define jpname  ((integer *) b_1.pname)   /*  ((integer *)&b_1 + 1122)   */
#define natopo (equiv_6 + 8)
#define nfrepo (equiv_6 + 9)
#define numbpo (equiv_6 + 11)
#define nfreto (equiv_6 + 12)
#define numado (equiv_6 + 13)
#define npnamo (equiv_6 + 14)
    static integer inreal;
    extern /* Subroutine */ int rehash_(void);
    static integer max__;
    extern /* Subroutine */ int rew_(integer *);
    integer ierr;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    inreal = a_1.bytes / a_1.jbytes;
/*             A SHORT READ HERE MEANS THE FILE IS NOT AN IMAGE AT ALL */
    if (dmpin_(lun, cinf, &c__1, &c__15) != 0) {
	goto L90;
    }
/*             CHECK IF ROLLIN POSSIBLE */
    for (i__ = 1; i__ <= 8 || i__ == 1; ++i__) {
	if (cinf[i__ - 1] != acom[i__ - 1]) {
	    goto L90;
	}
/* L1: */
    }
/*   P25: THE SIGNS FIRST -- THE SIZE TESTS BELOW SUBTRACT THESE, AND A      */
/*   NEGATIVE ONE OVERFLOWED THE SUBTRACTION BEFORE THE OLD "< 1" TEST,      */
/*   WHICH STOOD AFTER THEM, WAS REACHED.                                    */
    if (*natopo < 1 || *nfrepo < 1 || *jbpo < 1 || *numbpo < 1 ||
	    *nfreto < 1 || *npnamo < 1) {
	goto L90;
    }
/*   P25: NUMADD OF THE SAVING SYSTEM, FROM WHICH EVERY SMALL INTEGER IS     */
/*   RELOCATED.  NUMADD = MAXINT - (MAXINT - NFREET - NATOM - 1) / 2, AND    */
/*   THAT SYSTEM'S NATOM WAS AT LEAST ITS NATOMP AND AT MOST THE 200 000 000 */
/*   MAIN ALLOWS, WHICH BOUNDS IT ON BOTH SIDES.                             */
    if (*nfreto > a_1.maxint - 200000000 - 1
	    || *numado < a_1.maxint - (a_1.maxint - *nfreto - *natopo - 1) / 2
	    || *numado > a_1.maxint - (a_1.maxint - *nfreto - 200000000 - 1) / 2) {
	goto L90;
    }
/*               ATOM SPACE */
    if (*natopo + 1 >= a_1.natom) {
	goto L90;
    }
/*               PRINT NAMES AND FLOATING NUMBERS */
    if ((*jbpo - 2) / a_1.bytes + 2 + *npnamo - *numbpo >= a_1.npname) {
	goto L90;
    }
/*   P22: ... AND THE FLOATS MUST BE ADDRESSABLE.  A FLOAT POINTER IS        */
/*   NFREET + ITS SLOT, AND THE POINTER RANGE FOR FLOATS IS (NFREET, BIGNUM] */
/*   WITH BIGNUM = NFREET + NATOM, SO A SYSTEM HOLDS AT MOST NATOM - 3 OF    */
/*   THEM HOWEVER LARGE -P IS (MKREAL'S OWN LIMIT).  AN IMAGE SAVED UNDER A  */
/*   BIGGER -A CAN HOLD MORE THAN THAT; IT USED TO LOAD, WITH THE EXCESS     */
/*   RELOCATED INTO THE CONS-CELL RANGE -- (CAR FL) WAS A PIECE OF SOME      */
/*   FUNCTION BODY -- AND A NEGATIVE BIGNUM COUNT IN THE BANNER.  THE COUNT  */
/*   IS OF SLOTS IN USE; ROLLOUT DOES NOT COMPACT FLOATS, SO IT CAN INCLUDE  */
/*   GARBAGE, AND REFUSING IS THE SAFE SIDE.                                 */
    if (*npnamo - *numbpo + 1 > a_1.natom - 3) {
	goto L90;
    }
/*               FREE STORAGE */
    if (*nfreto - *nfrepo >= a_1.nfreet - a_1.nfreeb) {
	goto L90;
    }
/*   I6: ROLLIN CHECKED THE FIFTEEN HEADER WORDS FOR AGREEMENT AND SIZE AND */
/*   THEN TRUSTED EVERY POINTER THE FILE CARRIED.  THESE SEVEN DESCRIBE THE  */
/*   TABLES THAT FOLLOW *AND ARE USED AS SUBSCRIPTS WHILE READING THEM*, SO  */
/*   THEY MUST BE CHECKED HERE, WHERE L90 STILL MEANS "NOTHING WAS TOUCHED". */
/*   ONE FLIPPED BYTE IN BASIC.IMG USED TO BE ENOUGH FOR A SIGSEGV -- FIVE   */
/*   OF 317 SINGLE-BYTE CORRUPTIONS DID IT.  ROLLIN IS ALSO CALLABLE FROM    */
/*   LISP ON ANY UNIT, AND A SYSOUT ONTO A FULL DISK LEAVES EXACTLY THE KIND */
/*   OF HALF-VALID FILE THIS COULD NOT SURVIVE.                              */
    if (*nfrepo > *nfreto || *natopo >= *nfreto || *numbpo > *npnamo + 1) {
	goto L90;
    }
/*               PRINT NAMES MUST STOP BELOW THE NUMBER AREA */
    if (*jbpo - 1 > a_1.bytes * (*numbpo - 1)) {
	goto L90;
    }
/*               ROLLIN POSSIBLE, MOVE POINTERS AND READ. */
    idiff1 = a_1.nfreet - *nfreto;
    idiff2 = a_1.numadd - *numado;
    a_1.natomp = *natopo;
    a_1.nfreep = *nfrepo + idiff1;
    a_1.jbp = *jbpo;
    a_1.numbp = *numbpo + a_1.npname - *npnamo;
    ierr = 0;
    i__1 = a_1.nbmess / a_1.ibytes * a_1.maxmes;
    ierr |= dmpin_(lun, b_1.imess, &c__1, &i__1);
/*   P25: I6 CHECKED THE TABLES AND LEFT THE REGISTER AREA -- THE FIRST      */
/*   NAREA WORDS OF /B/: THE REGISTERS, THE SYSTEM ATOMS, THE UNITS, MARGINS */
/*   AND FLAGS -- TRUSTED.  A DAMAGED ONE WAS A WILD READ OR A HANG A LITTLE */
/*   LATER (T OUT OF RANGE SENT GARB PAST THE ATOM TABLE, IOBUFF OR A MARGIN */
/*   SENT THE PRINTER PAST ITS BUFFER).  WHAT THIS BUILD FIXES AT START-UP   */
/*   MUST COME BACK UNCHANGED; AN ATOM MUST BE AN ATOM; A POSITION MUST BE   */
/*   IN ITS BUFFER.  THE REGISTERS THEMSELVES ARE CLEARED: THE IMAGE STARTS  */
/*   WITH A RESET, WHICH CLEARS THEM ANYWAY, AND UNTIL THEN THEY ARE ROOTS.  */
    {
	integer k, *sa;
	ierr |= dmpin_(lun, area, &c__1, &a_1.narea);
	if (ierr == 0) {
/*                                      THE VALUES INIT1 GIVES THEM; AT     */
/*                                      START-UP ROLLIN RUNS BEFORE INIT1,  */
/*                                      SO THERE IS NOTHING TO COMPARE WITH */
	    if (b_1.nargs != 10 || b_1.nil != 1
		    || b_1.iobuff != (integer) (sizeof b_1.abuff / sizeof b_1.abuff[0])
		    || b_1.maxlun != 99
		    || b_1.lunsys != 4 || b_1.lunins != 5 || b_1.lunuts != 6
		    || b_1.maxpar != 3 || b_1.itabwg != 8) {
		goto L96;
	    }
/*                                      A000 ... FSUBR ARE ATOMS */
	    for (sa = &b_1.a000; sa <= &b_1.fsubr; ++sa) {
		if (*sa < 1 || *sa > a_1.natomp) {
		    goto L96;
		}
	    }
	    if (b_1.subr0 > b_1.subr11 || b_1.subr11 > b_1.subr1
		    || b_1.subr1 > b_1.subr2 || b_1.subr2 > b_1.subr3
		    || b_1.subr3 > b_1.subr || b_1.subr > b_1.fsubr) {
		goto L96;
	    }
	    if (b_1.lunin < 1 || b_1.lunin > b_1.maxlun
		    || b_1.lunut < 1 || b_1.lunut > b_1.maxlun
		    || b_1.rdpos < 1
		    || b_1.lmargr < 1 || b_1.lmargr > b_1.margr
		    || b_1.margr > b_1.iobuff
		    || b_1.lmarg < 1 || b_1.lmarg > b_1.marg
		    || b_1.marg > b_1.iobuff - 20
		    || b_1.prtpos < 1 || b_1.prtpos > b_1.iobuff
		    || b_1.levell < 1 || b_1.levelp < 1
		    || b_1.abup1 < 0 || b_1.abup1 > b_1.iobuff
		    || b_1.numgen < 0) {
		goto L96;
	    }
	    for (k = 0; k < 7; ++k) {
		if (b_1.dreg[k] != b_1.nil && b_1.dreg[k] != b_1.t) {
		    goto L96;
		}
	    }
	    for (k = 0; k < b_1.nargs; ++k) {
		area[k] = b_1.nil;
	    }
	}
    }
/*                                      STACK IS USED PRIOR TO RESET. */
    b_1.ip = 1;
    b_1.jp = a_1.nstack + 1;
    i__1 = (a_1.jbp - 2) / a_1.jbytes + 1;
    ierr |= dmpin2_(lun, jpname, &c__1, &i__1);
    i__1 = (a_1.numbp - 1) * inreal + 1;
    i__2 = a_1.npname * inreal;
    ierr |= dmpin2_(lun, jpname, &i__1, &i__2);
    i__1 = a_1.natomp + 1;
    ierr |= dmpin2_(lun, b_1.pnp, &c__1, &i__1);
/* *SETC*      CALL  DMPIN2(LUN,CARCDR,NIL,NATOMP) */
    ierr |= dmpin2_(lun, carcdr_1.car, &b_1.nil, &a_1.natomp);
/* *SETC*C */
    ierr |= dmpin2_(lun, carcdr_1.cdr, &b_1.nil, &a_1.natomp);
/* *SETC*      CALL  DMPIN2(LUN,CARCDR,NFREEP+1,NFREET) */
    i__1 = a_1.nfreep + 1;
    ierr |= dmpin2_(lun, carcdr_1.car, &i__1, &a_1.nfreet);
/* *SETC*C */
    i__1 = a_1.nfreep + 1;
    ierr |= dmpin2_(lun, carcdr_1.cdr, &i__1, &a_1.nfreet);
    ierr |= dmpin_(lun, bcom, &c__1, &a_1.nchtyp);
    ierr |= dmpin2_(lun, carcdr_1.chtab, &c__1, &a_1.nbytes);
/*             THE FILE ENDED EARLY.  EVERY CHECK THAT CAN REJECT AN IMAGE */
/*             WITHOUT TOUCHING ANYTHING HAS ALREADY RUN AND RETURNED NIL VIA */
/*             L90; BY THIS POINT THE ATOMS, CELLS AND PRINT NAMES HAVE BEEN */
/*             PARTLY OVERWRITTEN, SO THERE IS NO CONSISTENT STATE TO RETURN */
/*             TO -- NOT FOR MAIN, AND NOT FOR A LISP-LEVEL (ROLLIN N). */
    if (ierr != 0) {
	fprintf(stderr, "Image file is truncated or unreadable; the "
			"interpreter state is now incomplete.  Stopping.\n");
	exit(1);
    }
/*   I6: NOW THE TABLES THEMSELVES.  PNP IS THE BYTE INDEX OF EACH ATOM'S    */
/*   PRINT NAME; REHASH READS PNAME THROUGH IT AND MOVE RELOCATES THROUGH IT,*/
/*   SO IT HAS TO BE NON-DECREASING AND INSIDE THE PRINT-NAME AREA.  CAR AND */
/*   CDR HOLD LISP POINTERS -- AN ATOM, A CELL OR A NUMBER ENCODING -- AND   */
/*   ARE NEVER ZERO OR NEGATIVE OUTSIDE A COLLECTION.  (THE COLLECTOR'S MARK */
/*   BIT IS A SIGN ON PNP, HENCE THE ABS: ROLLOUT COLLECTS FIRST, SO A       */
/*   WELL-FORMED IMAGE HAS NONE LEFT, BUT ACCEPTING THEM COSTS NOTHING.)     */
/*   UNLIKE THE HEADER TESTS ABOVE, THIS ONE RUNS AFTER THE TABLES HAVE BEEN */
/*   READ INTO PLACE, SO THERE IS NO CONSISTENT STATE TO RETURN TO -- THE    */
/*   TRUNCATION CASE JUST ABOVE HAS THE SAME PROBLEM AND THE SAME ANSWER.    */
    j = 0;
    i__1 = a_1.natomp + 1;
    for (i__ = 1; i__ <= i__1; ++i__) {
	i__2 = b_1.pnp[i__ - 1];
	i__2 = abs(i__2);
	if (i__2 < 1 || i__2 > a_1.jbp || i__2 < j) {
	    goto L95;
	}
	j = i__2;
    }
    i__1 = a_1.natomp;
    for (i__ = b_1.nil; i__ <= i__1; ++i__) {
	if (carcdr_1.car[i__ - 1] < 1 || carcdr_1.cdr[i__ - 1] < 1) {
	    goto L95;
	}
    }
    i__1 = a_1.nfreet;
    for (i__ = a_1.nfreep + 1; i__ <= i__1; ++i__) {
	if (carcdr_1.car[i__ - 1] < 1 || carcdr_1.cdr[i__ - 1] < 1) {
	    goto L95;
	}
    }
/*             OPTIONAL TRAILER: NATOM AS IT WAS AT ROLLOUT TIME.  IMAGES */
/*             WRITTEN BEFORE THIS EXISTED SIMPLY END HERE, WHICH IS WHY IT */
/*             IS PROBED SEPARATELY FROM IERR AND WHY A SHORT READ IS NOT AN */
/*             ERROR.  SEE THE BIGOLD DERIVATION BELOW FOR WHY IT IS WANTED. */
    natomo = 0;
    if (dmpin_(lun, trail, &c__1, &c__2) == 0 && trail[0] == ROLLMAGIC) {
	natomo = trail[1];
    }

/*             CHECK IF WE NEED TO MOVE POINTERS */

/*             BIGOLD = NFRETO + NATOM-AT-ROLLOUT IS THE TOP OF THE FLOAT */
/*             REGION AND THE BOTTOM OF THE SMALL-INTEGER ONE, AND BOTH */
/*             RELOCATIONS ARE MEASURED FROM IT.  THE HEADER DOES NOT CARRY */
/*             NATOM, BUT IT CARRIES NUMADO, AND */

/*                  NUMADD = MAXINT - (MAXINT - BIGNUM - 1)/2 */

/*             INVERTS TO  2*NUMADO - MAXINT - 1 = BIGNUM_OLD + (BIGNUM_OLD */
/*             MOD 2) -- EXACT AS A BOUNDARY (THE EXTRA INDEX, WHEN THERE IS */
/*             ONE, ENCODES NOTHING), BUT ONE TOO HIGH AS A SHIFT WHENEVER */
/*             BIGNUM_OLD WAS ODD.  THE TRAILER SETTLES THAT BIT OUTRIGHT; */
/*             WITHOUT IT, ASSUMING NATOM IS UNCHANGED SETTLES IT FOR EVERY */
/*             RELOAD THAT DOES NOT PASS A DIFFERENT -A. */
    bigold = *numado - a_1.maxint + *numado - 1;
    if (natomo <= 0) {
	natomo = a_1.natom;
    }
    if (*nfreto + natomo == bigold - 1) {
	--bigold;
    }
    idiff3 = a_1.bignum - bigold;
    if (idiff1 != 0 || idiff2 != 0 || idiff3 != 0) {
	move_(nfrepo, nfreto, &bigold, numado, &idiff1, &idiff3);
    }

/*     MAKE FREE LIST */

/* L30: */
    max__ = a_1.nfreep;
    a_1.nfreep = b_1.nil;
    i__1 = a_1.nfreeb;
    i__2 = max__;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
/* *SETC*      CALL SETCAR(I,NIL) */
	carcdr_1.car[i__ - 1] = b_1.nil;
/* *SETC*      CALL SETCDR(I,NFREEP) */
	carcdr_1.cdr[i__ - 1] = a_1.nfreep;
/* L35: */
	a_1.nfreep = i__;
    }

/*             REHASH THE ATOMS */

    rehash_();

/*               CLEAR BUFFERS */
    i__2 = b_1.iobuff;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
	b_1.abuff[i__ - 1] = chars_1.space;
	b_1.buff[i__ - 1] = chars_1.space;
	b_1.rdbuff[i__ - 1] = chars_1.space;
	b_1.prbuff[i__ - 1] = chars_1.space;
/* L60: */
    }
    b_1.prtpos = 1;
    b_1.rdpos = 1000;
    b_1.cht = 1;
    b_1.abup1 = 0;
    ret_val = *lun + a_1.numadd;
    goto L91;
/*             REJECTED.  ALL THE JUMPS TO L90 HAPPEN BEFORE ANY GLOBAL STATE */
/*             IS MODIFIED, SO A NIL RETURN MEANS "NOTHING WAS TOUCHED" AND IT */
/*             IS SAFE FOR A LISP-LEVEL (ROLLIN N) TO CARRY ON. */
L90:
    ret_val = b_1.nil;
L91:
    rew_(lun);
    return ret_val;
/*   I6: A TABLE THAT DOES NOT DESCRIBE A LISP SYSTEM.  SEE THE NOTE ABOVE. */
L95:
    fprintf(stderr, "Image file is corrupt (bad atom or cell table); the "
		    "interpreter state is now incomplete.  Stopping.\n");
    exit(1);
/*   P25: THE REGISTER AREA DOES NOT DESCRIBE THIS SYSTEM.                   */
L96:
    fprintf(stderr, "Image file is corrupt (bad register area); the "
		    "interpreter state is now incomplete.  Stopping.\n");
    exit(1);
} /* rollin_ */

#undef npnamo
#undef numado
#undef nfreto
#undef numbpo
#undef nfrepo
#undef natopo
#undef jpname
#undef jbpo
#undef bcom
#undef acom
#undef cinf
#undef area


/* Subroutine */ int rollou_(integer *lun)
{
    /* System generated locals */
    integer i__1, i__2;

    /* Local variables */
#define area  ((integer *)&b_1.arg)  /* ((integer *)&b_1)  */
    extern integer garb_(integer *);
#define cinf  ((integer *)&a_1.narea)  /* ((integer *)&a_1)  */
#define bcom  ((integer *) &chars_1.space)  /*  ((integer *)&chars_1)  */
    static integer i__;
    extern /* Subroutine */ int dmpou2_(integer *, integer *, integer *, 
	    integer *);
#define jpname  ((integer *) b_1.pname)   /* ((integer *)&b_1 + 1122)  */
    static integer inreal, trail[2];
    extern /* Subroutine */ int dmpout_(integer *, integer *, integer *,
	    integer *), rew_(integer *);

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    inreal = a_1.bytes / a_1.jbytes;
/*             CALL COMPACTING GBC */
    i__ = garb_(&c__1);
    f4_clrerr(*lun);
    dmpout_(lun, cinf, &c__1, &c__15);
    i__1 = a_1.nbmess / a_1.ibytes * a_1.maxmes;
    dmpout_(lun, b_1.imess, &c__1, &i__1);
    dmpout_(lun, area, &c__1, &a_1.narea);
    i__1 = (a_1.jbp - 2) / a_1.jbytes + 1;
    dmpou2_(lun, jpname, &c__1, &i__1);
    i__1 = (a_1.numbp - 1) * inreal + 1;
    i__2 = a_1.npname * inreal;
    dmpou2_(lun, jpname, &i__1, &i__2);
    i__1 = a_1.natomp + 1;
    dmpou2_(lun, b_1.pnp, &c__1, &i__1);
/* *SETC*      CALL DMPOU2(LUN,CARCDR,NIL,NATOMP) */
    dmpou2_(lun, carcdr_1.car, &b_1.nil, &a_1.natomp);
/* *SETC*C */
    dmpou2_(lun, carcdr_1.cdr, &b_1.nil, &a_1.natomp);
/* *SETC*      CALL DMPOU2(LUN,CARCDR,NFREEP+1,NFREET) */
    i__1 = a_1.nfreep + 1;
    dmpou2_(lun, carcdr_1.car, &i__1, &a_1.nfreet);
/* *SETC*C */
    i__1 = a_1.nfreep + 1;
    dmpou2_(lun, carcdr_1.cdr, &i__1, &a_1.nfreet);
    dmpout_(lun, bcom, &c__1, &a_1.nchtyp);
    dmpou2_(lun, carcdr_1.chtab, &c__1, &a_1.nbytes);
/*             TRAILER: NATOM, SO THAT ROLLIN CAN RECOVER BIGNUM EXACTLY. */
    trail[0] = ROLLMAGIC;
    trail[1] = a_1.natom;
    dmpout_(lun, trail, &c__1, &c__2);
/*   N45: SAY WHETHER THE IMAGE WAS WRITTEN; REW_ CLEARS THE ERROR FLAG.    */
    i__ = f4_wrerr(*lun);
    rew_(lun);
    return i__;
} /* rollou_ */

#undef jpname
#undef bcom
#undef cinf
#undef area


/*             THE THREE REGIONS ABOVE THE ATOM INDICES, AND WHAT EACH ONE */
/*             HAS TO BE SHIFTED BY WHEN AN IMAGE IS RELOADED INTO A */
/*             DIFFERENTLY SIZED SYSTEM: */

/*               CONS CELLS  (NFREPO, NFRETO]  + IDIFF1 = NFREET - NFRETO */
/*               FLOATS      (NFRETO, BIGOLD]  + IDIFF3 = BIGNUM - BIGOLD */
/*               SMALL INTS  (BIGOLD, MAXINT]  RE-ENCODED AROUND NUMADD */

/*             THE ORIGINAL CODE MADE TWO PASSES, BOTH WITH RANGES DERIVED */
/*             FROM THE *NEW* BIGNUM, AND SHIFTED THE FLOATS BY THE CELL */
/*             OFFSET.  THAT IS RIGHT ONLY WHILE NATOM IS UNCHANGED: A */
/*             DIFFERENT -A MOVED EVERY FLOAT TO THE WRONG PRINT-NAME SLOT, */
/*             AND A DIFFERENT -C LEFT THE MOST NEGATIVE SMALL INTEGERS */
/*             BEHIND, WHERE THEY READ BACK AS CONS CELLS.  ONE PASS THAT */
/*             CLASSIFIES A VALUE BEFORE TOUCHING IT CANNOT RELOCATE */
/*             ANYTHING TWICE, WHATEVER THE THREE SHIFTS ARE. */

static integer reloc_(integer v, integer nfrepo, integer nfreto,
	integer bigold, integer numado, integer idiff1, integer idiff3)
{
    integer n;

    if (v > bigold) {
/*                                      SMALL INTEGER.  DECODE WITH THE OLD */
/*                                      NUMADD AND RE-ENCODE WITH THE NEW; A */
/*                                      VALUE THE NEW SYSTEM CANNOT HOLD */
/*                                      SATURATES INSTEAD OF WRAPPING. */
	n = v - numado;
	if (n > a_1.ismall) {
	    n = a_1.ismall;
	}
	if (n < -a_1.ismall) {
	    n = -a_1.ismall;
	}
	return n + a_1.numadd;
    }
    if (v > nfreto) {
	return v + idiff3;
    }
    if (v > nfrepo) {
	return v + idiff1;
    }
/*                                      NIL, AN ATOM, OR A FREE CELL THAT */
/*                                      WAS NOT WRITTEN OUT: UNCHANGED. */
    return v;
} /* reloc_ */

/* Subroutine */ int move_(integer *nfrepo, integer *nfreto, integer *bigold,
	integer *numado, integer *idiff1, integer *idiff3)
{
    /* System generated locals */
    integer i__1, i__2;

    /* Local variables */
#define args  ((integer *)&b_1.arg)  /* ((integer *)&b_1)  */
#define jpname ((integer *) b_1.pname)   /*  ((integer *)&b_1 + 1122)  */
    extern /* Subroutine */ int arrutl_(integer *, integer *, integer *,
	    integer *, integer *);
    static integer i__, j, i1, i2, ind1, len;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */

/*             USED BY ROLLIN TO RELOCATE EVERY STORED LISP VALUE. */
    i1 = b_1.nil;
    i2 = a_1.natomp;
    for (j = 1; j <= 2 || j == 1; ++j) {
	i__1 = i1;
	i__2 = i2;
	for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
/* *SETC*      CALL SETCAR(I, RELOC(CAR(I))) */
	    carcdr_1.car[i__ - 1] = reloc_(carcdr_1.car[i__ - 1], *nfrepo,
		    *nfreto, *bigold, *numado, *idiff1, *idiff3);
/* *SETC*      CALL SETCDR(I, RELOC(CDR(I))) */
	    carcdr_1.cdr[i__ - 1] = reloc_(carcdr_1.cdr[i__ - 1], *nfrepo,
		    *nfreto, *bigold, *numado, *idiff1, *idiff3);
/* L10: */
	}
	i1 = a_1.nfreep;
/* L20: */
	i2 = a_1.nfreet;
    }
/*             AN ARRAY KEEPS ITS POINTER PART IN PNAME, NOT IN CAR/CDR, AND */
/*             THOSE SLOTS HOLD ORDINARY LISP VALUES -- CONS POINTERS, ATOMS */
/*             AND SMALL-INTEGER ENCODINGS.  THEY NEED EXACTLY THE SAME */
/*             RELOCATION; GARB DOES IT IN STEP 6 (LABEL 622 ABOVE). */
    i__2 = a_1.natomp;
    for (i__ = b_1.nil; i__ <= i__2; ++i__) {
	if (carcdr_1.car[i__ - 1] != b_1.array) {
	    continue;
	}
	ind1 = 0;
	len = 0;
/*                                      ARRUTL RETURNS WITHOUT STORING IF */
/*                                      IBREAK IS SET, SO DO NOT LET A STALE */
/*                                      IND1/LEN DRIVE THE LOOP BELOW */
	arrutl_(&i__, &c__3, &c__1, &ind1, &len);
	for (; len >= 1; --len, ++ind1) {
	    jpname[ind1 - 1] = reloc_(jpname[ind1 - 1], *nfrepo, *nfreto,
		    *bigold, *numado, *idiff1, *idiff3);
	}
    }
    i__2 = b_1.nargs;
    for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
	args[i__ - 1] = reloc_(args[i__ - 1], *nfrepo, *nfreto, *bigold,
		*numado, *idiff1, *idiff3);
/* L50: */
    }
    return 0;
} /* move_ */

#undef jpname
#undef args


/*  N7: M2 MADE PRINTING FOR READ-BACK FAIL RATHER THAN TRUNCATE, BUT THE
    LIMITS THAT DECIDED FAILURE WERE DISPLAY LIMITS: MAKEFILE'S PRINTLENGTH
    OF 10 000 REFUSED A 15 000-ELEMENT LIST, AND THE 100 000-NODE BUDGET
    REFUSED 600 REFERENCES TO ONE 200-ELEMENT LIST -- AND CALLED IT
    (PRINTLENGTH 100000).  THOSE LIMITS EXIST TO STOP A CYCLE, SO LOOK FOR
    ONE DIRECTLY.  AN ITERATIVE DEPTH-FIRST WALK OVER CAR AND CDR WITH THREE
    COLOURS (0 UNSEEN, 1 ON THE CURRENT PATH, 2 DONE), TWO BITS PER CELL;
    MEETING A CELL ON THE CURRENT PATH IS A CYCLE.  NOTHING HERE ALLOCATES
    LISP STORAGE, SO NO COLLECTION CAN MOVE A CELL UNDER IT.  THE COLOURS OF
    EVERY CELL VISITED ARE CLEARED BEFORE RETURNING.
    RETURNS 0 = ACYCLIC, 1 = CYCLIC, -1 = COULD NOT TELL (OUT OF MEMORY).  */

static int prcyc_(integer root)
{
    typedef struct { integer n, ph; } prcfr;
    static unsigned char *col = NULL;
    static size_t ncol = 0;
    static prcfr *stk = NULL;
    static size_t nstk = 0;
    static integer *vis = NULL;
    static size_t nvis = 0;
    size_t sp, nv, k, need;
    integer n, c;
    int ret = 0;

#define PRC_GET(i) ((col[(size_t) (i) >> 2] >> (((i) & 3) << 1)) & 3)
#define PRC_SET(i, v) (col[(size_t) (i) >> 2] = (unsigned char) \
	((col[(size_t) (i) >> 2] & ~(3 << (((i) & 3) << 1))) \
	 | ((v) << (((i) & 3) << 1))))
#define PRC_CELL(i) ((i) > a_1.natom && (i) <= a_1.nfreet)

    need = ((size_t) a_1.nfreet >> 2) + 1;
    if (ncol < need) {
	unsigned char *p = (unsigned char *) calloc(need, 1);
	if (p == NULL) {
	    return -1;
	}
	free(col);
	col = p;
	ncol = need;
    }
    if (nstk == 0) {
	stk = (prcfr *) malloc(1024 * sizeof *stk);
	vis = (integer *) malloc(1024 * sizeof *vis);
	if (stk == NULL || vis == NULL) {
	    free(stk);
	    free(vis);
	    stk = NULL;
	    vis = NULL;
	    return -1;
	}
	nstk = nvis = 1024;
    }
    sp = 0;
    nv = 0;
    stk[sp].n = root;
    stk[sp].ph = 0;
    ++sp;
    while (sp > 0) {
	prcfr *f = &stk[sp - 1];
	n = f->n;
	if (f->ph == 0) {
	    c = PRC_GET(n);
	    if (c == 1) {
		ret = 1;
		break;
	    }
	    if (c == 2) {
		--sp;
		continue;
	    }
	    if (nv == nvis) {
		integer *p = (integer *) realloc(vis, 2 * nvis * sizeof *vis);
		if (p == NULL) {
		    ret = -1;
		    break;
		}
		vis = p;
		nvis *= 2;
	    }
	    vis[nv++] = n;
	    PRC_SET(n, 1);
	    f->ph = 1;
	    c = carcdr_1.car[n - 1];
	} else if (f->ph == 1) {
	    f->ph = 2;
	    c = carcdr_1.cdr[n - 1];
	} else {
	    PRC_SET(n, 2);
	    --sp;
	    continue;
	}
	if (! PRC_CELL(c)) {
	    continue;
	}
	if (sp == nstk) {
	    prcfr *p = (prcfr *) realloc(stk, 2 * nstk * sizeof *stk);
	    if (p == NULL) {
		ret = -1;
		break;
	    }
	    stk = p;
	    nstk *= 2;
	}
	stk[sp].n = c;
	stk[sp].ph = 0;
	++sp;
    }
    for (k = 0; k < nv; ++k) {
	PRC_SET(vis[k], 0);
    }
#undef PRC_GET
#undef PRC_SET
#undef PRC_CELL
    return ret;
}

/* Subroutine */ int prin1_(integer *s)
{
    /* System generated locals */
    integer i__1;

    /* Local variables */
    static integer ccol, idiv, retc, iret, retu;
    extern /* Subroutine */ int apop2_(integer *, integer *), apop3_(integer *
	    , integer *, integer *);
    static integer i__, x, y, glnkw, gllev, jpold, jpcom, jpsav, x2;
    extern /* Subroutine */ int apush2_(integer *, integer *), apush3_(
	    integer *, integer *, integer *);
    static integer ic, li, gllbef, xx, glcoun, levelm;
    extern /* Subroutine */ int terpri_(void);
    static integer ldepth, lprbrk, llmarg, glnode, glbudg;
    static integer enc1, enc2;
    static logical acyc;
    extern /* Subroutine */ int prinat_(integer *, integer *, integer *);
    extern integer get_(integer *, integer *);

/* ----- */

/*     THE GENERAL PRINT ROUTINE */

/* ----- */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */

/* --------------------------------------MAIN ENTRY */
    x = *s;
    f4_prfail = 0;
/*   N4: THE A-STACK IS A GC ROOT, AND GARB'S STEP 6 RELOCATES IT BY NUMERIC */
/*   RANGE.  PRIN1 CAN BE ENTERED FROM CONCAT/PACK/UNPACK, WHOSE TERPRI CALLS */
/*   MATOM AND SO CAN COLLECT, AND A SAVED IP OF 1016 CAME BACK AS 916 WHEN   */
/*   ATOMS MOVED.  EVERY RAW INTEGER PRIN1 KEEPS ON THE A-STACK -- IP AND     */
/*   LMARG HERE, LI, LPRBRK AND LLMARG AT PRINT-L -- IS SAVED AS A SMALL      */
/*   INTEGER (VALUE + NUMADD), WHICH IS ABOVE EVERY RELOCATED RANGE.  (X2 AND */
/*   THE PRINT-C RETURN CODE WERE ALREADY KEPT THAT WAY.)                     */
    enc1 = b_1.ip + a_1.numadd;
    enc2 = b_1.lmarg + a_1.numadd;
    apush2_(&enc1, &enc2);
/*                                      STACK OVERFLOW PREVENTION */
    if (b_1.stack[b_1.ip - 1] == 16) {
	return 0;
    }
    idiv = 3;
    if (b_1.dreg[1] != b_1.nil) {
	idiv = 5;
    }
    levelm = (b_1.jp - b_1.ip) / idiv - 1;
    if (b_1.levelp < levelm) {
	levelm = b_1.levelp;
    }
/*   H1: PRINTLEVEL bounds the depth of the image and PRINTLENGTH the length   */
/*   of each level, but nothing bounds their product.  A structure circular     */
/*   through *both* CAR and CDR runs away in both directions at once and emits  */
/*   on the order of PRINTLENGTH ** PRINTLEVEL nodes -- 1000 ** 1000 at the     */
/*   defaults -- so (TCONC X X) wrote 809 MB in three seconds and only an       */
/*   interrupt stopped it.  Give the whole call a node budget as well.  It is   */
/*   the larger of a fixed allowance and either limit, so it can never bite     */
/*   before the limit that already bounds a shape does:  a CDR-circular list    */
/*   still stops at PRINTLENGTH, a CAR-circular one at PRINTLEVEL, and small    */
/*   explicit limits (PRINTLEVEL 3 / PRINTLENGTH 3) are untouched.  Running     */
/*   out prints the same "---" the length limit prints, and unwinds.            */
    glnode = 0;
    glbudg = PRNODES;
    if (b_1.levell > glbudg) {
	glbudg = b_1.levell;
    }
    if (levelm > glbudg) {
	glbudg = levelm;
    }
    jpold = b_1.jp;
/*   N7: PRINTING FOR READ-BACK, LOOK FOR A CYCLE FIRST (SEE PRCYC_).  A     */
/*   CYCLE CANNOT BE WRITTEN SO THAT IT READS BACK, SO FAIL NOW, BEFORE A    */
/*   CHARACTER GOES OUT.  AN ACYCLIC STRUCTURE IS PRINTED WHOLE: NO LENGTH   */
/*   LIMIT, AND THE NODE BUDGET RAISED TO PRACYC.  THE DEPTH LIMIT STAYS --  */
/*   IT IS THE A-STACK.  IF THE WALK COULD NOT RUN, THE OLD LIMITS APPLY.    */
    acyc = FALSE_;
    if (b_1.dreg[5] == b_1.nil && x > a_1.natom && x <= a_1.nfreet) {
	switch (prcyc_(x)) {
	case 1:
	    f4_prfail = 4;
	    f4_prfval = 0;
	    b_1.errtyp = a_1.maxmes + 2;
	    b_1.ibreak = TRUE_;
	    /*   N40: L18, NOT L20 -- FLUSH A HALF LINE ALREADY IN PRBUFF (MAKEFILE'S */
/*   "(RPAQQ X ") TO THE FILE IT WAS MEANT FOR, AS THE DEPTH AND LENGTH    */
/*   CASES DO, RATHER THAN LEAVE IT TO COME OUT IN FRONT OF THE MESSAGE.   */
	    goto L18;
	case 0:
	    acyc = TRUE_;
	    if (glbudg < PRACYC) {
		glbudg = PRACYC;
	    }
	    break;
	default:
	    break;
	}
    }
    gllev = 0;
    ccol = (b_1.marg << 1) / 3;
    jpcom = -10;
    x2 = b_1.nil;
    retu = 2;
    goto L1000;
/* --------------------------------------RETURN */
/* --TERMINAL INTERRUPT (FROM UNKWOTE) */
L18:
    terpri_();
/* --FROM PRINT-S */
L20:
    b_1.jp = jpold;
    enc1 = b_1.lmarg + a_1.numadd;
    enc2 = b_1.ip + a_1.numadd;
    apop2_(&enc1, &enc2);
    b_1.lmarg = enc1 - a_1.numadd;
    b_1.ip = enc2 - a_1.numadd;
    return 0;

/* --------------------------------------ENTRY LASTDEPTH(X) */
L500:
    ldepth = gllev;
    retu = 1;
/* --FROM UNKWOTE */
L510:
    if (ldepth == levelm || (x <= a_1.natom || x > a_1.nfreet)) {
	goto L550;
    }
    ++ldepth;
/*                                      X := LAST(X) */
    i__1 = b_1.levell;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	y = carcdr_1.cdr[x - 1];
	if (y == b_1.nil) {
	    goto L530;
	}
	x = y;
	if (y <= a_1.natom || y > a_1.nfreet) {
	    goto L510;
	}
/* L520: */
    }
    goto L550;
/*                                      X := UNKWOTE(CAR(X)) */
L530:
    x = carcdr_1.car[x - 1];
    goto L1000;
/*                                      RETURN(LDEPTH) */
L550:
    iret = ldepth - gllev;
    goto L5020;

/* --------------------------------------ENTRY UNKWOTE(X) */
L1000:
/*                                      PICK UP A PENDING KEYBOARD INTERRUPT, */
/*                                      SO A LONG PRINT STAYS INTERRUPTIBLE */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
    }
    if (b_1.ibreak) {
	goto L18;
    }
    glcoun = 0;
    if (b_1.dreg[2] == b_1.nil) {
	goto L1010;
    }
L1005:
    if (x <= a_1.natom || x > a_1.nfreet) {
	goto L1010;
    }
    y = carcdr_1.cdr[x - 1];
    if (carcdr_1.car[x - 1] != b_1.quote || (y <= a_1.natom || y > a_1.nfreet)
	    ) {
	goto L1010;
    }
    if (carcdr_1.cdr[y - 1] != b_1.nil) {
	goto L1010;
    }
    ++glcoun;
    x = carcdr_1.car[y - 1];
    goto L1005;
L1010:
    if (retu == 2 || retu == 4) {
	glnkw = glcoun;
    }
    switch (retu) {
	case 1:  goto L510;
	case 2:  goto L2000;
	case 3:  goto L1504;
	case 4:  goto L5105;
    }

/* --------------------------------------ENTRY NCHARS(X) */
L1500:
    jpsav = b_1.jp;
    retu = 3;
/*                                      COUNT THE QUOTES. */
    goto L1000;
/* --FROM UNKWOTE */
L1504:
    iret += glcoun;
/*                                      GONE PAST RIGHT MARGIN ? */
    if (iret > b_1.marg) {
	goto L1580;
    }
/*                                      A LITATOM ? */
    if (x > a_1.natom) {
	goto L1520;
    }
    if (carcdr_1.car[x - 1] == b_1.array) {
	goto L1530;
    }
    iret = iret + (b_1.pnp[x] - b_1.pnp[x - 1]) + 1;
    goto L1590;
/*                                      A NUMBER ? */
L1520:
    if (x > a_1.nfreet) {
	goto L1530;
    }
/*                                      DEEP ENOUGH ? */
    if (gllev + (jpsav - b_1.jp) / 2 < levelm) {
	goto L1550;
    }
L1530:
    iret += 4;
    goto L1590;
/*                                      GO DOWN CAR DIRECTION */
L1550:
    b_1.jp += -2;
    b_1.stack[b_1.jp] = 0;
L1555:
    b_1.stack[b_1.jp - 1] = x;
    x = carcdr_1.car[x - 1];
    goto L1000;
/*                                      ... AND CDR DIRECTION */
L1560:
    x = b_1.stack[b_1.jp - 1];
    if (x < b_1.nil) {
	goto L1585;
    }
    x = carcdr_1.cdr[x - 1];
/*                                      SIMULATE A GRAPHIC  ---  ? */
    ++b_1.stack[b_1.jp];
    if (b_1.stack[b_1.jp] >= b_1.levell) {
	x = a_1.numadd;
    }
    if (x > a_1.natom && x <= a_1.nfreet) {
	goto L1555;
    }
    b_1.stack[b_1.jp - 1] = -1;
    goto L1000;
/*                                      BACKUP */
L1580:
    b_1.jp = jpsav - 2;
L1585:
    b_1.jp += 2;
L1590:
    if ((i__1 = jpsav - b_1.jp) < 0) {
	goto L1580;
    } else if (i__1 == 0) {
	goto L1591;
    } else {
	goto L1560;
    }
/*                                      EXIT */
L1591:
    if (jpcom <= 0) {
	goto L5032;
    } else {
	goto L3001;
    }

/* --------------------------------------ENTRY PRINT-S(X) */

/* --FROM UNKWOTE                        DEEP ENOUGH ? */
L2000:
/*                                      H1: ONE MORE ITEM AGAINST THE BUDGET */
    ++glnode;
    if (gllev >= levelm && (x > a_1.natom && x <= a_1.nfreet)) {
/*   M2: A GRAPHIC IN PLACE OF THE REST OF THE STRUCTURE IS A DISPLAY       */
/*   DECISION AT THE TERMINAL AND A HOLE IN THE DATA IN A FILE THAT IS      */
/*   GOING TO BE READ BACK.  MAKEFILE WROTE THE HOLE AND SAID "COMPLETE."   */
/*   WITH SYSFLAG 6 OFF, GIVE UP AND SAY SO INSTEAD: RECORD WHICH LIMIT     */
/*   AND UNWIND THE WAY A KEYBOARD INTERRUPT DOES.  THE DEPTH LIMIT IN      */
/*   FORCE IS LEVELM, NOT PRINTLEVEL -- IT IS CLAMPED TO THE A-STACK THAT   */
/*   IS FREE, SO THE FIGURE REPORTED IS THE ONE -S HAS TO RAISE.            */
	if (b_1.dreg[5] == b_1.nil) {
	    f4_prfail = 1;
	    f4_prfval = levelm;
	    b_1.errtyp = a_1.maxmes + 2;
	    b_1.ibreak = TRUE_;
	    goto L18;
	}
	x = -1;
    }
    if (x <= a_1.natom || x > a_1.nfreet) {
	goto L2030;
    }
/*                                      PRINT-L(X,X2) */
/* L2010: */
    if (x2 > a_1.numadd) {
	--x2;
    }
    if (b_1.dreg[1] != b_1.nil) {
/*                                      N4: SAVED AS SMALL INTEGERS */
	enc1 = lprbrk + a_1.numadd;
	enc2 = llmarg + a_1.numadd;
	apush2_(&enc1, &enc2);
    }
    enc1 = li + a_1.numadd;
    apush3_(&enc1, &x2, &x);
    if (b_1.jp == jpcom) {
	b_1.dreg[1] = b_1.nil;
    }
    goto L5000;
/* --FROM PRINT-L */
L2020:
    if (b_1.jp == jpcom) {
	b_1.dreg[1] = b_1.t;
    }
    enc1 = li + a_1.numadd;
    apop3_(&x, &x2, &enc1);
    li = enc1 - a_1.numadd;
    if (b_1.dreg[1] != b_1.nil) {
	enc1 = llmarg + a_1.numadd;
	enc2 = lprbrk + a_1.numadd;
	apop2_(&enc1, &enc2);
	llmarg = enc1 - a_1.numadd;
	lprbrk = enc2 - a_1.numadd;
    }
    gllbef = b_1.t;
    if (b_1.jp - idiv != jpcom) {
	goto L2040;
    }
    jpcom = -10;
    if (b_1.lmarg == 10) {
	goto L2500;
    }
/* --FROM TERPRI2 */
L2025:
    b_1.lmarg = xx;
    goto L2040;
/*                                      PRINAT(X) */
L2030:
    prinat_(&x, &glnkw, &jpold);
/*   N40: PRINAT GAVE UP ON AN ARRAY (M9).  AT THE TOP LEVEL L2040 GOES TO  */
/*   L20, WHICH DOES NOT FLUSH, SO THE HALF LINE BEFORE IT -- MAKEFILE'S    */
/*   "(RPAQQ ABV " -- STAYED IN PRBUFF AND CAME OUT ON THE TERMINAL IN FRONT */
/*   OF THE ERROR MESSAGE.  FLUSH IT TO THE FILE THROUGH L18, AS THE DEPTH  */
/*   AND LENGTH CASES DO.                                                   */
    if (b_1.ibreak && f4_prfail == 3) {
	goto L18;
    }
    gllbef = b_1.nil;
L2040:
    if (gllev <= 0) {
	goto L20;
    } else {
	goto L5120;
    }

/* --------------------------------------ENTRY TERPRI2 */
L2500:
    for (i__ = 1; i__ <= 2 || i__ == 1; ++i__) {
/* L2510: */
	terpri_();
    }
    if (jpcom <= 0) {
	goto L2025;
    } else {
	goto L3040;
    }

/* --------------------------------------ENTRY LINEBREAK(X) */
L3000:
/*   P10: IFLG1 (NCHARS) AND IFLG2 (CONCAT, PACK, UNPACK) PRINT TO BUILD     */
/*   TEXT, NOT TO SHOW IT, BUT THE TEXT WAS STILL LAID OUT FOR THE TERMINAL: */
/*   A LIST WIDER THAN THE LINE GOT ITS CONTINUATION INDENT INSIDE THE       */
/*   STRING -- "... XI        OMICRON ..." -- AND THE RESULT DEPENDED ON THE */
/*   RIGHT MARGIN.  IN THAT MODE THERE ARE NO LINES: BETWEEN ELEMENTS, HAND  */
/*   OVER WHAT THE BUFFER HOLDS WHEN IT IS GETTING FULL AND GO ON WITH ONE   */
/*   BLANK.  (TERPRI AND PRINAT'S L915 RESTART AT COLUMN 1 IN THIS MODE.)    */
    if (b_1.iflg1 != b_1.nil || b_1.iflg2 != b_1.nil) {
	if (b_1.prtpos > b_1.marg - 20 && b_1.prtpos > 1) {
	    terpri_();
	    b_1.prtpos = 1;
	}
	goto L3030;
    }
    if (lprbrk == -1) {
	goto L3030;
    }
/*                                      COMMENT NEXT ? */
    if (x <= a_1.natom || x > a_1.nfreet) {
	goto L3010;
    }
    xx = carcdr_1.car[x - 1];
    if (xx > a_1.natom) {
	goto L3010;
    }
    xx = get_(&xx, &b_1.fncell);
/*   P21: THE TEST IS "IS THIS FUNCTION DEFINED AS (FSUBR . QUOTE)", A       */
/*   COMMENT.  BUT A FUNCTION CELL HOLDS WHATEVER PUTD WAS GIVEN, AND A      */
/*   NUMBER THERE HAS NO CDR: (PUTD 'FOO 5) AND THEN PRETTY-PRINTING ANY     */
/*   CALL OF FOO TOO LONG FOR ONE LINE INDEXED CDR WITH THE NUMBER -- A      */
/*   SIGSEGV IN (PP FN).  A NUMBER IS NOT A COMMENT.                         */
    if (xx > a_1.nfreet) {
	goto L3010;
    }
    if (carcdr_1.cdr[xx - 1] != b_1.quote) {
	goto L3010;
    }
/*                                      SWITCH TO COMMENT MODE */
    jpcom = b_1.jp - idiv;
    xx = b_1.lmarg;
    b_1.lmarg = ccol;
    iret = 20 - b_1.marg;
/*                                      CALL NCHARS(X) */
    goto L1500;
/* --FROM NCHARS */
L3001:
    x = b_1.stack[b_1.jp - 1];
    x = carcdr_1.car[x - 1];
    if (iret <= b_1.marg) {
	goto L3025;
    }
    b_1.lmarg = 10;
    goto L2500;
/*                                      NOT COMMENT */
L3010:
    if (li < 2 || lprbrk != 1) {
	goto L3020;
    }
    if (x > a_1.natom && x <= a_1.nfreet) {
	goto L3025;
    }
/*                                      PROG--LABEL */
    terpri_();
    b_1.prtpos = b_1.lmarg - 5;
/*   E14: a PROG label is outdented five columns from the form's left       */
/*   margin, which is normally column 7 or more.  With a narrow right       */
/*   margin L5120 never moves LMARG past "one past the open paren", so      */
/*   PRTPOS went to -3 and the write landed in RDBUFF.  PRINAT's own        */
/*   overflow handler uses exactly this clamp at L915.                      */
    if (b_1.prtpos < 1) {
	b_1.prtpos = 1;
    }
    goto L3040;
/*                                      NOT PROG. */
L3020:
    if (!((x > a_1.natom && x <= a_1.nfreet) || gllbef != b_1.nil)) {
	goto L3030;
    }
L3025:
    if (b_1.prtpos >= b_1.lmarg) {
	terpri_();
    }
    b_1.prtpos = b_1.lmarg;
    goto L3040;
/*                                      (SPACES 1) */
L3030:
    ++b_1.prtpos;
/* --FROM TERPRI2                        RETURN */
L3040:
    goto L5110;

/* --------------------------------------ENTRY PRINT-C */
L3500:
    if (b_1.prtpos >= b_1.marg + 1) {
	terpri_();
    }
    b_1.prbuff[b_1.prtpos - 1] = ic;
    ++b_1.prtpos;
    switch (retc) {
	case 1:  goto L5030;
	case 2:  goto L5210;
	case 3:  goto L5010;
    }

/* --------------------------------------ENTRY PRINT-L */

/* THE VARIABLE LPRBRK CARRIES INFORMATION ABOUT WHEN TO PERFORM */
/* TERPRI AND WHEN NOT.  IT IS TESTED BY LINEBREAK.  IT CONTAINS */
/* THE FOLLOWING INFO: */

/* <0       MEANS THAT LINEBREAK WILL NOT PERFORM ANY TERPRI-ES. */
/*           THIS WILL BE THE CASE IF  E I T H E R */
/*           1) THE EXPRESSION ALMOST CERTAINLY WILL FIT ON LINE,  O R */
/*           2) NO PARENTHESISES WILL BE VISIBLE INSIDE THIS */
/*              EXPRESSION, DUE TO THE CURRENT PRINTLEVEL. */
/* >0  INFO ABOUT CAR(CURRENT EXPRESSION) */
/*    = 0    ATOM */
/*    = 1    THE ATOM PROG */
/*    = 2    A LIST */

L5000:
    li = 0;
    llmarg = b_1.lmarg;
    lprbrk = -1;
/*                                      PRINT ZERO OR MORE '-S */
    ic = chars_1.iqchr;
    retc = 3;
/* --FROM PRINT-C */
L5010:
    if (glnkw == 0) {
	goto L5015;
    }
    --glnkw;
    goto L3500;
L5015:
    ic = chars_1.lpar;
    retc = 1;
    if (x2 != b_1.nil) {
	goto L3500;
    }
/*                                      X2=NIL, CALL LASTDEPTH */
    if (b_1.dreg[1] != b_1.nil) {
	goto L500;
    }
    iret = 0;
    goto L5025;
/* --FROM LASTDEPTH */
L5020:
    if (iret > b_1.maxpar) {
	ic = chars_1.ilbchr;
    }
    if (iret <= b_1.maxpar) {
	iret = 0;
    }
L5025:
    b_1.stack[b_1.jp] = iret + a_1.numadd;
    goto L3500;
/* --FROM PRINT-C                        WE HAVE PRINTED ( OR < */
L5030:
    if (b_1.dreg[1] == b_1.nil) {
	goto L5050;
    }
/*                                      TEST IF X WILL FIT ON LINE */
    if (gllev + 1 >= levelm) {
	goto L5040;
    }
    if (b_1.dreg[6] != b_1.nil) {
	goto L5035;
    }
/*                                      CALL NCHARS(X) */
    x = b_1.stack[b_1.jp - 1];
    iret = b_1.prtpos;
    goto L1500;
/* --FROM NCHARS */
L5032:
    if (iret <= b_1.marg) {
	goto L5040;
    }
L5035:
    x = b_1.stack[b_1.jp - 1];
    x = carcdr_1.car[x - 1];
    lprbrk = 0;
    if (x == b_1.prog) {
	lprbrk = 1;
    }
    if (x > a_1.natom && x <= a_1.nfreet) {
	lprbrk = 2;
    }
L5040:
    b_1.lmarg = b_1.prtpos + 1;
    if (b_1.lmarg > b_1.marg - 3) {
	b_1.lmarg = b_1.marg - 3;
    }
/*   P28: WITH A RIGHT MARGIN OF 3 OR LESS -- (IOTAB 8 1) IS LEGAL -- THAT   */
/*   WAS ZERO OR NEGATIVE, AND THE NEXT LINE STARTED AT PRBUFF(-2).  E14'S   */
/*   CLAMP, FOR THE SAME REASON.                                             */
    if (b_1.lmarg < 1) {
	b_1.lmarg = 1;
    }
L5050:
    ++gllev;
/*                                      THE 'BIG' LOOP */
L5100:
    x = b_1.stack[b_1.jp - 1];
    x = carcdr_1.car[x - 1];
    retu = 4;
    goto L1000;
/* --FROM UNKWOTE */
L5105:
    if (li > 0) {
	goto L3000;
    }
/* --FROM LINEBREAK                      CALL PRINT-S */
L5110:
    x2 = b_1.stack[b_1.jp - 1];
    b_1.stack[b_1.jp - 1] = carcdr_1.cdr[x2 - 1];
    x2 = b_1.nil;
    if (b_1.stack[b_1.jp - 1] == b_1.nil) {
	x2 = b_1.stack[b_1.jp];
    }
    goto L2000;
/* --FROM PRINT-S */
L5120:
    ++li;
/*                                      PERHAPS MOVE LMARG FURTHER RIGHT */
    if (li != 1 || (lprbrk + 2) / 2 != 1) {
	goto L5130;
    }
    if (b_1.prtpos < (b_1.marg + b_1.itabwg * b_1.lmarg) / (b_1.itabwg + 1)) {
	b_1.lmarg = b_1.prtpos + 1;
    }
/*                                      TAKE NEXT ELEMENT OF LIST */
L5130:
    x = b_1.stack[b_1.jp - 1];
    if (x == b_1.nil) {
	goto L5200;
    }
    if (x > a_1.natom && x <= a_1.nfreet) {
	goto L5150;
    }
/*                                      ATOM IS NEXT */
    if (b_1.prtpos + 2 >= b_1.marg) {
	terpri_();
    }
    b_1.prbuff[b_1.prtpos] = chars_1.dot;
    b_1.prtpos += 3;
    goto L5160;
/*                                      LIST IS NEXT */
L5150:
    if ((acyc || li < b_1.levell) && glnode < glbudg) {
	goto L5100;
    }
/*                                      M2: SEE 2000 */
/*                                      N7: AND NAME THE NODE BUDGET (5) */
/*                                      AS ITSELF, NOT AS PRINTLENGTH */
    if (b_1.dreg[5] == b_1.nil) {
	f4_prfail = (! acyc && li >= b_1.levell) ? 2 : 5;
	f4_prfval = f4_prfail == 2 ? b_1.levell : glbudg;
	b_1.errtyp = a_1.maxmes + 2;
	b_1.ibreak = TRUE_;
	goto L18;
    }
    x = -2;
    ++b_1.prtpos;
/*                                      CALL PRINAT */
L5160:
/*   P20: GLNKW IS THE NUMBER OF QUOTE MARKS OWED TO THE ELEMENT ABOUT TO BE */
/*   PRINTED.  UNKWOTE SETS IT FOR EACH ELEMENT, PRINT-L COUNTS IT DOWN, BUT */
/*   PRINAT ONLY READS IT -- SO AFTER A QUOTED ATOM IT WAS STILL SET WHEN    */
/*   THE DOTTED TAIL (OR THE --- TRUNCATION MARK) CAME THROUGH HERE WITHOUT  */
/*   GOING THROUGH UNKWOTE: ('A . B) PRINTED AS ('A . 'B), WHICH READS BACK  */
/*   AS SOMETHING ELSE.  A TAIL IS NEVER OWED A QUOTE.                       */
    glnkw = 0;
    prinat_(&x, &glnkw, &jpold);
/*                                      PRINT ) OR > */
L5200:
    x2 = b_1.stack[b_1.jp] - a_1.numadd;
    if (x2 < 0 || x2 > 1) {
	goto L5210;
    }
    ic = chars_1.rpar;
    retc = 2;
    if (x2 == 1) {
	ic = chars_1.irbchr;
    }
    goto L3500;
/* --FROM PRINT-C */
L5210:
    --gllev;
    b_1.lmarg = llmarg;
    goto L2020;

} /* prin1_ */

/* Subroutine */ int prinat_(integer *x, integer *nkw, integer *jpold)
{
    /* System generated locals */
    integer i__1;
    real r__1;

    /* Local variables */
    static integer main, iret, i__, j, l;
    static logical clear;
    extern integer getpn_(integer *, integer *, integer *, integer *);
    static integer ic, jb, jj, oldpos;
    extern integer getcht_(integer *);
    extern /* Subroutine */ int priint_(integer *), priflo_(real *);
    extern doublereal gtreal_(integer *, integer *);
    static integer newpos;
    extern /* Subroutine */ int terpri_(void);
    static integer ipl, isi;
/*   K9 MADE A LITERAL ATOM WHOSE PRINT NAME LOOKS LIKE A NUMBER REACHABLE   */
/*   (%5 IS NOW THE LITATOM 5, NOT THE NUMBER), SO THE PRINTER HAS TO BE     */
/*   ABLE TO WRITE ONE BACK.  NUMLIK SAYS THIS ATOM NEEDS A LEADING ESCAPE;  */
/*   IPL0 AND JB0 ARE THE LENGTH AND BYTE OFFSET THE TEST SCANNED FROM.      */
    static logical numlik;
    static integer ipl0, jb0, ndig, jt;

/* ----- */

/*     PRINAT WILL PRINT A LISP ATOM OR: */

/*     X = -1  ==>  THE SYMBOL  ... */
/*       = -2  ==>              --- */

/*     NKW IS THE NUMBER OF '-S TO PRINT */

/*     JPOLD IS A SAVED STACK POINTER, IN CASE OF ERROR */
/* ----- */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */

    clear = b_1.prtpos == 1;
    oldpos = b_1.prtpos;
/* ***                                   DELETED STATEMENT(S). *** */
    ipl = 0;
    if (*nkw == 0) {
	goto L150;
    }
    i__1 = *nkw;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/*   E1: the quote count is the nesting depth of the datum and has no  */
/*   ceiling, so wrap onto a continuation line rather than running off */
/*   the end of PRBUFF.  OLDPOS/CLEAR are re-established because       */
/*   TERPRI has flushed and blanked everything left of PRTPOS.         */
	if (b_1.prtpos > b_1.marg) {
	    terpri_();
	    clear = TRUE_;
	    oldpos = b_1.prtpos;
	}
	b_1.prbuff[b_1.prtpos - 1] = chars_1.iqchr;
/* L100: */
	++b_1.prtpos;
    }
L150:
    if (*x >= b_1.nil) {
	goto L200;
    }
/*                                      ... OR --- */
    isi = 3;
    ipl = 3;
    ic = chars_1.dot;
    if (*x == -2) {
	ic = chars_1.iminus;
    }
    goto L300;
L200:
    if (*x <= a_1.natom) {
	goto L295;
    }
/*                                      --- NUMBER --- */
    if (*x > a_1.bignum) {
	i__1 = *x - a_1.numadd;
	priint_(&i__1);
    }
    if (*x <= a_1.bignum) {
	r__1 = gtreal_(x, &iret);
	priflo_(&r__1);
    }
    goto L900;
/*                                      --- LITERAL --- */
/*                                      PICK UP ITS LENGTH */
L295:
    if (carcdr_1.car[*x - 1] != b_1.array) {
	goto L296;
    }
/*   M9: #NNN IS NOT SOMETHING THE READER CAN TAKE BACK -- IT COMES IN AS   */
/*   A LITERAL ATOM -- SO WITH SYSFLAG 6 OFF IT IS A FAILURE LIKE M2'S:     */
/*   MAKEFILE USED TO WRITE AN ARRAY-VALUED VARIABLE THAT WAY AND REPORT    */
/*   THE FILE COMPLETE.  PRIN1'S NEXT UNKWOTE ENTRY SEES IBREAK AND UNWINDS. */
    if (b_1.dreg[5] == b_1.nil) {
	f4_prfail = 3;
	f4_prfval = *x;
	b_1.errtyp = a_1.maxmes + 2;
	b_1.ibreak = TRUE_;
	return 0;
    }
    b_1.prbuff[b_1.prtpos - 1] = chars_1.nochar;
    ++b_1.prtpos;
    priint_(x);
    goto L900;
L296:
    isi = getpn_(x, &main, &jb, &ipl) + 1;
    if (isi == 0) {
	goto L9100;
    }
    if (isi == 2 && b_1.dreg[4] == b_1.nil) {
	isi = 1;
    }
/*   DECIDE ONCE, BEFORE THE CHARACTER LOOP, WHETHER THIS LITERAL ATOM WOULD */
/*   COME BACK AS A NUMBER.  RATOM KEEPS A TOKEN NUMERIC ONLY WHILE EVERY    */
/*   CHARACTER IS A DIGIT, `.', `+', `-' OR THE EXPONENT MARKER, AND ONLY IF */
/*   IT STARTS WITH ONE OF THE FIRST FOUR; ANY OTHER CHARACTER TURNS IT INTO */
/*   A LITATOM ON ITS OWN.  ONE DIGIT MUST BE PRESENT, SO THE EVERYDAY ATOMS */
/*   `-' AND `.' KEEP PRINTING AS THEMSELVES.                                */
    numlik = FALSE_;
    ipl0 = ipl;
    if (isi == 1 && ipl > 0 && b_1.dreg[4] != b_1.nil) {
	jb0 = jb;
	ndig = 0;
	numlik = TRUE_;
	i__1 = ipl0;
	for (i__ = 1; i__ <= i__1; ++i__) {
	    getch_(b_1.pname, &ic, &jb0);
	    ++jb0;
	    jt = getcht_(&ic);
	    if (jt >= 13 && jt < 23) {
		++ndig;
	    } else if (jt != 9 && jt != 11 && jt != 12 && jt != 25) {
		numlik = FALSE_;
	    }
	    if (i__ == 1 && jt != 9 && jt != 11 && jt != 12 && (jt < 13 || jt
		    >= 23)) {
		numlik = FALSE_;
	    }
	}
	if (ndig == 0) {
	    numlik = FALSE_;
	}
    }
    if (isi == 1) {
	goto L300;
    }
    b_1.prbuff[b_1.prtpos - 1] = chars_1.strchr;
    ++b_1.prtpos;
L300:
    if (ipl == 0) {
	goto L850;
    }
    if (b_1.prtpos > b_1.iobuff - 3) {
	goto L910;
    }
L310:
    if (isi > 2) {
	goto L700;
    }
/*                                      GET CHAR */
    getch_(b_1.pname, &ic, &jb);
    ++jb;
    if (b_1.dreg[4] == b_1.nil) {
	goto L700;
    }
/*                                      GET TYPE */
    jj = getcht_(&ic);
/*                                      % MAY BE NEEDED */
    switch (isi) {
	case 1:  goto L400;
	case 2:  goto L500;
    }
L400:
/*   K3: TYPE 24 IS THE RESCUE CHARACTER `~', THE ONE READER-SPECIAL         */
/*   CHARACTER THIS ESCAPING PASS USED TO LEAVE ALONE -- IN NEITHER BRANCH,  */
/*   SO NEITHER IN AN ATOM NOR INSIDE A STRING.  SHIFT ACTS ON IT WHEREVER   */
/*   IT OCCURS, SO ANY DATUM CONTAINING ONE PRINTED BACK AS A `--- USER      */
/*   BREAK' INSTEAD OF ITSELF, AND MAKEFILE WROTE A FILE LOAD COULD NOT      */
/*   READ.  AN ESCAPED ONE IS ALREADY HANDLED CORRECTLY ON INPUT (SHIFT'S    */
/*   L1100 GIVES IT TYPE 10), SO ESCAPING IT HERE CLOSES THE ROUND TRIP.     */
    if (jj <= 8 || jj == 23 || jj == 24) {
	goto L600;
    }
    if (jj == 9 && *x == b_1.dotat) {
	goto L600;
    }
    if (numlik && ipl == ipl0) {
	goto L600;
    }
    goto L700;
L500:
    if (jj != 6 && jj != 23 && jj != 24) {
	goto L700;
    }
L600:
    b_1.prbuff[b_1.prtpos - 1] = chars_1.atend;
    ++b_1.prtpos;
L700:
    b_1.prbuff[b_1.prtpos - 1] = ic;
    ++b_1.prtpos;
    --ipl;
    goto L300;
/*                                      ATOM NOW STORED. OFLO TEST. */
L850:
    if (isi != 2) {
	goto L900;
    }
    b_1.prbuff[b_1.prtpos - 1] = chars_1.strchr;
    ++b_1.prtpos;
L900:
    if (b_1.prtpos <= b_1.marg + 1) {
	goto L1200;
    }
/*                                      YES, IT HAS OVERFLOWED. */
L910:
    newpos = b_1.prtpos;
/*                                      OUTPUT ANY OLD INFO */
    if (clear) {
	goto L915;
    }
    clear = TRUE_;
    b_1.prtpos = oldpos;
    terpri_();
/*               CLEAR RIGHT MARGIN BY MOVING TEXT LEFT */
L915:
    l = newpos - oldpos;
    b_1.prtpos = b_1.marg + 1 - l;
    if (b_1.prtpos > b_1.lmarg) {
	b_1.prtpos = b_1.lmarg;
    }
    if (b_1.prtpos < 1) {
	b_1.prtpos = 1;
    }
/*                                      ! P10: NO INDENT WHEN BUILDING TEXT */
    if (b_1.iflg1 != b_1.nil || b_1.iflg2 != b_1.nil) {
	b_1.prtpos = 1;
    }
    i__1 = l;
    for (j = 1; j <= i__1 || j == 1; ++j) {
/*   I2: THIS TERPRI USED TO FIRE AT THE RIGHT MARGIN, WHICH SPLIT A NAME     */
/*   WIDER THAN A LINE ACROSS TWO LINES WITH NOTHING TO SAY SO -- SO MAKEFILE */
/*   WROTE FILES LOAD COULD NOT READ BACK.  A 78-CHARACTER ATOM CAME BACK AS  */
/*   TWO ATOMS, AND A 77-CHARACTER STRING CAME BACK 149 CHARACTERS LONG,      */
/*   PADDED WITH THE READER'S OWN BLANK FILL OUT TO THE READ MARGIN.  A NAME  */
/*   THAT CANNOT BE MADE TO FIT ON ANY LINE IS NOT A LAYOUT PROBLEM, IT IS    */
/*   DATA: LET IT OVERRUN THE RIGHT MARGIN AND STAY READABLE.  THE ONLY LIMIT */
/*   LEFT IS PRBUFF ITSELF, WHICH MUST STILL BE FLUSHED BEFORE IT FILLS --    */
/*   AND ONE COLUMN BEFORE 300'S OWN LIMIT (IOBUFF-3), SO THAT WHEN CONTROL   */
/*   RETURNS THERE THERE IS ROOM TO WRITE AND THE LOOP MAKES PROGRESS.  THAT  */
/*   CEILING IS ABOVE THE 150-COLUMN READ MARGIN, SO ANYTHING THE READER CAN  */
/*   TAKE BACK IN ONE LINE NOW ROUND-TRIPS.                                   */
	if (b_1.prtpos <= b_1.iobuff - 4) {
	    goto L920;
	}
	terpri_();
	b_1.prtpos = 1;
L920:
	if (b_1.prtpos == oldpos) {
	    goto L925;
	}
	b_1.prbuff[b_1.prtpos - 1] = b_1.prbuff[oldpos - 1];
	b_1.prbuff[oldpos - 1] = chars_1.space;
L925:
	++b_1.prtpos;
/* L930: */
	++oldpos;
    }
    oldpos = b_1.prtpos - l;
    if (oldpos < 1) {
	oldpos = 1;
    }
/*                                      PERHAPS JUMP BACK TO THE LOOP */
/* L950: */
    if (ipl > 0) {
	goto L310;
    }
/*                                      READY. RETURN. */
L1200:
    return 0;
/*                                      ERROR: INVALID SUBSTRING */
L9100:
    *x = b_1.nil;
    b_1.errtyp = 29;
    b_1.ibreak = TRUE_;
    goto L295;
} /* prinat_ */

/* Subroutine */ int priflo_(real *r__)
{
    /* Builtin functions */
    double r_mod(real *, real *);

    /* Local variables */
    static integer ipos0;
/*   F2: S is the mantissa normalised into [1,10) by repeated multiplication  */
/*   or division by ten, and DR is the value the digit loop consumes.  Both   */
/*   were REAL -- a 24-bit mantissa -- so reaching 1.0E-30 cost thirty        */
/*   roundings and almost every float with a decimal exponent printed as a    */
/*   decimal that names a *different* float: 1.0E-5 came out 9.999999E-6, and */
/*   reading that back did not give the value that was printed.  A double     */
/*   holds any float32 divided by any power of ten to far beyond the eight    */
/*   significant digits IRESOL asks for, so the printed digits become the     */
/*   correctly rounded ones and PRINT/READ -- and MAKEFILE/LOAD -- close.     */
    static doublereal s, dr;
    static integer limit, ie;
    extern /* Subroutine */ int priint_(integer *), terpri_(void);
    static integer num;
/*   F2: IE0 is the decimal exponent as the normalisation loops found it,     */
/*   kept because L44/L46 zero IE to choose F format and the rounding nudge   */
/*   below still needs to know where the digits will fall.                    */
    static integer ie0, knudge, ndig;
    static doublereal dnudge;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*   N12: PRIFLO WRITES THE SIGN, THE POINT AND THE FRACTION DIGITS STRAIGHT */
/*   INTO PRBUFF, AND ONLY PRIINT -- CALLED FOR THE INTEGER PART AND THE     */
/*   EXPONENT -- KNOWS TO START A NEW LINE WHEN PRBUFF IS NEARLY FULL.  SO   */
/*   NEAR THE END OF THE BUFFER (A RIGHT MARGIN SET PAST 125, OR IOTAB 6     */
/*   MOVING PRTPOS THERE) A FLOAT WAS SPLIT: "-" ENDED ONE LINE AND THE      */
/*   DIGITS STARTED THE NEXT, WHICH READS BACK AS THE ATOM - AND A POSITIVE   */
/*   NUMBER; AND LIMIT, COMPUTED BEFORE THE WRAP, LET THE FRACTION RUN TO 50  */
/*   DIGITS.  WITH A ZERO INTEGER PART PRIINT WAS NOT CALLED AT ALL AND THE   */
/*   DIGITS WERE WRITTEN PAST THE END OF PRBUFF.  DECIDE ONCE, BEFORE THE    */
/*   FIRST CHARACTER: THE LONGEST FLOAT IS 11 CHARACTERS BEFORE ITS EXPONENT, */
/*   AND PRIINT NEEDS 20 COLUMNS FOR THE EXPONENT, SO START A NEW LINE NOW   */
/*   UNLESS 34 ARE FREE.  NOTHING INSIDE CAN WRAP AFTER THAT.                 */
    if (b_1.prtpos + 34 > b_1.iobuff) {
	terpri_();
    }
    ie = 0;
    dr = (doublereal) (*r__);
/*   A NEGATIVE ZERO IS NOT LESS THAN ZERO, SO THE PLAIN SIGN TEST DROPPED    */
/*   ITS MINUS AND -0.0 CAME OUT AS "0.".  RATOM READS -0.0 CORRECTLY (SEE   */
/*   THE F3 NOTE THERE, WHICH NEGATES THE ZERO IT BUILDS), SO THE SIGN OF     */
/*   ZERO WAS THE ONE FLOAT BIT PATTERN THAT DID NOT SURVIVE PRINT/READ --    */
/*   AND THEREFORE MAKEFILE/LOAD.  ASK FOR THE SIGN BIT INSTEAD.  THE MINUS   */
/*   IS EMITTED FIRST AND THEN THE VALUE REJOINS THE ZERO PATH: L3'S          */
/*   NORMALISATION LOOP MULTIPLIES BY TEN UNTIL THE VALUE REACHES 1, WHICH A  */
/*   ZERO NEVER DOES.                                                        */
    if (dr < 0. || signbit(dr)) {
	goto L2;
    } else if (dr == 0.) {
	goto L10;
    } else {
	goto L3;
    }
L2:
    dr = -dr;
    b_1.prbuff[b_1.prtpos - 1] = chars_1.iminus;
    ++b_1.prtpos;
    if (dr == 0.) {
	goto L10;
    }
/*                                      CHOOSE E OR F FORMAT */
L3:
    s = dr;
    if (dr >= 1.) {
	goto L45;
    }
/*                                      R .LT. 1. */
L41:
    if (-ie >= a_1.ipower || s >= 1.) {
	goto L44;
    }
    --ie;
    s *= 10.;
    goto L41;
L44:
    ie0 = ie;
    if (-ie <= 3) {
	ie = 0;
    }
    goto L50;
/*                                      R .GE. 1. */
L45:
    if (ie >= a_1.ipower || s < 10.) {
	goto L46;
    }
    ++ie;
    s /= 10.;
    goto L45;
L46:
/* *** CHANGED BY TR */
/*   The loop that used to stand here computed a digit count into LEN and a */
/*   scratch value into U, and nothing ever read either one; the assignment */
/*   below was written "IE = O" against a variable with no store anywhere in */
/*   the program, which only meant zero because F2C makes locals static.     */
/*   Both are written out plainly now: below 10**IRESOL, use F format.       */
    ie0 = ie;
    if (ie < a_1.iresol) {
	ie = 0;
    }
/*                                      NORMALIZE */
L50:
    if (ie != 0) {
	dr = s;
    }
/*   F2: FUZZ is 5E-8 = half a unit in the eighth significant digit, and the */
/*   digit loop below truncates -- so this is what turns truncation into     */
/*   round-to-nearest.  Two things were wrong with the original              */
/*   "R = R * (FUZZ/S + 1.)".                                                */
/*                                                                          */
/*   One: evaluated in REAL it was exactly 1.0f for every S in [1,10),       */
/*   because 5E-8 is below half an ulp of 1.0f.  The nudge had been dead     */
/*   ever since REAL became a 32-bit float.                                  */
/*                                                                          */
/*   Two: a *relative* nudge is half a unit in the eighth SIGNIFICANT digit, */
/*   which is right for E format -- eight significant digits are printed --  */
/*   but not for F format, where LIMIT is a character budget and leading     */
/*   zeros eat into it.  0.01 gets only six significant digits (".00999999"),*/
/*   so it needs a nudge ten times larger than the relative form gives, and  */
/*   printed .00999999 without it.  Size the nudge by the last place that is */
/*   actually going to be printed:                                           */
/*                                                                          */
/*     E format          mantissa in [1,10), 1 + (NDIG-1) digits    -> FUZZ  */
/*     F format, IE0>=0  IE0+1 integer digits, NDIG-IE0-1 after the point    */
/*     F format, IE0<0   no integer digit, NDIG digits after the point       */
    dnudge = (doublereal) a_1.fuzz;
    if (ie == 0) {
	knudge = ie0;
	if (knudge < 0) {
	    knudge = -1;
	}
	while (knudge > 0) {
	    dnudge *= 10.;
	    --knudge;
	}
	while (knudge < 0) {
	    dnudge /= 10.;
	    ++knudge;
	}
    }
    dr += dnudge;
/*                                      THE NUDGE CANNOT CARRY A FLOAT32     */
/*                                      MANTISSA UP TO 10 (THE CLOSEST ONE   */
/*                                      GETS IS ABOUT 9.9999994), BUT A      */
/*                                      MANTISSA OF 10 WOULD PRINT AS        */
/*                                      "10.E-6", SO SAY SO OUTRIGHT.        */
    if (ie != 0 && dr >= 10.) {
	dr /= 10.;
	++ie;
    }
/*                                      NUM IS SET AT L52 BEFORE IT IS USED; */
/*                                      ASSIGNING IT HERE WAS DEAD, AND WAS  */
/*                                      UNDEFINED FOR A VALUE ABOVE MAXBIG.  */
/*   F2: NDIG is how many significant digits get printed.  IRESOL is also    */
/*   the F-versus-E threshold at L46, so it is named separately here.        */
/*                                                                          */
/*   Eight is not enough to identify a 32-bit float -- nine are needed for a */
/*   guaranteed round trip -- and raising NDIG to nine does close the last   */
/*   1.4% of PRINT/READ pairs.  It is deliberately NOT raised: the ninth     */
/*   digit is where a float32's representation error lives, so .1 would      */
/*   print as .100000001 and 3.1415927 as 3.14159274.  Eight digits,         */
/*   correctly rounded, keeps everyday values readable and exact; what is    */
/*   left over is bit patterns whose eight-digit decimal is genuinely        */
/*   ambiguous.  Raise NDIG (and FUZZ, to 5E-9, which must stay half a unit  */
/*   in the last printed digit) if exactness ever matters more.              */
    ndig = a_1.iresol;
    limit = b_1.prtpos + ndig + 1;
/* OUTPUT NUMBER OF INTEGERS WHICH CAN BE HANDELED BY PRIINT */
/* IF 10**IRESOL GT LARGEST INTEGER PRIINT MUST BE CALLED IN LOOP */
L51:
    if (dr < (doublereal) a_1.maxbig) {
	goto L52;
    }
/*  With IRESOL <= LOG10(MAXBIG) the normalisation above always leaves R */
/*  below MAXBIG, so only a value that is not finite can reach here -- and */
/*  it would spin forever, since FMOD of an infinity is a NaN.  MKREAL now */
/*  keeps those out of the system; stop here too rather than trust that. */
    if (! (dr - dr == 0.)) {
	dr = 0.;
	goto L52;
    }
    num = (integer) (dr / (doublereal) a_1.rmax);
    priint_(&num);
    dr = fmod(dr, (doublereal) a_1.rmax);
    goto L51;
L52:
    num = (integer) dr;
    if (num != 0) {
	priint_(&num);
    }
/* ***                                   DELETED STATEMENT(S). *** */
    b_1.prbuff[b_1.prtpos - 1] = chars_1.dot;
    ++b_1.prtpos;
    ipos0 = b_1.prtpos;
L6:
    dr = fmod(dr, 1.) * 10.;
    if (dr == 0. || b_1.prtpos >= limit) {
	goto L7;
    }
    num = (integer) dr;
    b_1.prbuff[b_1.prtpos - 1] = chars_1.ifig[num];
    ++b_1.prtpos;
    if (num > 0) {
	ipos0 = b_1.prtpos;
    }
    goto L6;
/*                                      STRIP ZEROS */
L7:
    if (ipos0 == b_1.prtpos) {
	goto L8;
    }
    --b_1.prtpos;
    b_1.prbuff[b_1.prtpos - 1] = chars_1.space;
    goto L7;
/*                                      EXP. PART */
L8:
    if (ie == 0) {
	return 0;
    }
    b_1.prbuff[b_1.prtpos - 1] = chars_1.echar;
    ++b_1.prtpos;
/* L9: */
    priint_(&ie);
    return 0;
/*                                      A DECIMAL POINT IS WHAT TELLS A FLOAT */
/*                                      FROM AN INTEGER ON OUTPUT, AND ZERO */
/*                                      NEEDS IT TOO OR PRINT/READ SILENTLY */
/*                                      CHANGES THE TYPE.  (L9 CANNOT DO THIS */
/*                                      -- IT IS ALSO THE EXPONENT PRINTER, */
/*                                      AND R IS OFTEN 0. BY THEN.) */
L10:
    priint_(&ie);
    b_1.prbuff[b_1.prtpos - 1] = chars_1.dot;
    ++b_1.prtpos;
    return 0;
} /* priflo_ */

/* Subroutine */ int priint_(integer *inum)
{
    /* System generated locals */
    integer i__1, i__2;

    /* Local variables */
    static integer i__, k, jj, isi, num;
    extern /* Subroutine */ int terpri_(void);

/*                                      PRINT (-)INTEGER */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    num = *inum;
/*                                      KEEP THE 19-DIGIT SCRATCH AREA, PLUS A */
/*                                      POSSIBLE SIGN, INSIDE PRBUFF */
    if (b_1.prtpos + 20 > b_1.iobuff) {
	terpri_();
    }
/* L100: */
    if (num >= 0) {
	goto L101;
    }
    b_1.prbuff[b_1.prtpos - 1] = chars_1.iminus;
    ++b_1.prtpos;
    num = -num;
L101:
    isi = b_1.prtpos + 19;
/*                                      THIS LOOP OUTPUTS DIGITS */
    for (i__ = 1; i__ <= 19 || i__ == 1; ++i__) {
	jj = num % 10 + 1;
	b_1.prbuff[isi - 1] = chars_1.ifig[jj - 1];
	num /= 10;
	if (num == 0) {
	    goto L280;
	}
/* L270: */
	--isi;
    }
L280:
    k = b_1.prtpos + 19;
/*                                      THIS LOOP POSITIONS THEM */
    i__1 = isi;
    i__2 = k;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	b_1.prbuff[b_1.prtpos - 1] = b_1.prbuff[i__ - 1];
	b_1.prbuff[i__ - 1] = chars_1.space;
/* L290: */
	++b_1.prtpos;
    }
    return 0;
} /* priint_ */

/* Subroutine */ int terpri_(void)
{
    /* System generated locals */
    integer i__1;

    /* Local variables */
    static integer i__, k;
    extern integer matom_(integer *);
    extern /* Subroutine */ int wra1_(integer *, integer *, integer *, 
	    integer *);

/*             FIRST TEST IF CALLED FROM PRIN1 */
/*             IF NOT, DO NOT WRITE ON LUNUT */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    k = b_1.prtpos - 1;
    if (b_1.iflg2 == b_1.t) {
	goto L10;
    }
    if (b_1.iflg1 != b_1.nil) {
	goto L20;
    }
    if (k < 1) {
	k = 1;
    }
    wra1_(&b_1.lunut, b_1.prbuff, &c__1, &k);
    i__1 = k;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L1: */
	b_1.prbuff[i__ - 1] = chars_1.space;
    }
/* L3: */
    b_1.prtpos = b_1.lmarg;
    return 0;
/*                                      CALLED BY CONCAT */
L10:
/*   P2: SEE CC_DEFER.  THE TESTS ARE MATOM'S OWN (ITS L30).                 */
    if (cc_defer != 0) {
	integer naleft, nbnow, nbleft;
	naleft = a_1.natom - a_1.natomp - 1;
	nbnow = a_1.bytes * (a_1.numbp - 2) - (a_1.jbp - 1);
	nbleft = nbnow - k;
	if (cc_short == 0) {
	    if (naleft < 0) {
		cc_short = 3;
	    } else if (nbleft < 0) {
		cc_short = 2;
	    } else if (naleft < 10 || (nbnow >= 50 && nbleft < 50)) {
		if (cc_defer == 1) {
		    cc_short = 1;
		} else {
		    cc_warn = TRUE_;
		}
	    }
	}
	if (cc_short != 0) {
	    goto L22;
	}
    }
    i__1 = -k;
    if (b_1.nil == matom_(&i__1)) {
	goto L22;
    }
    --a_1.natomp;
/* L11: */
    i__1 = k;
    for (i__ = 1; i__ <= i__1; ++i__) {  /* fix CONCAT not to make minimum number of characters 1  */
	putch_((char *)b_1.pname, &b_1.prbuff[i__ - 1], &a_1.jbp);
	b_1.prbuff[i__ - 1] = chars_1.space;
/* L12: */
	++a_1.jbp;
    }
    b_1.pnp[a_1.natomp] = a_1.jbp;
/*                                      ! P10: COLUMN 1, AS L22 -- LMARG IS  */
/*                                      ! AN INDENT, AND TEXT HAS NONE       */
    b_1.prtpos = 1;
    return 0;
/*                                      CALLED BY NCHARS */
L20:
    b_1.iflg1 += k;
L22:
    i__1 = k;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L24: */
	b_1.prbuff[i__ - 1] = chars_1.space;
    }
    b_1.prtpos = 1;
    return 0;
} /* terpri_ */


/* Subroutine */ int iprint_(integer *i__)
{
    extern /* Subroutine */ int prin1_(integer *), terpri_(void);

    prin1_(i__);
    terpri_();
    return 0;
} /* iprint_ */

integer iread_(integer *n)
{
    /* System generated locals */
    integer ret_val, i__1;

    /* Local variables */
    extern integer cons_(integer *, integer *);
    extern /* Subroutine */ int apop2_(integer *, integer *);
    extern /* Subroutine */ int apush_(integer *), apop_(integer *);
    static integer i__;
#define x ((integer *)&b_1.temp1)  /*  ((integer *)&b_1 + 5)  */
    static integer y;
#define brstk  ((integer *)&b_1.temp3)  /*  ((integer *)&b_1 + 7)  */
    extern integer ratom_(integer *, integer *);
    extern /* Subroutine */ int fpush_(integer *);
#define s1  ((integer *)&b_1.temp2)  /*  ((integer *)&b_1 + 6)  */
    extern /* Subroutine */ int apush2_(integer *, integer *);
    static integer it, sn;
/*   K5: THE F- AND A-STACK TOPS AS THEY WERE AT ENTRY, AND A SAFETY COUNTER */
/*   FOR THE LOOP THAT SWALLOWS THE REST OF AN ABANDONED DATUM.              */
    static integer ipe, jpe, nswal;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/* ----- */
/*     IMPORTANT VARIABLES: */

/*     X         ATOM RETURNED BY  RATOM. */
/*               ALSO USED AS RETURN VALUE FROM RECURSIVE CALLS */
/*     IT        TYPE OF ATOM RETURNED BY  RATOM */
/*     S1        BEGINNING OF SUBLIST (LOCAL TO  LIST-L) */
/*     SN        LAST ELEMENT OF SUBLIST  S1  (LOCAL TO LIST-L) */
/* ----- */
/*                                      INITIALIZE */
    b_1.brlev = a_1.numadd;
    *brstk = b_1.nil;
    b_1.brflg = b_1.nil;
    rd_reclose = FALSE_;
/*   K5: I5 ESTABLISHED THE RULE -- APUSH AND FPUSH STOP ONLY AT 100 % FULL, */
/*   WHILE EVAL REFUSES TO DESCEND ONCE THE A-STACK IS WITHIN MIDDL SLOTS OF */
/*   FULL, AND THAT MARGIN IS WHAT LEAVES ROOM FOR SYSERROR TO RUN, SO A C   */
/*   ROUTINE THAT OVERFLOWS MUST HAND THE SPACE BACK ITSELF.  PRIN1 BOUNDS   */
/*   ITS OWN DEPTH, EQUAL RESTORES JP AND SUBPR RESTORES BOTH; IREAD DID     */
/*   NEITHER, SO AN OVER-DEEP DATUM RETURNED WITH THE STACK STILL FULL AND   */
/*   THE SESSION RESET WITH NO MESSAGE THAT NLSETQ COULD CATCH AND NOTHING   */
/*   FOR ERRORN TO REPORT.                                                   */
    ipe = b_1.ip;
    jpe = b_1.jp;
/*                                      STACK RETURN ADDRESS */
    fpush_(&c__1);
    goto L190;
/* --R1 */
/*                                      NORMAL RETURN FROM IREAD */
L100:
/*                                      ! N15: THE DATUM IS COMPLETE */
    rd_eofhit = FALSE_;
    ret_val = *x;
    return ret_val;

/*                                      RECURSIVE RETURN */

L900:
    i__ = b_1.stack[b_1.ip - 1];
    if (i__ > 4) {
	goto L9000;
    }
    --b_1.ip;
    switch (i__) {
	case 1:  goto L100;
	case 2:  goto L220;
	case 3:  goto L310;
	case 4:  goto L340;
    }

/* --------------------------------------RECURSIVE PROCEDURE READ-S */

L190:
    it = ratom_(x, &c__1);
/* DEBUG      WRITE(LUNUTS,191) IT */
/* DEBUG191   FORMAT(' IT AT 190 = ',I4) */
L200:
    switch (it) {
	case 1:  goto L900;
	case 2:  goto L290;
	case 3:  goto L230;
	case 4:  goto L210;
	case 5:  goto L900;
    }
/*            A   (   )   '   . */
L210:
    fpush_(&c__2);
    ++b_1.brlev;
    goto L190;
/* --R2 */
L220:
    --b_1.brlev;
    i__1 = cons_(x, &b_1.nil);
    *x = cons_(&b_1.quote, &i__1);
    goto L900;
/*                                      ') OR '> ENCOUNTERED */
L230:
/*   P26: THE QUOTE'S ARGUMENT TURNED OUT TO BE A CLOSING PARENTHESIS, AS IN */
/*   (A ').  RATOM HAS COUNTED THE ) AND THIS PUTS THE LEVEL BACK, BECAUSE   */
/*   THE ) BELONGS TO THE LIST, NOT TO THE QUOTE -- BUT IT WAS NEVER GIVEN   */
/*   TO THE LIST.  FOR ] THE NEXT RATOM DELIVERS A VIRTUAL ) BY ITSELF       */
/*   (BRFLG); FOR A PLAIN ) NOTHING DID, SO THE LIST STAYED OPEN AND THE     */
/*   READER ATE THE REST OF THE INPUT.  ASK RATOM TO DELIVER IT AGAIN: THE   */
/*   VALUE IS (A 'NIL), AS (A '] ALREADY GAVE.                               */
    ++b_1.brlev;
    if (b_1.brflg == b_1.nil) {
	rd_reclose = TRUE_;
    }
    goto L900;

/* --------------------------------------RECURSIVE PROCEDURE READ-L */

L290:
    *s1 = b_1.nil;
    sn = b_1.nil;
L300:
/*   P1: SN -- THE LAST CELL OF THE LIST BEING BUILT -- IS A C STATIC, NOT A  */
/*   REGISTER.  X AND S1 ARE TEMP1 AND TEMP2, WHICH GARB RELOCATES, BUT SN WAS */
/*   SAVED ON THE A-STACK ONLY WHILE READ-L RECURSED.  RATOM MAKES ATOMS AND  */
/*   FLOATS, AND MATOM RUNS GARB(3) AND MKREAL GARB(2) OR (3) -- BOTH COMPACT */
/*   LIST SPACE -- SO AFTER A COLLECTION INSIDE A TOKEN SN NAMED THE CELL'S   */
/*   OLD ADDRESS, BY THEN A FREE CELL.  L360 HUNG THE NEXT ELEMENT ON THAT    */
/*   AND EVERY LATER ONE ON THE ORPHAN: THE LIST CAME BACK CUT OFF AT THE     */
/*   ELEMENT READ BEFORE THE COLLECTION, WITH NO ERROR -- A 1500-FLOAT LIST   */
/*   LOADED AS 587.  CONS RUNS ONLY GARB(0), WHICH MOVES NOTHING, SO THIS IS  */
/*   THE ONE CALL SN HAS TO BE ROOTED ACROSS.  SN IS NIL OR A CELL, WHICH THE */
/*   A-STACK RELOCATES CORRECTLY.                                             */
/*   APUSH DOES NOT PUSH WHEN THE A-STACK IS FULL -- IT LEAVES THE MARKER 16  */
/*   IN THE F-STACK INSTEAD -- SO AN UNCONDITIONAL APOP WOULD TAKE BACK A     */
/*   SLOT THAT IS NOT OURS.  THAT IS K5'S OVERFLOW; LEAVE BY ITS EXIT.        */
    i__ = b_1.jp;
    apush_(&sn);
    if (b_1.jp == i__) {
	goto L9000;
    }
    it = ratom_(x, &c__1);
    apop_(&sn);
/*                                      E-O-LIST */
    if (it == 3) {
	goto L390;
    }
/*                                      APPLY READ-S TO X */
/*                                      AND SET X = CONS(RESULT,NIL) */
    if (it == 1 || it == 5) {
	goto L320;
    }
    fpush_(&c__3);
    apush2_(s1, &sn);
    goto L200;
/* --R3 */
L310:
    apop2_(&sn, s1);
L320:
    *x = cons_(x, &b_1.nil);
/*                                      JUST INITIALIZE IF AT */
/*                                      BEGINNING OF LIST */
    if (*s1 == b_1.nil) {
	goto L330;
    }
/*                                      TAKE CARE OF TRUE DOT */
    if (it != 5 || carcdr_1.car[*x - 1] != b_1.dotat) {
	goto L360;
    }
    fpush_(&c__4);
    apush2_(s1, &sn);
L330:
    *s1 = *x;
    sn = *x;
    goto L300;
/* --R4 */
L340:
    apop2_(&sn, s1);
    y = carcdr_1.cdr[*x - 1];
    if (y <= a_1.natom || y > a_1.nfreet) {
	goto L350;
    }
    if (carcdr_1.cdr[y - 1] == b_1.nil) {
	*x = carcdr_1.car[y - 1];
    }
/* *SETC*350   CALL SETCDR(SN, X) */
L350:
    carcdr_1.cdr[sn - 1] = *x;
    goto L390;
/*                                      JUST APPEND X TO SN */
/*                                      AND GO ON LOOPING */
/* *SETC*360   CALL SETCDR(SN, X) */
L360:
    carcdr_1.cdr[sn - 1] = *x;
    sn = *x;
    goto L300;
/*                                      X = RETURN(S1) FROM READ-L */
L390:
    *x = *s1;
    goto L900;
/* --------------------------------------ERROR RETURNS */

/*  PDL OVERFLOW */
L9000:
    b_1.ip = ipe;
    b_1.jp = jpe;
/*   THE TAIL OF THE DATUM IS STILL IN THE INPUT AND WOULD OTHERWISE ARRIVE  */
/*   AT TOP LEVEL AS A STREAM OF STRAY CLOSE PARENTHESES.  RATOM TRACKS THE  */
/*   NESTING ITSELF WHEN CALLED WITH IOP = 1, SO READING ON UNTIL IT COMES   */
/*   BACK TO THE LEVEL IREAD STARTED AT DISCARDS EXACTLY THE REST OF THIS    */
/*   DATUM.  CHT = -1 IS END-OF-FILE; THE COUNTER IS A BACKSTOP.             */
    nswal = 0;
    while (b_1.brlev > a_1.numadd && b_1.cht != -1 && nswal < a_1.maxint) {
	++nswal;
	i__ = ratom_(x, &c__1);
    }
    b_1.brlev = a_1.numadd;
    *brstk = b_1.nil;
    b_1.brflg = b_1.nil;
    rd_eofhit = FALSE_;
/*   REPORT IT THE WAY EVERY OTHER STACK OVERFLOW IS REPORTED.  THE CALLERS  */
/*   IN LISPF4 TEST FOR THIS EXACTLY AS THEY TEST SUBPR'S INTERRUPT.         */
    b_1.errtyp = 12;
    b_1.ibreak = TRUE_;
    ret_val = b_1.nil;
    return ret_val;
} /* iread_ */

#undef s1
#undef brstk
#undef x


integer ratom_(integer *x, integer *iop)
{
    /* System generated locals */
    integer ret_val, i__1;

    /* Local variables */
    extern integer cons_(integer *, integer *);
    static doublereal d__;
    static integer i__, k;
    static doublereal r__, s;
    static integer idigs;
#define brstk   ((integer *)&b_1.temp3)  /* ((integer *)&b_1 + 7)  */
    static integer isign;
    extern /* Subroutine */ int shift_(integer *);
    extern integer matom_(integer *);
    static real s1;
    static integer isign3, ie, irflag, chtsav;
    static integer ndigm, ndige, nsgn3;
    extern integer mkreal_(real *), cname_(const char *);
    static integer new__;
    static doublereal sum[3];
    static doublereal div2;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/* ----- */

/*     IOP = 0        CALLED BY LISPF4 */
/*           1        CALLED BY IREAD - DON'T RETURN <, > */

/*     CHR            CURRENT CHAR */
/*     CHT            TYPE OF CURRENT CHAR */
/*         = -1        EOF */
/*            0        EOL */
/*           >0        TYPE RETURNED FROM GETCHT */
/*     IRFLAG           FLAG FOR RECOGNIZING NUMBERS */
/*     ISIGN           FLAG FOR RECOGNIZING SIGN OF NUMATOM */
/*     ISUM            COUNTER TO PICK UP VALUE OF NUMATOM */

/*     RATOM = 1      ATOM */
/*             2      (     (X = NIL) */
/*             3      )     (X = NIL) */
/*             4      '     (X = NIL) */
/*             5      .     (X = .) !! */
/* ----- */
    ret_val = 1;
    *x = b_1.nil;
    irflag = 1;
    isign = 1;
/*                                      ! P26: SEE IREAD'S L230 */
    if (rd_reclose) {
	rd_reclose = FALSE_;
	ret_val = 3;
	goto L2040;
    }
    if (b_1.brflg == b_1.nil) {
	goto L1010;
    }
    ret_val = 3;
    goto L2040;
/*                                      SKIP DELIMITERS */
L1000:
    shift_(&c__2);
L1010:
    if (rd_eofhit) {
	goto L7000;
    }
    if (b_1.cht <= 1) {
	goto L1000;
    }
    chtsav = b_1.cht;
    if (b_1.cht <= 5) {
	goto L2000;
    }
    if (b_1.cht >= 25) {
	b_1.cht = 10;
    }
    if (b_1.cht >= 13) {
	goto L4101;
    }
    i__ = b_1.cht - 5;
    switch (i__) {
	case 1:  goto L3000;
	case 2:  goto L3200;
	case 3:  goto L5000;
	case 4:  goto L4010;
	case 5:  goto L4100;
	case 6:  goto L4101;
	case 7:  goto L4000;
    }
/*            "    '    UBR  .    A    +    - */

/*                                      BREAK CHARACTERS */
/*                                      (  )  <  > */
/*                                      SET-UP THE RETURN VALUE */
L2000:
    ret_val = b_1.cht;
    if (b_1.cht >= 4) {
	ret_val = b_1.cht - 2;
    }
    if (*iop == 0) {
	goto L5000;
    }
/*                                      CALLED BY IREAD */
/*                                      - KEEP TRACK OF ( ) < > */
    i__ = b_1.cht - 1;
    switch (i__) {
	case 1:  goto L2020;
	case 2:  goto L2040;
	case 3:  goto L2010;
	case 4:  goto L2030;
    }
/* <                                    PUSH PARENTHESIS LEVEL */
L2010:
    *brstk = cons_(&b_1.brlev, brstk);
    b_1.brlev = a_1.numadd;
/* ( */
L2020:
    ++b_1.brlev;
    b_1.cht = 0;
    goto L6000;
/* >                                    BRFLG = T  WILL PREPARE FOR */
/*                                      VIRTUAL )'S */
L2030:
    b_1.brflg = b_1.t;
/* ) */
L2040:
    --b_1.brlev;
    b_1.cht = 0;
    if ((i__1 = b_1.brlev - a_1.numadd) < 0) {
	goto L2045;
    } else if (i__1 == 0) {
	goto L2050;
    } else {
	goto L6000;
    }
/*                                      ) OR > HAS BEEN ENCOUNTERED ON */
/*                                        TOP LEVEL - JUST RETURN NIL */
L2045:
    ret_val = 1;
    goto L2060;
/*                                      ONE SUPER-BRACKED IS MATCHED */
/*                                      - POP PREVIOUS PARENTHESIS LEVEL */
L2050:
    b_1.brlev = carcdr_1.car[*brstk - 1];
    *brstk = carcdr_1.cdr[*brstk - 1];
L2060:
    b_1.brflg = b_1.nil;
    return ret_val;
/* "                                    START OF STRING. READ */
/*                                       ALL OF IT. */
/*                                      ! M1: ENTRY 4 -- THE LINE, NOT THE */
/*                                      ! CARD, SO A STRING THAT OPENS AT */
/*                                      ! THE END OF A LINE DOES NOT START */
/*                                      ! WITH THE CARD'S BLANK PADDING */
L3000:
    shift_(&c__4);
    b_1.i1cons = matom_(&c__0);
/*                                      ! P19: SHIFT FLUSHES ABUFF TO THIS  */
/*                                      ! STRING WHEN IT FILLS              */
    rd_instr = b_1.i1cons != b_1.nil;
    i__1 = a_1.maxint;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	k = 1;
	if (b_1.cht == 6) {
	    goto L3100;
	}
	if (b_1.cht <= 0) {
	    k = 3;
	}
/*                                      ! N15: THE FILE ENDED INSIDE THE */
/*                                      ! STRING */
	if (b_1.cht == -1 && rd_eofhit) {
	    goto L3150;
	}
/* L3090: */
	shift_(&k);
    }
/*                                      WHOLE STRING READ */
L3100:
    shift_(&c__3);
    rd_instr = FALSE_;
    *x = b_1.i1cons;
    return ret_val;
L3150:
    rd_instr = FALSE_;
    b_1.errtyp = a_1.maxmes + 1;
    b_1.ibreak = TRUE_;
    *x = b_1.i1cons;
    goto L6000;
/* '                                    JUST SET-UP RETURN VALUE */
L3200:
    ret_val = 4;
    if (*iop == 0) {
	goto L5000;
    }
    shift_(&c__2);
    return ret_val;
/* -                                    MAY BE BEGINNING OF NUMBER */
L4000:
    isign = -1;
    goto L4101;
/* .                                    MAY BE BEGINNING OF NUMBER */
L4010:
    irflag = 2;
    goto L4101;
/* A */
L4100:
    irflag = 9;
    goto L4110;
/*                                      THIS LOOP READS UNTIL BREAK-CHAR */
/*                                      - IF THE ATOM CAN BE INTERPRETED */
/* N                                       AS A NUMBER, IT WILL. */
L4101:
    sum[0] = 0.f;
    sum[1] = 0.f;
    sum[2] = 0.f;
    idigs = 0;
    new__ = -13;
    div2 = 1.f;
    isign3 = 1;
/*   N16: A TOKEN STAYED NUMERIC WHILE EVERY CHARACTER WAS A DIGIT, `.', `+',  */
/*   `-' OR `E', WITH NO DIGIT REQUIRED -- THE LEADING SIGN OR POINT IS       */
/*   ACCUMULATED BELOW AS A DIGIT 0 -- SO -E, .E, +., -. AND +E5 READ AS ZERO, */
/*   1E AND 1E+ AS 1., AND 1E+-2 AS .01.  THE PRINTER'S ESCAPE TEST (NUMLIK   */
/*   IN PRINAT) DOES REQUIRE A DIGIT, SO AN ATOM WITH ONE OF THOSE NAMES      */
/*   PRINTED BARE AND CAME BACK FROM MAKEFILE/LOAD AS A NUMBER.  COUNT THE    */
/*   REAL DIGITS OF THE MANTISSA (NDIGM) AND OF THE EXPONENT (NDIGE) AND THE  */
/*   SIGNS AFTER E (NSGN3): A NUMBER NEEDS A MANTISSA DIGIT, AN E NEEDS A     */
/*   DIGIT AFTER IT, AND AN E TAKES AT MOST ONE SIGN, BEFORE ITS DIGITS.      */
/*   ANYTHING ELSE IS A LITERAL ATOM, AS IN INTERLISP.                         */
    ndigm = 0;
    if (b_1.cht >= 13 && b_1.cht < 23) {
	ndigm = 1;
    }
    ndige = 0;
    nsgn3 = 0;
    if (b_1.cht < 13) {
	b_1.cht = 13;
    }
L4105:
    sum[irflag - 1] = sum[irflag - 1] * 10.f + (real) (b_1.cht - 13);
L4110:
    shift_(&c__1);
    if (b_1.cht < 9) {
	goto L4500;
    }
    if (irflag > 3) {
	goto L4110;
    }
    if (b_1.cht >= 13 && b_1.cht < 23) {
	goto L4200;
    }
    if (b_1.cht >= 13) {
	b_1.cht += -12;
    }
    i__ = b_1.cht - 8;
    switch (i__) {
	case 1:  goto L4120;
	case 2:  goto L4100;
	case 3:  goto L4140;
	case 4:  goto L4150;
	case 5:  goto L4130;
	case 6:  goto L4100;
    }
/* .                                    ALLOWED IF IRFLAG = 1 */
L4120:
    if (irflag > 1) {
	goto L4100;
    }
    irflag = 2;
    goto L4110;
/* E                                    ALLOWED IF IRFLAG = 1 OR 2 */
L4130:
    if (irflag > 2) {
	goto L4100;
    }
    irflag = 3;
    goto L4110;
/* +                                    ALLOWED IF IRFLAG = 3 */
/*                                      ! N16: ONCE, AND BEFORE THE DIGITS */
L4140:
    if (irflag != 3 || nsgn3 > 0 || ndige > 0) {
	goto L4100;
    }
    ++nsgn3;
    goto L4110;
/* -                                    ALLOWED IF IRFLAG = 3 */
L4150:
    if (irflag != 3 || nsgn3 > 0 || ndige > 0) {
	goto L4100;
    }
    ++nsgn3;
    isign3 = -1;
    goto L4110;
/* DIGIT */
L4200:
    if (irflag == 3) {
	++ndige;
    } else {
	++ndigm;
    }
    if (irflag == 1 && sum[0] > 0.f) {
	++idigs;
    }
    if (irflag == 2 && sum[0] + sum[1] == 0.f) {
	--idigs;
    }
/*   P24: DIV2 WAS A REAL.  AFTER 39 FRACTION DIGITS IT WAS +INF AND THE     */
/*   WHOLE FRACTION DIVIDED AWAY TO ZERO -- PI TO 50 PLACES READ AS 3. --    */
/*   AND PAST 308 DIGITS THE SUM WAS INF TOO, INF/INF, WHICH MKREAL CLAMPS   */
/*   TO FLT_MAX.  IT IS A DOUBLEREAL NOW, AND ONCE THE FRACTION HOLDS 30     */
/*   SIGNIFICANT DIGITS (LEADING ZEROS DO NOT COUNT -- AN EXPONENT MAY BRING */
/*   THEM BACK) THE REST ARE READ BUT NOT ACCUMULATED: THEY ARE FAR BELOW    */
/*   WHAT A REAL CAN HOLD.  DIV2 ITSELF STOPS SHORT OF OVERFLOW.             */
    if (irflag == 2) {
	if (sum[1] >= 1e30 || div2 >= 1e300) {
	    goto L4110;
	}
	div2 *= 10.;
    }
    goto L4105;
/*                                      END OF NUMBER */
L4500:
    if (irflag > 3) {
	goto L5100;
    }
    if (chtsav <= 12 && b_1.abup1 == 1) {
	goto L5100;
    }
/*                                      ! N16: NO DIGIT, OR AN EMPTY EXPONENT */
    if (ndigm == 0 || (irflag == 3 && ndige == 0)) {
	goto L5100;
    }
/*                                      REAL NUMBER */
    r__ = sum[0] + sum[1] / div2;
/*   F3: the zero test used to run before IRFLAG -- the flag that records    */
/*   whether the atom held a '.' or an 'E' -- was ever consulted, so every   */
/*   float literal worth zero (0.0, -0.0, .0, 0E5) came back as the small    */
/*   integer 0.  D12 made the printer write a float zero as "0."; without    */
/*   this the reader turned it straight back into an integer, so PRINT/READ  */
/*   -- and therefore MAKEFILE/LOAD -- changed the type of every float zero. */
/*   IRFLAG is 1 for plain digits, 2 after a '.', 3 after an 'E'.            */
    if (r__ == 0.f) {
	if (irflag == 1) {
	    *x = a_1.numadd;
	    goto L6000;
	}
	s1 = 0.f;
	if (isign < 0) {
	    s1 = -s1;
	}
	*x = mkreal_(&s1);
	goto L6000;
    }
    *x = a_1.numadd;
/*   E16: SUM(3) accumulates the exponent digits as a DOUBLEREAL, so a      */
/*   20-digit exponent gives 1e20.  Converting that to INTEGER is undefined */
/*   behaviour, and negating the INT_MIN x86 in fact produces is undefined  */
/*   again.  IPOWER is 50 and the two clamps below already bound IE, so     */
/*   clamping first changes no accepted result.                             */
    if (sum[2] > (doublereal) a_1.ipower) {
	sum[2] = (doublereal) a_1.ipower;
    }
    ie = isign3 * (integer) sum[2];
    if (ie > a_1.ipower - idigs) {
	ie = a_1.ipower - idigs;
    }
    if (ie < -a_1.ipower - idigs) {
	ie = -a_1.ipower - idigs;
    }
L4515:
    if (ie < 0) {
	goto L4520;
    } else if (ie == 0) {
	goto L4590;
    } else {
	goto L4530;
    }
L4520:
    ++ie;
    r__ /= 10.f;
    goto L4515;
L4530:
    --ie;
    r__ *= 10.f;
    goto L4515;
/*                                      SMALL NUMBER */
L4590:
    s = r__;
    if (isign < 0) {
	s = -r__;
    }
    d__ = (doublereal) a_1.ismall;
    if (irflag > 1 || r__ > d__) {
	goto L4591;
    }
    *x = (integer) s + a_1.numadd;
    goto L6000;
L4591:
    s1 = s;
    *x = mkreal_(&s1);
    goto L6000;
/*                                      USER BREAK CHARACTER */
L5000:
    shift_(&c__1);
/*                                      RETURN STRING OR LITATOM */
L5100:
/*   P19: THE TOKEN OUTGREW ABUFF AND SHIFT HAS BEEN COLLECTING IT IN A      */
/*   STRING (SEE L1001).  ADD WHAT IS STILL IN ABUFF AND RETURN THE STRING.  */
    if (rd_longtok) {
	rd_longtok = FALSE_;
	if (b_1.i1cons != b_1.nil && b_1.abup1 > 0) {
	    if (b_1.dreg[3] == b_1.t) {
		upcase_(b_1.abuff, &b_1.abup1);
	    }
	    i__1 = -b_1.abup1;
	    if (b_1.nil != matom_(&i__1)) {
		--a_1.natomp;
		b_1.pnp[a_1.natomp] = b_1.pnp[a_1.natomp + 1];
	    }
	}
	*x = b_1.i1cons;
	goto L6000;
    }
    *x = matom_(&b_1.abup1);
/*                                      SIGNAL IF IT IS A  .  WITHOUT  % */
    if (*x == b_1.dotat && chtsav == 9) {
	ret_val = 5;
    }
L6000:
    b_1.abup1 = 0;
/*                                      ! P19: A LONG TOKEN THAT TURNED OUT */
/*                                      ! TO BE A NUMBER LEAVES NO STRING   */
    rd_longtok = FALSE_;
    return ret_val;
/*                                      ! N15: END OF THE FILE LOAD OR */
/*                                      ! READFILE IS READING.  INSIDE A */
/*                                      ! FORM (OR AFTER A QUOTE), SAY SO AND */
/*                                      ! CLOSE ONE LEVEL PER CALL UNTIL */
/*                                      ! IREAD HAS ITS DATUM; BETWEEN DATA, */
/*                                      ! RETURN THE ATOM STOP. */
L7000:
    if (*iop != 0 && b_1.brlev > a_1.numadd) {
	b_1.errtyp = a_1.maxmes + 1;
	b_1.ibreak = TRUE_;
	ret_val = 3;
	goto L2040;
    }
    rd_eofhit = FALSE_;
    *x = cname_("STOP");
    goto L6000;
} /* ratom_ */

#undef brstk


/* Subroutine */ int shift_(integer *i__)
{
    /* System generated locals */
    integer i__1;

    /* Local variables */
    static integer ieof, j;
    static logical tokmod;
    extern integer matom_(integer *), getcht_(integer *);
    extern /* Subroutine */ int rew_(integer *), rda1_(integer *, integer *,
	    integer *, integer *, integer *), mess_(integer *), lspex_(void);

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/* ----- */
/*     I = 1       STORE PREVIOUS CHAR */
/*         2       DON'T STORE IT */
/*         3       STORE IN PNAME */
/*         4       DON'T STORE IT, BUT READ THE LINE, NOT THE CARD (M1) */

/*     IFLG2 = T   READ FROM PRBUFF   (CALLED BY PACK) */
/*             NIL READ FROM LUNIN    (CALLED BY RATOM) */
/* ----- */
/*   M1: TWO KINDS OF CALLER SHARE THIS ROUTINE, AND THEY WANT DIFFERENT     */
/*   THINGS AT THE END OF A LINE.  THE TOKEN SCANNER (RATOM'S ATOM AND       */
/*   STRING LOOPS, ENTRIES 1, 3 AND 4) WANTS THE LINE: THE BLANKS RDA1 PADS  */
/*   A SHORT CARD WITH ARE NOT INPUT, AND DELIVERING THEM IS WHAT MADE A     */
/*   STRING SPANNING A NEWLINE 144 CHARACTERS LONG (K1).  THE CARD-LEVEL     */
/*   READERS (READC, READP, IOTAB 2 -- ENTRY 2) WANT THE CARD: RSTRING       */
/*   REWINDS IT WITH (READPOS 1) AND COLLECTS COLUMNS 1..N WITH READC,       */
/*   TRUSTING THAT THE PADDING IS THERE.  K1 STOPPED EVERY ENTRY AT THE END  */
/*   OF THE LINE, SO READC AT THAT POINT FELL THROUGH 1200 TWICE AND CAME    */
/*   BACK WITH A CHARACTER FROM THE NEXT LINE, AND RSTRING'S LOOP -- WHOSE   */
/*   GUARD IS (READPOS), RESET TO 1 BY THE REFILL -- ATE STANDARD INPUT.     */
/*   THE ENTRY CODE ALREADY SEPARATES THE TWO, SO RECORD IT HERE.            */
    tokmod = *i__ != 2;

/* L1000: */
    switch (*i__) {
	case 1:  goto L1001;
	case 2:  goto L1010;
	case 3:  goto L1003;
	case 4:  goto L1010;
    }
/*                                      STORE PREVIOUS CHAR */
L1001:
/*   P19: ABUFF HOLDS IOBUFF (160) CHARACTERS AND THIS STORE HAD NO BOUND.   */
/*   IT NEEDED NONE WHILE A TOKEN ENDED AT THE EDGE OF THE CARD; K1 MADE A   */
/*   CUT CARD CONTINUE THE TOKEN AND N41 MADE A % AT A LINE END CONTINUE IT, */
/*   AND A STRING IS FLUSHED TO PNAME ONLY AT A LINE END (ENTRY 3), SO 161   */
/*   CHARACTERS OF EITHER ON ONE LINE RAN ON THROUGH RDBUFF, PRBUFF, BUFF,   */
/*   THE MESSAGE TABLE AND THE PNAME POINTER -- A 300-CHARACTER STRING CAME  */
/*   BACK MANGLED AND A 3000-CHARACTER ATOM WAS A SIGSEGV.  WHEN THE BUFFER  */
/*   IS FULL, MOVE IT TO PNAME FIRST:                                        */
/*     - INSIDE A STRING (RD_INSTR), APPEND IT TO THE STRING, AS 1003 DOES;  */
/*     - IN ANY OTHER TOKEN, START A STRING WITH IT (RD_LONGTOK) AND APPEND  */
/*       TO THAT FROM THEN ON.  RATOM RETURNS THE STRING AT 5100 -- A NAME   */
/*       LONGER THAN ABUFF CANNOT BE A LITERAL ATOM, AND PACK ALREADY        */
/*       ANSWERS A STRING FOR ONE (L12525 IN LISPF41).                       */
/*   I1CONS HOLDS THE STRING IN BOTH CASES; NOTHING CONSES INSIDE A TOKEN.   */
/*   IN PACK MODE (IFLG2) THE TEXT IS AT MOST IOBUFF LONG AND NEVER GETS     */
/*   HERE FULL.                                                              */
    if (b_1.abup1 >= b_1.iobuff) {
	if (! rd_instr && b_1.dreg[3] == b_1.t) {
	    upcase_(b_1.abuff, &b_1.abup1);
	}
	i__1 = -b_1.abup1;
	if (! rd_instr && ! rd_longtok) {
	    rd_longtok = TRUE_;
	    b_1.i1cons = matom_(&i__1);
	} else if (b_1.i1cons != b_1.nil && b_1.nil != matom_(&i__1)) {
	    --a_1.natomp;
	    b_1.pnp[a_1.natomp] = b_1.pnp[a_1.natomp + 1];
	}
	b_1.abup1 = 0;
    }
    ++b_1.abup1;
    b_1.abuff[b_1.abup1 - 1] = b_1.chr;
L1010:
    if (b_1.iflg2 != b_1.nil) {
	goto L2000;
    }
    goto L1100;
/*                                      STORE IN PNAME */
L1003:
    i__1 = -b_1.abup1;
    if (b_1.nil == matom_(&i__1)) {
	goto L1100;
    }
    --a_1.natomp;
    b_1.pnp[a_1.natomp] = b_1.pnp[a_1.natomp + 1];
/*                                      NOW CALLED BY RATOM */
L1100:
/*   K1: STOP AT THE END OF WHAT WAS REALLY ON THE LINE, NOT AT THE END OF   */
/*   THE CARD, SO THE BLANKS RDA1 PADS A SHORT LINE WITH ARE NOT DELIVERED   */
/*   AS INPUT -- A STRING SPANNING A NEWLINE USED TO SWALLOW ALL OF THEM.    */
/*   M1: ... BUT ONLY FOR THE TOKEN SCANNER.  THE CARD READERS GET THE CARD. */
    if (b_1.rdpos > b_1.margr || (tokmod && b_1.rdpos > rd_lineend)) {
	goto L1200;
    }
    b_1.chr = b_1.rdbuff[b_1.rdpos - 1];
    ++b_1.rdpos;
/*                                      WAS PREVIOUS CHAR  % */
/*                                       THEN WE MUST HAVE COME */
/*                                        FROM DOWN BELOW. */
    if (b_1.cht != 23) {
	goto L1150;
    }
/*   K9: AN ESCAPED CHARACTER IS ALPHANUMERIC -- THAT IS WHAT THE ESCAPE IS */
/*   FOR -- BUT `+', `-' AND THE TEN DIGITS USED TO KEEP THE TYPE THAT MAKES */
/*   RATOM READ THEM AS PART OF A NUMBER, SO %5 WAS THE NUMBER 5 AND THERE   */
/*   WAS NO WAY TO WRITE A LITERAL ATOM THAT LOOKS LIKE ONE.  EVERY OTHER    */
/*   SPECIAL CHARACTER ESCAPED CORRECTLY (%( %" %. %[ %' ALL ROUND-TRIP),    */
/*   AND INTERLISP READS %5 AS THE LITATOM 5, WHICH IS WHAT USERSGUIDE       */
/*   PROMISES.  RATOM'S NUMBER SCANNER KEYS ON CHT, SO TYPE 10 IS ENOUGH.    */
    b_1.cht = 10;
    return 0;
L1150:
    b_1.cht = getcht_(&b_1.chr);
/*   I7: CHTAB HOLDS ONE CHARACTER PER TYPE AND THE EXPONENT MARKER IS `E',   */
/*   SO 1.5e3 WAS CLASSIFIED AS AN ORDINARY LETTER AND READ AS A LITERAL      */
/*   ATOM.  MATOM UPSHIFTS THE TOKEN LONG AFTER RATOM HAS DECIDED IT IS NOT A */
/*   NUMBER, SO THE DIAGNOSTIC EVEN NAMED 1.5E3 -- A FORM THE READER ACCEPTS  */
/*   AND THE PRINTER PRODUCES.  WHEN THE UPSHIFT OPTION IS ON (DREG(4) = T),  */
/*   LET A LOWERCASE LETTER TAKE ITS UPPERCASE COUNTERPART'S TYPE.  ONLY THE  */
/*   DEFAULT TYPE 10 IS PROMOTED, SO A CHTAB ENTRY SET TO A LOWERCASE         */
/*   CHARACTER STILL MEANS WHAT IT SAYS.  AS SHIPPED, `E' IS THE ONLY ENTRY   */
/*   THIS CAN REACH -- %, ~, # AND " HAVE NO LOWERCASE FORM.                  */
    if (b_1.cht == 10 && b_1.dreg[3] == b_1.t) {
	j = b_1.chr;
	upcase_(&j, &c__1);
	if (j != b_1.chr) {
	    b_1.cht = getcht_(&j);
	}
    }
/*                                      DON'T RETURN IF  %  IS READ */
    if (b_1.cht == 23) {
	goto L1100;
    }
/*                                      INPUT BREAK ? */
    if (b_1.cht != 24) {
	goto L1160;
    }
    b_1.errtyp = 27;
    b_1.ibreak = TRUE_;
    b_1.cht = 10;
L1160:
    return 0;
/*                                      NEW LINE */
/*                                      ** THIS IS THE ONLY CALL TO RDA1 */
L1200:
/*   K1: THE CARD IN RDBUFF IS SPENT.  IF THE LINE IT HELD REALLY ENDED,     */
/*   HAND OVER THE END-OF-LINE NOW AND READ THE NEXT CARD ONLY WHEN A        */
/*   CHARACTER IS ACTUALLY ASKED FOR.  READING IT HERE WOULD SWALLOW A LINE  */
/*   THAT SOMETHING ELSE IS ABOUT TO TAKE: A UNIT SWITCH (INUNIT, IOTAB 1)   */
/*   OR MESS, WHICH READS THE MESSAGE TABLE STRAIGHT OFF SYSATOMS WITH RDA4  */
/*   THE MOMENT IREAD HAS FINISHED THE ATOM TABLE.                           */
    if (! rd_linecut && ! rd_eolsent) {
	rd_eolsent = TRUE_;
/*   N41: A % AT THE VERY END OF A LINE USED TO BE OVERWRITTEN BY THE END-  */
/*   OF-LINE SEPARATOR: (QUOTE AB% / CD) READ AS AB, THE ESCAPE GONE AND    */
/*   THE LINE END STILL ENDING THE TOKEN.  (BEFORE K1 IT ESCAPED THE CARD'S */
/*   PADDING BLANK, GIVING "AB ".)  NO ATOM CAN HOLD A LINE END, AND A      */
/*   STRING THAT SPANS ONE DROPS IT ("ABC / DEF" IS "ABCDEF"), SO THE       */
/*   ESCAPE NOW DOES THE SAME: IT IS SPENT ON THE LINE END, WHICH IS NOT    */
/*   DELIVERED, AND THE TOKEN CONTINUES WITH THE NEXT LINE, WHOSE FIRST     */
/*   CHARACTER IS READ NORMALLY.  ONLY THE TOKEN SCANNER ESCAPES.            */
	if (b_1.cht == 23 && tokmod) {
	    b_1.cht = 10;
	    goto L1200;
	}
	b_1.cht = 0;
	return 0;
    }
    rda1_(&b_1.lunin, b_1.rdbuff, &c__1, &b_1.margr, &ieof);
/* DEBUG      WRITE(LUNUTS,1201)(RDBUFF(IIII),IIII=1,6) */
/* DEBUG1201  FORMAT(' RDBUFF=',6A5) */
    if (ieof == 2) {
	goto L1300;
    }
    b_1.rdpos = b_1.lmargr;
    rd_eolsent = FALSE_;
/*   THE CARD BEFORE THIS ONE FILLED UP BEFORE ITS LINE ENDED, SO THIS IS A  */
/*   CONTINUATION OF THAT LINE RATHER THAN A NEW ONE, AND CHT IS LEFT ALONE  */
/*   SO A PENDING % STILL APPLIES.  DELIVERING AN END-OF-LINE HERE IS WHAT   */
/*   USED TO SPLIT A TOKEN CROSSING COLUMN MARGR INTO TWO ATOMS.             */
    goto L1100;
/*                                      E-O-FILE */
L1300:
    if (sysgen && b_1.lunin == b_1.lunsys) {
	fprintf(stderr, "SYSATOMS ended in the middle of the atom table.\n");
	exit(1);
    }
    if (b_1.lunin != b_1.lunins) {
	goto L1350;
    }
    mess_(&c__32);
    lspex_();
/*                                      ... BUT NOT ON LUNINS */
/*                                       SWITCH BACK TO LUNINS */
L1350:
/*                                      ! N15: THE FILE LOAD OR READFILE IS */
/*                                      ! READING HAS ENDED.  RATOM READS NO */
/*                                      ! MORE FOR THIS DATUM, AND THE UNIT */
/*                                      ! STAYS SELECTED -- NOT REWOUND -- SO */
/*                                      ! A FORM IN THE FILE THAT READ PAST  */
/*                                      ! ITS END STILL LEAVES LOAD'S NEXT   */
/*                                      ! READ AT THE END, NOT AT THE        */
/*                                      ! TERMINAL.  A SECOND END-OF-FILE    */
/*                                      ! THAT NO READ HAS TAKEN (READC IN A */
/*                                      ! LOOP) FALLS THROUGH TO THE OLD     */
/*                                      ! SWITCH, SO IT CANNOT SPIN.         */
    if (rd_eofunit != 0 && b_1.lunin == rd_eofunit && ! rd_eofhit) {
	rd_eofhit = TRUE_;
	b_1.cht = -1;
	return 0;
    }
    if (b_1.lunin != b_1.lunins) {
	rew_(&b_1.lunin);
    }
    b_1.lunin = b_1.lunins;
    b_1.cht = -1;
    return 0;
/* ---------------------------------------------------------- */
/*                                      NOW CALLED BY PACK */

/*                                      HERE WE MAY RETURN IN CHT: */
/*                                       SEP. + - . DIGIT LETTER */

/*                                      ARG2 = MAX PRTPOS */

L2000:
    if (b_1.prtpos <= b_1.arg2) {
	goto L2010;
    }
    b_1.cht = 0;
    return 0;
L2010:
    b_1.chr = b_1.prbuff[b_1.prtpos - 1];
    ++b_1.prtpos;
    b_1.cht = 10;
    j = getcht_(&b_1.chr);
    if ((j >= 9 && j < 23) || j >= 25) {
	b_1.cht = j;
    }
    return 0;
} /* shift_ */

integer garb_(integer *gbctyp)
{
    /* System generated locals */
    integer s__1;
    integer ret_val, i__1, i__2;

    /* Local variables */
    static integer icar, icdr, ireg;
#define args   ((integer *)&b_1.arg)  /* ((integer *)&b_1)  */
    static integer inds[3], ibot, lens[3], iret;
    extern /* Subroutine */ int mess_(integer *);
    static integer itop, isum, i__, j, n, s;
    extern /* Subroutine */ int markl_(integer *, integer *, integer *),
	    lispf4_(integer *), lspex_(void);
    static integer jb, is;
#define jpname  ((integer *) b_1.pname)   /* ((integer *)&b_1 + 1122)  */
#define ipname  ((integer *) b_1.pname)   /* ((integer *)&b_1 + 1122)   */
    static integer arrlst;
    static integer inreal, ispare;
    extern /* Subroutine */ int arrutl_(integer *, integer *, integer *, 
	    integer *, integer *);
    static integer natomo, numove, messnr;
    extern /* Subroutine */ int rehash_(void), terpri_(void), priint_(integer 
	    *);
    static integer ich, len, ipl, max__, njp, ret, ind1, ind2;
#define SAV_PRBUFLEN ((integer)(sizeof b_1.prbuff / sizeof b_1.prbuff[0]))
    integer sav_prtpos, sav_i, sav_prbuff[sizeof b_1.prbuff / sizeof b_1.prbuff[0]];
    clock_t gc_t0 = clock();

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*               GARB(GBCTYP) PERFORM GARBAGE COLLECTION DEPENDING ON GBC */
/*       GBCTYP = 0      NORMAL GBC, LIST CELLS ONLY (CALLED FROM CONS) */
/*                1      LIST COMPACTING (CALLED FROM ROLLOUT) */
/*                2      BIG NUMBERS COMPACTING (CALLED FROM MKNUM) */
/*                3      BIG NUMBERS AND ATOMS  (CALLED FROM MKATOM) */

/* STEP 1: MARK ACTIVE CELLS AND ATOMS BY NEGATIVE CDR. */
/*         IF FLOATING NUMBER GBC, MARK IN PNP. */
/*         IF GBCTYP < 1 GO TO STEP 2. */
/* STEP 3: LIST COMPACTING (GBCTYP = 1,2,3) */
/*         MOVE ACTIVE CAR,CDR TO TOP OF FREE STORAGE AND RESET CDR. */
/*         LEAVE NEW ADRESS IN CDR OF MOVED CELL. */
/*         IF GBCTYP < 2 GO TO STEP 2. */
/* STEP 5: FLOATING NUMBER GBC AND COMPACTING (GBCTYP = 2,3) */
/*         MOVE ACTIVE NUMBERS (MARKED IN PNP) TO TOP OF PNAME. */
/*         LEAVE NEW ADRESS IN OLD (LOWER) PNAME */
/*         RESET PNP */
/*         IF GBCTYP < 3 GO TO STEP 2. */
/* STEP 4: ATOM GBC AND COMPACTING (GBCTYP = 3) */
/*         MOVE ACTIVE ATOMS TO LOWER ATOM AREA (LOWER CAR,CDR) */
/*         LEAVE NEW ADRESS IN (NEGATIVE) HTAB AND RESET CDR. */
/* STEP 2: RESET CDR OF MARKED ATOMS. */
/*         IF GBCTYP < 1 GO TO STEP 7. */
/* STEP 6: RESTORE MOVED POINTERS (GBCTYP = 1,2,3) */
/*         CHECK ALL LIST POINTERS AND CHANGE TO */
/*         NEW VALUE IF MOVED. */
/* STEP 7: CLEAR MEMORY */
/*         MAKE FREE LIST */
/*         GBCTYP = 3: REHASH ALL SAVED ATOMS */
/*         RETURN */

/*             SAVE THE PRINTER'S STATE. */

/*       A GARB CAN BE TRIGGERED BY ANY ALLOCATION, INCLUDING ONE MADE */
/*       FROM INSIDE UNPACK, WHICH WALKS PRBUFF BACKWARDS USING PRTPOS */
/*       AS ITS CURSOR AND CONSES AS IT GOES.  BOTH MESSAGE SITES BELOW */
/*       PRINT THROUGH PRBUFF, AND THE EPILOGUE ASSIGNS PRTPOS, SO A */
/*       COLLECTION LANDING INSIDE UNPACK USED TO DESTROY ITS CURSOR AND */
/*       ITS BUFFER -- UNPACK THEN RETURNED A WRONG ANSWER.  THE */
/*       COLLECTOR MUST BE TRANSPARENT TO THE PRINTER, SO SAVE BOTH HERE */
/*       AND RESTORE THEM AT THE RETURN. */
    sav_prtpos = b_1.prtpos;
    for (sav_i = 0; sav_i < SAV_PRBUFLEN; ++sav_i) {
	sav_prbuff[sav_i] = b_1.prbuff[sav_i];
    }

/* STEP 1: */

/*             TRACE FROM ARG,ARG2,ARG3,FORM,ALIST,TEMP1,TEMP2,TEMP3, */
/*                        I1CONS,I2CONS; A-STACK; THE ATOMS. */
/*             ARG - I2CONS = ARGS(1) - ARGS(NARGS) */
    arrlst = b_1.nil;
    inreal = a_1.bytes / a_1.jbytes;
    njp = b_1.jp;
    isum = 0;
    ispare = b_1.nil;
/* THE STACK */
    i__ = 1;
L177:
    s = jaan_1.jack[i__ - 1];
    if (s <= 0) {
	goto L179;
    }
    ret = 6;
    goto L30;
/* R-6 */
L178:
    s = jaan_1.jill[i__ - 1];
    ret = 7;
    goto L30;
/* R-7 */
L179:
    ++i__;
    if (i__ <= jaan_1.tops) {
	goto L177;
    }
/* ARG-I2CONS */
    ret = 1;
    i__ = 1;
L91:
    s = args[i__ - 1];
    goto L30;
L1:
    ++i__;
    if (i__ <= b_1.nargs) {
	goto L91;
    }
/* A-STACK */
/* L13: */
    if (b_1.jp > a_1.nstack) {
	goto L16;
    }
/* L14: */
    ret = 2;
    i__ = b_1.jp;
L92:
    s = b_1.stack[i__ - 1];
    goto L30;
L3:
    ++i__;
    if (i__ <= a_1.nstack) {
	goto L92;
    }
/* ATOMS */
L16:
    i__ = 1;
L93:
    ret = 3;
    s__1 = carcdr_1.car[i__ - 1];
    if (s__1 == b_1.string || s__1 == b_1.substr || s__1 == b_1.array || 
	    carcdr_1.cdr[i__ - 1] < 0) {
	goto L5;
    }
    s = carcdr_1.car[i__ - 1];
    goto L30;
L4:
    s = carcdr_1.cdr[i__ - 1];
    ret = 4;
    goto L30;
L5:
    ++i__;
    if (i__ <= a_1.natomp) {
	goto L93;
    }
/* ARRAYS */
    ret = 5;
L6:
    if (arrlst <= b_1.nil) {
	goto L99;
    }
    s = arrlst;
    arrlst = -carcdr_1.cdr[s - 1];
/* *SETC*      CALL SETCDR(S, -NIL) */
    carcdr_1.cdr[s - 1] = -b_1.nil;
/*   G2: IND1/LEN ARE STATIC.  IF ARRUTL EVER DECLINES TO STORE, A STALE PAIR */
/*   MUST NOT DRIVE THE LOOP BELOW -- ZERO MEANS "EMPTY", WHICH IS SAFE.  SAME */
/*   PRECAUTION AS MOVE ALREADY TAKES.                                         */
    ind1 = 0;
    len = 0;
    arrutl_(&s, &c__3, &c__1, &ind1, &len);
    ind2 = ind1 + len;
L7:
    if (ind1 == ind2) {
	goto L6;
    }
    s = jpname[ind1 - 1];
    ++ind1;
    goto L30;
L99:
    if (*gbctyp <= 0) {
	goto L200;
    } else {
	goto L300;
    }
/*             MARKL */
/*             RECURSIVE ROUTINE FOR MARKING LISTS */
/*             MARKL MAY CALL SUBROUTINE MARKL (NON-RECURSIVE ROUTINE) */

/*             RETURNPOINTS FOR MARKL */
L20:
    switch (ret) {
	case 1:  goto L1;
	case 2:  goto L3;
	case 3:  goto L4;
	case 4:  goto L5;
	case 5:  goto L7;
	case 6:  goto L178;
	case 7:  goto L179;
    }
/*                                      MARK WHAT  S  POINTS AT */
L30:
    if (s <= b_1.t) {
	goto L50;
    }
    if (s > a_1.nfreet) {
	goto L45;
    }
    icdr = carcdr_1.cdr[s - 1];
    if (icdr < 0) {
	goto L50;
    }
/*                                      AN ARRAY? */
    if (carcdr_1.car[s - 1] != b_1.array || s > a_1.natom) {
	goto L32;
    }
/* *SETC*      CALL SETCDR(S, -ARRLST) */
    carcdr_1.cdr[s - 1] = -arrlst;
    arrlst = s;
    goto L50;
L32:
    if (b_1.ip < b_1.jp - 1) {
	goto L35;
    }
/*                                      RECURSION IN MARKL TOO DEEP */
/*                                      CALL SUBROUTINE MARKL */
    if (isum == 1 || b_1.dreg[0] == b_1.nil) {
	goto L31;
    }
    isum = 1;
    mess_(&c__24);
L31:
    markl_(&s, gbctyp, &arrlst);
    goto L50;
/*                                      STACK SPACE LEFT. START MARKING */
/* *SETC*35    CALL SETCDR(S, -ICDR) */
L35:
    carcdr_1.cdr[s - 1] = -icdr;
    --b_1.jp;
    b_1.stack[b_1.jp - 1] = icdr;
/*                                      MARK CAR */
    s = carcdr_1.car[s - 1];
    goto L30;
/*                                      MARK A NUMBER */
L45:
    if (s > a_1.bignum || *gbctyp < 2) {
	goto L50;
    }
    is = s - a_1.nfreet;
    if (b_1.pnp[is - 1] > 0) {
	b_1.pnp[is - 1] = -b_1.pnp[is - 1];
    }
/*                                      RECURSIVE RETURN */
L50:
    if (b_1.jp == njp) {
	goto L20;
    }
    s = b_1.stack[b_1.jp - 1];
/*                                      MARK CDR */
    ++b_1.jp;
    goto L30;

/* STEP 3: LIST COMPACTING ROUTINE */

L300:
    ibot = a_1.nfreeb;
    itop = a_1.nfreet;
/*             STEP ONE. MOVE ACTIVE CELLS TO THE TOP OF FS */
L301:
    if (carcdr_1.cdr[itop - 1] >= 0) {
	goto L315;
    }
/* *SETC*      CALL SETCDR(ITOP, -CDR(ITOP)) */
    carcdr_1.cdr[itop - 1] = -carcdr_1.cdr[itop - 1];
L306:
    --itop;
    if (ibot - itop >= 0) {
	goto L328;
    } else {
	goto L301;
    }
L315:
    if (carcdr_1.cdr[ibot - 1] < 0) {
	goto L325;
    }
/* L320: */
    ++ibot;
    if (ibot - itop >= 0) {
	goto L330;
    } else {
	goto L315;
    }
/* *SETC*325   CALL SETCAR(ITOP,CAR(IBOT)) */
L325:
    carcdr_1.car[itop - 1] = carcdr_1.car[ibot - 1];
/* *SETC*      CALL SETCDR(ITOP,-CDR(IBOT)) */
    carcdr_1.cdr[itop - 1] = -carcdr_1.cdr[ibot - 1];
/* *SETC*      CALL SETCDR(IBOT,ITOP) */
    carcdr_1.cdr[ibot - 1] = itop;
    ++ibot;
    goto L306;
L328:
    if (carcdr_1.cdr[itop - 1] >= 0) {
	goto L330;
    }
/* *SETC*329   CALL SETCDR(ITOP,-CDR(ITOP)) */
/* L329: */
    carcdr_1.cdr[itop - 1] = -carcdr_1.cdr[itop - 1];
    --itop;
L330:
    a_1.nfreep = itop;
    switch (*gbctyp) {
	case 1:  goto L200;
	case 2:  goto L500;
	case 3:  goto L500;
    }

/* STEP 4: ATOM COMPACTING ROUTINE */

/*       MOVE UNUSED ATOMS. UNUSED IF: */
/*     CDR.GT.0 .AND. CASE(CAR) OF */
/*        (SPECIAL): T;  UNBOUND: CDR.EQ.NIL;  NIL; */

/*       FIRST CLEAR HTAB. HTAB IS USED FOR HOLDING MOVED POINTERS */
L400:
    natomo = a_1.natomp;
    i__1 = a_1.nhtab;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L420: */
	b_1.htab[i__ - 1] = 0;
    }
    n = b_1.t;
L401:
    a_1.natomp = n + 1;
    a_1.jbp = b_1.pnp[a_1.natomp - 1];
/*                                      FIND ATOM TO MOVE */
L402:
    ++n;
    if (n > natomo) {
	goto L405;
    }
    if (carcdr_1.cdr[n - 1] < 0) {
	goto L403;
    }
    s__1 = carcdr_1.car[n - 1];
    if (s__1 == b_1.string || s__1 == b_1.substr || s__1 == b_1.array) {
	goto L402;
    }
    if (carcdr_1.car[n - 1] == b_1.unboun && carcdr_1.cdr[n - 1] == b_1.nil) {
	goto L402;
    }
L403:
    if (n == a_1.natomp) {
	goto L401;
    }
/*       MOVE ATOM(N) TO ATOM(NATOMP) AND MARK NEW ADRESS IN -HTAB(N) */
    b_1.htab[n - 1] = -a_1.natomp;
/* *SETC*      CALL SETCAR(NATOMP,CAR(N)) */
    carcdr_1.car[a_1.natomp - 1] = carcdr_1.car[n - 1];
/* *SETC*      CALL SETCDR(NATOMP,CDR(N)) */
    carcdr_1.cdr[a_1.natomp - 1] = carcdr_1.cdr[n - 1];
/*       MOVE PNAME(N) TO PNAME(NATOMP) */
/*       PNAME(NATOMP) STARTS IN (1,JBP), I.E. CURRENT PNAME-POINTERS. */
    jb = b_1.pnp[n - 1];
    ipl = b_1.pnp[n] - jb;
    if (ipl == 0) {
	goto L411;
    }
    if (jb != a_1.jbp) {
	goto L4030;
    }
    a_1.jbp += ipl;
    goto L411;
L4030:
    if (carcdr_1.car[n - 1] != b_1.array) {
	goto L409;
    }
/*   G2: SEE THE NOTE AT STEP 1.  A STALE INDS/LENS HERE WOULD REBUILD THE */
/*   ARRAY FROM ANOTHER ARRAY'S SOURCE AND LENGTH.                          */
    for (ireg = 1; ireg <= 3 || ireg == 1; ++ireg) {
/* L4031: */
	inds[ireg - 1] = 0;
	lens[ireg - 1] = 0;
	arrutl_(&n, &c__3, &ireg, &inds[ireg - 1], &lens[ireg - 1]);
    }
    for (ireg = 1; ireg <= 3 || ireg == 1; ++ireg) {
/* L4032: */
	arrutl_(&a_1.natomp, &c__4, &ireg, &inds[ireg - 1], &lens[ireg - 1]);
    }
    goto L419;
L409:
    i__1 = ipl;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	getch_(b_1.pname, &ich, &jb);
	putch_((char *)b_1.pname, &ich, &a_1.jbp);
	++jb;
/* L410: */
	++a_1.jbp;
    }
L411:
    b_1.pnp[a_1.natomp] = a_1.jbp;
/*       END OF MOVING PNAME */
L419:
    ++a_1.natomp;
    goto L402;
/*       ALL ACTIVE ATOMS MOVED TO (1,NATOMP) */
L405:
    --a_1.natomp;
    goto L200;
/*       CONTINUE WITH STEP 5 */

/* STEP 5: BIG NUMBERS COMPACTING */

/*       ALL ACTIVE BIG NUMBERS ARE MARKED NEGATIVE IN PNP. */
/*       OFFSETS FROM/TO INDEX IN CAR,INDEX IN PNP, INDEX IN PNAME ARE: */
/*       S -- I=S-NFREET --PNP(I) --J=I+DPNP -- PNAME(J) */
/*       S -- J=S+DPANME -- PNAME(J) */
L500:
    ibot = 1;
    itop = a_1.natom;
L501:
    if (b_1.pnp[itop - 1] >= 0) {
	goto L503;
    }
    b_1.pnp[itop - 1] = -b_1.pnp[itop - 1];
L502:
    --itop;
    if (ibot >= itop) {
	goto L505;
    }
    goto L501;
L503:
    if (b_1.pnp[ibot - 1] < 0) {
	goto L504;
    }
    ++ibot;
    if (ibot >= itop) {
	goto L506;
    }
    goto L503;
L504:
    i__ = itop + a_1.dpnp;
    j = ibot + a_1.dpnp;
    b_1.pname[i__ - 1] = b_1.pname[j - 1];
    j *= inreal;
    jpname[j - 1] = itop + a_1.nfreet;
    b_1.pnp[ibot - 1] = -b_1.pnp[ibot - 1];
    ++ibot;
    goto L502;
L505:
    if (b_1.pnp[itop - 1] >= 0) {
	goto L506;
    }
    b_1.pnp[itop - 1] = -b_1.pnp[itop - 1];
    --itop;
L506:
    a_1.numbp = itop + a_1.dpnp + 1;
    if (*gbctyp == 3) {
	goto L400;
    }
/*       NOW ALL ACTIVE NUMBERS ARE MOVED TO (PNAME(NUMBP), PNAME(NPNAME) */

/* STEP 2: RESTORE CDR OF ATOMS */

L200:
    i__1 = b_1.nil;
    i__2 = a_1.natomp;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
/* *SETC*       IF (CDR(I).LT.0) CALL SETCDR(I, -CDR(I)) */
	if (carcdr_1.cdr[i__ - 1] < 0) {
	    carcdr_1.cdr[i__ - 1] = -carcdr_1.cdr[i__ - 1];
	}
/* L210: */
    }
    if (*gbctyp < 1) {
	goto L700;
    }

/* STEP 6: RESTORE MOVED POINTERS (GBCTYP 1,2,3) */

/*       CHECK ALL LIST POINTERS AND CHANGE VALUE IF MOVED. */
/* L600: */
    numove = a_1.numbp - a_1.dpname;
/* THE STACK */
/* THE STACK */
    i__ = 1;
L560:
    s = jaan_1.jack[i__ - 1];
    if (s <= 0) {
	goto L581;
    }
    iret = 6;
    goto L650;
/* R-6 */
L570:
    jaan_1.jack[i__ - 1] = s;
    s = jaan_1.jill[i__ - 1];
    iret = 7;
    goto L650;
/* R-7 */
L580:
    jaan_1.jill[i__ - 1] = s;
L581:
    ++i__;
    if (i__ <= jaan_1.tops) {
	goto L560;
    }
/* ARG - I2CONS */
    iret = 1;
    i__ = 1;
L601:
    if (i__ > b_1.nargs) {
	goto L610;
    }
    s = args[i__ - 1];
    goto L650;
/* <-- */
L602:
    args[i__ - 1] = s;
    ++i__;
    goto L601;
/* ASTACK */
L610:
    iret = 2;
    i__ = b_1.jp;
L611:
    if (i__ > a_1.nstack) {
	goto L620;
    }
    s = b_1.stack[i__ - 1];
    goto L650;
/* <-- */
L612:
    b_1.stack[i__ - 1] = s;
    ++i__;
    goto L611;
/* ATOMS,LISTS,ARRAYS */
L620:
    i__ = b_1.nil;
L621:
    if (i__ > a_1.nfreet) {
	goto L710;
    }
    if (i__ == a_1.natomp + 1) {
	i__ = a_1.nfreep + 1;
    }
    s = carcdr_1.car[i__ - 1];
    iret = 3;
    goto L650;
/* <-- */
/* *SETC*622   CALL SETCAR(I, S) */
L622:
    carcdr_1.car[i__ - 1] = s;
    if (s != b_1.array || i__ > a_1.natom) {
	goto L625;
    }
/*   G2: SEE THE NOTE AT STEP 1.  THIS LOOP *WRITES* THROUGH IND1, SO A STALE */
/*   PAIR HERE SPRAYS RELOCATED POINTERS OVER PNAME.                           */
    ind1 = 0;
    len = 0;
    arrutl_(&i__, &c__3, &c__1, &ind1, &len);
    iret = 5;
L623:
    if (len < 1) {
	goto L625;
    }
    s = jpname[ind1 - 1];
    goto L650;
/* <-- */
L624:
    jpname[ind1 - 1] = s;
    ++ind1;
    --len;
    goto L623;
L625:
    s = carcdr_1.cdr[i__ - 1];
    iret = 4;
    goto L650;
/* <-- */
/* *SETC*626   CALL SETCDR(I, S) */
L626:
    carcdr_1.cdr[i__ - 1] = s;
/* L629: */
    ++i__;
    goto L621;

/* CHANGE VALUE OF  S  IF NECESSARY */

L650:
    switch (*gbctyp) {
	case 1:  goto L656;
	case 2:  goto L654;
	case 3:  goto L652;
    }
/* A-GBC */
L652:
/*       ATOMS OCCUPY 1..NATOM.  A REGISTER OR STACK SLOT MAY LEGITIMATELY */
/*       HOLD 0 (JACK USES IT AS A "NO VARIABLES" MARKER, AND TEMP1-TEMP3 */
/*       HOLD SMALL INTEGERS), SO THE LOWER BOUND MATTERS: WITHOUT IT S=0 */
/*       READS HTAB(-1). */
    if (s < b_1.nil || s > a_1.natom) {
	goto L654;
    }
    if (b_1.htab[s - 1] < 0) {
	s = -b_1.htab[s - 1];
    }
    goto L660;
/* N-GBC */
L654:
    if (s <= a_1.nfreet) {
	goto L656;
    }
    if (s >= numove) {
	goto L660;
    }
    icar = inreal * (a_1.dpname + s);
    s = jpname[icar - 1];
    goto L660;
/* C-GBC */
L656:
    if (s >= a_1.nfreeb && s <= a_1.nfreep) {
	s = carcdr_1.cdr[s - 1];
    }
L660:
    switch (iret) {
	case 1:  goto L602;
	case 2:  goto L612;
	case 3:  goto L622;
	case 4:  goto L626;
	case 5:  goto L624;
	case 6:  goto L570;
	case 7:  goto L580;
    }

/* STEP 7: CLEAR MEMORY */

/*       NORMAL GBC. MAKE FREE LIST AND RETURN */
L700:
    a_1.nfreep = b_1.nil;
    isum = 0;
    i__2 = a_1.nfreeb;
    i__1 = a_1.nfreet;
    for (i__ = i__2; i__ <= i__1 || i__ == i__2; ++i__) {
	if (carcdr_1.cdr[i__ - 1] > 0) {
	    goto L701;
	}
/* *SETC*      CALL SETCDR(I,-CDR(I)) */
	carcdr_1.cdr[i__ - 1] = -carcdr_1.cdr[i__ - 1];
	goto L702;
/* *SETC*701   CALL SETCDR(I,NFREEP) */
L701:
	carcdr_1.cdr[i__ - 1] = a_1.nfreep;
	a_1.nfreep = i__;
	++isum;
L702:
	;
    }
    ++a_1.garbs;
    messnr = 35;
    goto L800;
/*       COMPACTING GARB. MAKE FREE LIST */
L710:
    max__ = a_1.nfreep;
    a_1.nfreep = b_1.nil;
    i__1 = a_1.nfreeb;
    i__2 = max__;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
/* *SETC*      CALL SETCDR(I,NFREEP) */
	carcdr_1.cdr[i__ - 1] = a_1.nfreep;
/* L711: */
	a_1.nfreep = i__;
    }
    switch (*gbctyp) {
	case 1:  goto L712;
	case 2:  goto L720;
	case 3:  goto L730;
    }
/*       CELL COMPACTING GARB */
L712:
    isum = a_1.nfreep - a_1.nfreeb + 1;
    ++a_1.cgarbs;
    messnr = 3;
    goto L800;
/*       NUMBER COMPACTING GARB. */
L720:
    isum = a_1.numbp - a_1.dpnp - 2;
    j = a_1.numbp - (a_1.jbp - 2) / a_1.bytes - 3;
    if (j < isum) {
	isum = j;
    }
    ++a_1.ngarbs;
    messnr = 19;
    goto L800;
/*       ATOM COMPACTING GARB */
L730:
    ++a_1.agarbs;
    isum = a_1.natom - a_1.natomp;
    rehash_();
    messnr = 38;

/*       EPILOGUE OF GARB. PRINT MESS IF MESSFLAG ON. */
L800:
    if (b_1.dreg[0] == b_1.nil || b_1.iflg2 != b_1.nil) {
	goto L801;
    }
/*      PUT THE MESSAGE ON A LINE OF ITS OWN.  PRBUFF HOLDS EITHER */
/*      PENDING OUTPUT OR UNPACK'S SCRATCH DATA, AND NEITHER IS OURS TO */
/*      EMIT -- FLUSHING IT HERE USED TO SPRAY AN ATOM'S PRINT NAME INTO */
/*      THE MIDDLE OF THE MESSAGE.  CLEAR IT INSTEAD; IT IS PUT BACK AT */
/*      THE RETURN, SO PENDING OUTPUT FINISHES ITS LINE AFTERWARDS. */
    for (sav_i = 0; sav_i < SAV_PRBUFLEN; ++sav_i) {
	b_1.prbuff[sav_i] = chars_1.space;
    }
/*   P27: THE LINE BREAK IN FRONT OF THE MESSAGE WENT TO LUNUT WHILE THE    */
/*   MESSAGE ITSELF GOES TO THE TERMINAL, SO EVERY COLLECTION PUT AN EMPTY   */
/*   LINE INTO A FILE SELECTED WITH OUTUNIT.  SWITCH FIRST.                  */
    i__ = b_1.lunut;
    b_1.lunut = b_1.lunuts;
    b_1.prtpos = b_1.lmarg;
    terpri_();
    mess_(&messnr);
    b_1.prtpos = 12;
    priint_(&isum);
    terpri_();
    b_1.lunut = i__;
L801:
    if (isum > 15 || *gbctyp >= 1) {
	goto L802;
    }
/* L8011: */
    mess_(&c__36);
/* ----- !!!! ----- */
/*             E17: JUMP TO THE RESET POINT INSTEAD OF CALLING LISPF4 AGAIN. */
/*             THE CALL NEVER RETURNED, SO EVERY LIST-SPACE EXHAUSTION LEFT */
/*             ANOTHER CONS -> GARB -> LISPF4 CHAIN ON THE C STACK -- ALONG */
/*             WITH THIS FRAME'S 640-BYTE SAV_PRBUFF -- FOR THE REST OF THE */
/*             SESSION.  IF LISPF4 HAS NOT BEEN ENTERED YET (GARB CAN RUN */
/*             FROM INIT2) THE ONLY THING LEFT IS THE DOCUMENTED ALTERNATIVE, */
/*             WHICH IS TO EXIT. */
    if (f4_reset_ready) {
	longjmp(f4_reset, 1);
    }
    lspex_();

/* NOTE!  WE ARE NOT INTERESTED OF A RECURSIVE CALL TO LISPF4, */
/*        BUT JUST TO PERFORM A QUICK JUMP TO THE RESET ADDRESS. */
/*        IF YOUR RUNTIME SYSTEM COMPLAINS CHANGE THE PREVIOUS */
/*        CALL TO: */
/*     CALL LSPEX */

L802:
/*             RESTORE THE PRINTER'S STATE.  SEE THE NOTE AT THE SAVE. */
    for (sav_i = 0; sav_i < SAV_PRBUFLEN; ++sav_i) {
	b_1.prbuff[sav_i] = sav_prbuff[sav_i];
    }
    b_1.prtpos = sav_prtpos;
    ret_val = isum;
    f4_gc_ticks += clock() - gc_t0;
    return ret_val;
} /* garb_ */

#undef SAV_PRBUFLEN

#undef ipname
#undef jpname
#undef args


/* Subroutine */ int markl_(integer *is, integer *gbctyp, integer *arrlst)
{
    static integer icar, icdr, i__, s;


/*             A NON-RECURSIVE LIST TRAVELING ROUTINE WHICH USES THE */
/*             ALGORITHM DESCRIBED IN CACM AUG 67 (NR 8) */

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*             AT ENTRY IS POINTS TO AN UNMARKED LIST-CELL */
/*   G1: ...AND GARB ONLY EVER CALLS IT WITH ONE, BUT SAY SO ANYWAY.  NIL AND */
/*   T ARE SELF-REFERENTIAL (CAR(NIL) = CDR(NIL) = NIL), SO DESCENDING INTO   */
/*   ONE IS WHAT SETS THE NEGATIVE SUBSCRIPT BELOW GOING.                     */
    if (*is <= b_1.t || *is > a_1.nfreet) {
	return 0;
    }
    i__ = b_1.nil;
    s = *is;

/*             FORWARD SCAN */

L1:
    icdr = carcdr_1.cdr[s - 1];
    if (carcdr_1.car[s - 1] != b_1.array || s > a_1.natom) {
	goto L11;
    }
/* *SETC*      CALL SETCDR(S, -ARRLST) */
    carcdr_1.cdr[s - 1] = -(*arrlst);
    *arrlst = s;
    icdr = s;
    goto L2;
L11:
    if (icdr > a_1.nfreet) {
	goto L1024;
    }
/*   G1: THE INLINE MARKER IN GARB (LABEL 30) OPENS WITH  IF (S.LE.T) GOTO 50, */
/*   AND THIS ROUTINE HAD NO EQUIVALENT.  CDR(NIL) IS NIL, WHICH IS NEITHER    */
/*   ABOVE NFREET NOR ALREADY MARKED, SO THE FORWARD SCAN WALKED INTO CELL 1,  */
/*   WROTE CDR(NIL) = -I, AND ON THE NEXT TURN READ CDR(ICDR-1) WITH ICDR      */
/*   NEGATIVE -- ROUGHLY ICDR*4 BYTES BELOW THE ALLOCATION.  ANY COLLECTION    */
/*   OVER A STRUCTURE DEEPER THAN THE A-STACK CAME HERE, SO THIS ROUTINE HAD   */
/*   NEVER ONCE RUN TO COMPLETION.  A LEAF IS MARKED IN S AND NOT ENTERED,     */
/*   WHICH IS EXACTLY WHAT L1024 ALREADY DOES FOR A NUMBER.                    */
    if (icdr <= b_1.t) {
	goto L24;
    }
/* L12: */
    if (carcdr_1.cdr[icdr - 1] < 0) {
	goto L24;
    }
/* *SETC*13    CALL SETCDR(S,-I) */
/* L13: */
    carcdr_1.cdr[s - 1] = -i__;
    i__ = s;
    s = icdr;
    goto L1;

/*             REVERSE SCAN */

L2:
    if (i__ == b_1.nil) {
	goto L50;
    }
/* L21: */
    s = i__;
    if (carcdr_1.car[s - 1] >= 0) {
	goto L23;
    }
/*             CELL MARKED AS BRANCH-POINT */
/* L22: */
    i__ = -carcdr_1.car[s - 1];
/* *SETC*      CALL SETCAR(S,ICDR) */
    carcdr_1.car[s - 1] = icdr;
    icdr = s;
    goto L2;
/*             NOT A BRANCH-POINT */
L23:
    i__ = -carcdr_1.cdr[s - 1];
/* *SETC*24    CALL SETCDR(S,-ICDR) */
L24:
    carcdr_1.cdr[s - 1] = -icdr;
    icdr = s;
    icar = carcdr_1.car[s - 1];
/* L25: */
    if (icar > a_1.nfreet) {
	goto L1002;
    }
/*   G1: THE SAME LEAF TEST ON THE CAR SIDE.  L1002 IS THE "DO NOT DESCEND" */
/*   EXIT THE NUMBER CASE ALREADY USES.                                     */
    if (icar <= b_1.t) {
	goto L2;
    }
/* L26: */
    if (carcdr_1.cdr[icar - 1] < 0) {
	goto L2;
    }
/*             CAR(S) POINTS TO A SUBLIST */
/* L27: */
    s = icar;
/* *SETC*      CALL SETCAR(ICDR,-I) */
    carcdr_1.car[icdr - 1] = -i__;
    i__ = icdr;
    goto L1;
/*       DIFFERENT ENTRIES FOR NUMBERS */
L1024:
    if (*gbctyp < 2) {
	goto L24;
    }
    if (icdr > a_1.bignum) {
	goto L24;
    }
    *is = icdr - a_1.nfreet;
    if (b_1.pnp[*is - 1] > 0) {
	b_1.pnp[*is - 1] = -b_1.pnp[*is - 1];
    }
    goto L24;
L1002:
    if (*gbctyp < 2) {
	goto L2;
    }
    if (icar > a_1.bignum) {
	goto L2;
    }
    *is = icar - a_1.nfreet;
    if (b_1.pnp[*is - 1] > 0) {
	b_1.pnp[*is - 1] = -b_1.pnp[*is - 1];
    }
    goto L2;
L50:
    return 0;
} /* markl_ */

/* Subroutine */ int rehash_(void)
{
    /* System generated locals */
    integer s__1;
    integer i__1, i__2;

    /* Local variables */
    static integer hadr, i__, l, n;
    extern integer ihadr_(integer *, integer *, integer *, integer *);
    static integer jb, ich1, ich2, ich3;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*       USED TO GET A NEW ENTRY IN HTAB FOR AN EXISTING ATOM N. */
/*       CALLED BY ATOM GBC AND ROLLIN. */
    i__1 = a_1.nhtab;
    for (n = 1; n <= i__1 || n == 1; ++n) {
/* L1: */
	b_1.htab[n - 1] = b_1.unused;
    }
    i__1 = a_1.natomp;
    for (n = 1; n <= i__1 || n == 1; ++n) {
	s__1 = carcdr_1.car[n - 1];
	if (s__1 == b_1.string || s__1 == b_1.substr || s__1 == b_1.array) {
	    goto L100;
	}
	jb = b_1.pnp[n - 1];
	getch_(b_1.pname, &ich1, &jb);
	l = b_1.pnp[n] - b_1.pnp[n - 1];
/*             ZERO-LENGTH PNAME: DON'T INDEX BEFORE THE STRING */
	if (l < 1) {
	    l = 1;
	}
/* L20: */
	i__2 = jb + l / 2;
	getch_(b_1.pname, &ich2, &i__2);
	i__2 = jb + l - 1;
	getch_(b_1.pname, &ich3, &i__2);
	hadr = ihadr_(&ich1, &ich2, &ich3, &a_1.nhtab);
/* L50: */
	i__2 = a_1.nhtab;
	for (i__ = 1; i__ <= i__2 || i__ == 1; ++i__) {
	    if (b_1.htab[hadr - 1] == b_1.unused) {
		goto L52;
	    }
	    ++hadr;
	    if (hadr <= a_1.nhtab) {
		goto L51;
	    }
	    hadr = 1;
L51:
	    ;
	}
L52:
	b_1.htab[hadr - 1] = n;
L100:
	;
    }
    return 0;
} /* rehash_ */

integer ihadr_(integer *ich1, integer *ich2, integer *ich3, integer *nhtab)
{
    /* System generated locals */
    integer ret_val, i__1;

/* -- */
/* -- THIS FUNCTION MAY NEED TO BE REWRITTEN FOR EFFICIENT */
/* -- HASHING ON SOME COMPUTERS (E.G. VAX-11) */
/* -- */
    ret_val = (i__1 = *ich1 / 7 + *ich2 / 3 + *ich3 / 5, abs(i__1)) % *nhtab 
	    + 1;
    return ret_val;
} /* ihadr_ */

integer matom_(integer *k)
{
    /* System generated locals */
    integer ret_val, i__1, i__2;

    /* Local variables */
    extern integer garb_(integer *);
    static integer hadr, i__, j, l;
    extern integer ihadr_(integer *, integer *, integer *, integer *);
    static integer nbnow;
    static integer jb;
    static integer imatom, naleft, nbleft, ipl, ich1;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */

/*     K>0:  CREATE A LITERAL ATOM OF THE K BYTES IN ABUFF. */
/*     K<=0: CREATE A STRING OF LENGTH -K.  MOVE ABUP1 BYTES TO IT. */

/*     POINTERS USED: JBP (BYTE POINTER IN PNAME), IS UPDATED. */
/*                    NATOMP (ATOM POINTER), INCREASED BY 1. */
/*                    ABUP1 (POINTER IN ABUFF), IS RESET. */
/*                    NUMBP (BIGNUM POINTER IN PNAME). */

/*       FIRST CALCULATE HASH ADRESS. */
    l = *k;
    if (l > 0) {
	goto L100;
    }
/*               MATOM IS TO MAKE A STRING */
    l = -l;
    hadr = 0;
    goto L30;
/*          MATOM IS TO MAKE A LITATOM */
L100:
    b_1.abup1 = l;
    if (b_1.dreg[3] == b_1.t) {
	upcase_(b_1.abuff, &l);
    }
    hadr = ihadr_(b_1.abuff, &b_1.abuff[l / 2], &b_1.abuff[l - 1], &a_1.nhtab)
	    ;
/*       HASH ADRESS = HADR */
/*       LENGTH OF ATOM = L */
/*       SEARCH FOR EXISTING ATOM OR NEW ENTRY. */
/* L5: */
    i__1 = a_1.natom;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	imatom = b_1.htab[hadr - 1];
	if (imatom == b_1.unused) {
	    goto L30;
	}
	jb = b_1.pnp[imatom - 1];
	ipl = b_1.pnp[imatom] - jb;
	if (l != ipl) {
	    goto L16;
	}
/*               EQUAL LENGTHS. TEST CHARACTERS IN IBUFF - PNAME. */
	i__2 = l;
	for (j = 1; j <= i__2 || j == 1; ++j) {
	    getch_(b_1.pname, &ich1, &jb);
	    if (ich1 != b_1.abuff[j - 1]) {
		goto L16;
	    }
/* L15: */
	    ++jb;
	}
/*               OLD ATOM FOUND. RETURN(IMATOM) */
	goto L60;
/*               ATOM NOT FOUND, TRY NEXT. */
L16:
	++hadr;
	if (hadr > a_1.nhtab) {
	    hadr = 1;
	}
/* L20: */
    }
/*               NEW ATOM TO BE CREATED */
L30:
    if (b_1.ibreak && b_1.errtyp == 33) {
	goto L56;
    }
    naleft = a_1.natom - a_1.natomp - 1;
    nbnow = a_1.bytes * (a_1.numbp - 2) - (a_1.jbp - 1);
    nbleft = nbnow - l;
    if (naleft < 0 || nbleft < 0) {
	goto L50;
    }
    if (b_1.ibreak) {
	goto L35;
    }
/*                                      ! P2: TERPRI HAS ALREADY LOOKED, AND */
/*                                      ! THE PRINTER MUST NOT COLLECT       */
    if (cc_defer != 0) {
	goto L35;
    }
    if (naleft == 9 || (nbnow >= 50 && nbleft < 50)) {
	goto L50;
    }
L35:
    ++a_1.natomp;
    imatom = a_1.natomp;
/* *SETC*      CALL SETCAR(IMATOM, STRING) */
    carcdr_1.car[imatom - 1] = b_1.string;
/* *SETC*      CALL SETCDR(IMATOM, NIL) */
    carcdr_1.cdr[imatom - 1] = b_1.nil;
    b_1.pnp[imatom] = a_1.jbp + l;
/* *SETC*      IF (HADR.GT.0) CALL SETCAR(IMATOM, UNBOUN) */
    if (hadr > 0) {
	carcdr_1.car[imatom - 1] = b_1.unboun;
    }
    if (hadr > 0) {
	b_1.htab[hadr - 1] = imatom;
    }
    if (b_1.abup1 == 0) {
	goto L60;
    }
/*                                      MOVE CHARS TO PNAME */
    i__1 = b_1.abup1;
    for (j = 1; j <= i__1 || j == 1; ++j) {
	putch_((char *)b_1.pname, &b_1.abuff[j - 1], &a_1.jbp);
/* L42: */
	++a_1.jbp;
    }
    goto L60;
/*             SPACE FOR NEW ATOM TOO SMALL. */
/*             PERFORM COMPACTING ATOM GBC. */
L50:
    naleft = garb_(&c__3) - 1;
    nbleft = a_1.bytes * (a_1.numbp - 2) - (a_1.jbp - 1) - l;
    if (naleft < 0 || nbleft < 0) {
	goto L55;
    }
    if (! b_1.ibreak) {
	b_1.errtyp = 0;
    }
/*   I8: THE ATOM TABLE AND THE PRINT-NAME BYTES ARE TWO HALVES OF ONE AREA  */
/*   AND EITHER CAN BE THE ONE THAT FILLED, SO BOTH GET MESSAGE 37,          */
/*   "BIGNUM/ATOM SPACE ALMOST EXHAUSTED".  THE ATOM-TABLE HALF USED TO RAISE */
/*   28, "ARRAY INDEX OUT OF BOUNDS" -- ARRUTL'S MESSAGE, WITH NOTHING TO DO */
/*   WITH ATOM SPACE.  FAITHFULLY TRANSLATED FROM THE FORTRAN                */
/*   (LISPF42.F:2311), SO IT HAD ALWAYS BEEN THERE.                          */
    if (naleft < 10 || nbleft < 50) {
	b_1.errtyp = 37;
    }
    if (b_1.errtyp > 0) {
	b_1.ibreak = TRUE_;
    }
    if (hadr <= 0) {
	goto L35;
    } else {
	goto L100;
    }
/*                                      ATOM SPACE EMPTY. NIL RETURNED */
/*   AND WHEN IT IS FULL RATHER THAN NEARLY FULL, SAY WHICH HALF: 33 IS       */
/*   "ATOM SPACE EMPTY. NIL RETURNED", WHICH SENDS A USER TO -A, AND THE      */
/*   PRINT-NAME BYTES ARE RAISED WITH -P.  CONCAT AT -P9000 FILLS THE BYTES   */
/*   WITH THE ATOM TABLE STILL HALF EMPTY AND USED TO REPORT 33 ANYWAY.       */
L55:
    b_1.errtyp = 33;
    if (naleft >= 0) {
	b_1.errtyp = 37;
    }
    goto L57;
/*   REACHED WITH A 33 ALREADY PENDING FROM AN EARLIER CALL, BEFORE NALEFT    */
/*   AND NBLEFT HAVE BEEN COMPUTED FOR THIS ONE.  KEEP THE MESSAGE THAT IS    */
/*   ALREADY ON ITS WAY; DO NOT CONSULT THE STALE COUNTS.                     */
L56:
    b_1.errtyp = 33;
L57:
    b_1.ibreak = TRUE_;
    imatom = b_1.nil;
/*               RESET POINTER IN ABUFF AND RETURN(IMATOM) */
L60:
    b_1.abup1 = 0;
    ret_val = imatom;
    return ret_val;
} /* matom_ */


integer mknum_(integer *n)
{
    /* System generated locals */
    integer ret_val;
    real r__1;

    /* Local variables */
    extern integer mkreal_(real *);


/*               ROUTINE FOR MAKING A BIG INTEGER NUMBER. */

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    if (*n < -a_1.ismall || *n > a_1.ismall) {
	goto L1;
    }
    ret_val = *n + a_1.numadd;
    return ret_val;
L1:
    r__1 = (real) (*n);
    ret_val = mkreal_(&r__1);
    return ret_val;
} /* mknum_ */

integer mkreal_(real *r__)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    extern integer garb_(integer *);
    static integer i__, nleft;


/*                    ROUTINE FOR MAKING A FLOATING NUMBER */

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*                                      CHECK PRINTNAME SPACE */
/* L1: */
    if (b_1.ibreak && b_1.errtyp == 25) {
	goto L3;
    }
    nleft = a_1.numbp - (a_1.jbp - 2) / a_1.bytes - 4;
    if (nleft >= 0 && nleft != 9) {
	goto L11;
    }
    i__ = garb_(&c__3);
/*                                      CHECK AFTER GARB */
    nleft = a_1.numbp - (a_1.jbp - 2) / a_1.bytes - 4;
    i__ = a_1.numbp - a_1.dpnp - 3;
    if (i__ < nleft) {
	nleft = i__;
    }
    goto L12;
/*                                      CHECK BIGNUM SPACE */
L11:
    nleft = a_1.numbp - a_1.dpnp - 3;
    if (nleft >= 0 && nleft != 9) {
	goto L2;
    }
    nleft = garb_(&c__2) - 1;
L12:
    if (nleft < 0) {
	goto L3;
    }
    if (nleft >= 10) {
	goto L2;
    }
/*   N28: THIS WAS ERRTYP 21, "ARGUMENT NOT AN ARRAY" -- I8'S SIBLING, FROM  */
/*   THE FORTRAN.  FLOATS LIVE IN THE BIGNUM END OF THE PRINT-NAME AREA, SO  */
/*   THE WARNING IS 37, "BIGNUM/ATOM SPACE ALMOST EXHAUSTED", AS IN MATOM.  */
/*   AND, AS ARRUTL'S EXITS DO SINCE G2, DO NOT REPLACE AN ERROR ALREADY ON  */
/*   ITS WAY.                                                               */
    if (! b_1.ibreak) {
	b_1.errtyp = 37;
    }
    b_1.ibreak = TRUE_;
/*                                      MAKE THE NUMBER */
L2:
/*  A value that is not finite must never enter the system: PRIFLO cannot */
/*  print one (FMOD of an infinity is a NaN, and every comparison against a */
/*  NaN is false, so its output loop never terminates) and every predicate */
/*  built on comparison misbehaves.  Clamp it, the way GTREAL already clamps */
/*  an out-of-range integer to +-MAXBIG.  */
    if (! (*r__ - *r__ == 0.f)) {
	*r__ = *r__ < 0.f ? -FLT_MAX : FLT_MAX;
    }
    --a_1.numbp;
    b_1.pname[a_1.numbp - 1] = *r__;
    ret_val = a_1.numbp - a_1.dpname;
    return ret_val;
/*                                      BIGNUM SPACE EMPTY. 0 RETURNED */
L3:
    b_1.errtyp = 25;
    b_1.ibreak = TRUE_;
    ret_val = a_1.numadd;
    return ret_val;
} /* mkreal_ */

integer getnum_(integer *i__)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    static real r__;
    extern doublereal gtreal_(integer *, integer *);
    static integer iretur;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    if (*i__ > a_1.bignum) {
	goto L1;
    }
    r__ = gtreal_(i__, &iretur);
    ret_val = iretur;
    return ret_val;
L1:
    ret_val = *i__ - a_1.numadd;
    return ret_val;
} /* getnum_ */

doublereal gtreal_(integer *i__, integer *iretur)
{
    /* System generated locals */
    real ret_val;

    /* Local variables */
    static integer j;
    static real r__;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    if (*i__ > a_1.bignum) {
	goto L1;
    }
    j = *i__ + a_1.dpname;
    r__ = b_1.pname[j - 1];
    *iretur = a_1.maxbig;
    if (r__ < 0.f) {
	*iretur = -(*iretur);
    }
    if (dabs(r__) < a_1.bigmax) {
	*iretur = (integer) r__;
    }
    ret_val = r__;
    return ret_val;
/*                                      SMALL INT. -- DON'T CONVERT */
L1:
    ret_val = 0.f;
    *iretur = *i__ - a_1.numadd;
    return ret_val;
} /* gtreal_ */

integer getcht_(integer *ic)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    static integer i__;

/*     I = IC/CHDIV+1 */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*   E19: C's % gives a negative remainder for a negative left operand, so  */
/*   IC = -1 gave I = 0 and then 255, indexing character 254 rather than    */
/*   255.  GETCHT and SETCHT were consistently wrong, so they agreed with   */
/*   each other and nothing in the current code presents a negative         */
/*   character; corrected so a future caller that does gets the right slot. */
    i__ = (*ic % 256 + 256) % 256 + 1;
    ret_val = carcdr_1.chtab[i__ - 1];
    return ret_val;
} /* getcht_ */

/* Subroutine */ int setcht_(integer *ic, integer *it)
{
    /* Local variables */
    static integer i__;
#define ich  ((integer *)&chars_1.space)  /*  ((integer *)&chars_1)  */

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*      I = IC/CHDIV+1 */
/*   E19: C's % gives a negative remainder for a negative left operand, so  */
/*   IC = -1 gave I = 0 and then 255, indexing character 254 rather than    */
/*   255.  GETCHT and SETCHT were consistently wrong, so they agreed with   */
/*   each other and nothing in the current code presents a negative         */
/*   character; corrected so a future caller that does gets the right slot. */
    i__ = (*ic % 256 + 256) % 256 + 1;
    carcdr_1.chtab[i__ - 1] = *it;
    ich[*it - 1] = *ic;
    return 0;
} /* setcht_ */

#undef ich


integer nchars_(integer *s, integer *iflg)
{
    /* System generated locals */
    integer ret_val, i__1;

    /* Local variables */
    static integer icar, rbsave;
    extern integer cons_(integer *, integer *);
    extern /* Subroutine */ int prin1_(integer *);
    static integer i__;
    extern /* Subroutine */ int apush_(integer *);
    extern integer mknum_(integer *);

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*   N1 AUDIT: THE CALLER'S PRTPOS RIDES ON THE A-STACK WHILE PRIN1 RUNS,    */
/*   AND IN CONCAT/PACK MODE PRIN1'S TERPRI CALLS MATOM, WHICH CAN COLLECT.  */
/*   A RAW 1..160 IS IN THE ATOM RANGE AND GOES THROUGH HTAB.  IT CAME BACK  */
/*   UNCHANGED ONLY BECAUSE EVERY ATOM THAT LOW IS A PERMANENT BUILTIN; SAVE */
/*   IT AS A SMALL INTEGER, AS THE PRINTER (N4) AND ENV (N3) ARE SAVED.      */
    i__1 = b_1.prtpos + a_1.numadd;
    apush_(&i__1);
/*   N27: THIS SAVED ONLY PRBUFF(1..MARG), BUT SINCE I2 A PENDING LINE CAN  */
/*   RUN PAST THE MARGIN (TO COLUMN 156), SO CONCAT OR PACK IN THE MIDDLE   */
/*   OF A LONG LINE LOST ITS TAIL -- BLANKS, OR THE PACKED TEXT, CAME OUT   */
/*   IN ITS PLACE.  SAVE THE WHOLE BUFFER; 12440 RESTORES THE WHOLE BUFFER. */
    i__1 = (integer) (sizeof b_1.prbuff / sizeof b_1.prbuff[0]);
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	b_1.buff[i__ - 1] = b_1.prbuff[i__ - 1];
/* L1: */
	b_1.prbuff[i__ - 1] = chars_1.space;
    }
    i__ = b_1.dreg[4];
    b_1.dreg[4] = *iflg;
/*   N5: M2 MADE PRIN1 FAIL, WHEN SYSFLAG 6 IS OFF, RATHER THAN DRAW A       */
/*   TRUNCATION GRAPHIC -- THE READ-BACK RULE FOR FILES.  ONLY PRIN0 TURNS   */
/*   THAT FAILURE INTO AN ERROR, SO HERE IT LEFT IBREAK PENDING: NCHARS,     */
/*   PACK, UNPACK AND CONCAT RETURNED A WRONG VALUE, THE ERRORSET AROUND     */
/*   THEM REPORTED SUCCESS, AND THE ERROR FIRED AT THE NEXT EVAL, BLAMING    */
/*   SOMETHING ELSE.  THESE BUILD TEXT, NOT A FILE: HOLD THEM TO THE DISPLAY */
/*   RULE, AS BEFORE M2.                                                    */
    rbsave = b_1.dreg[5];
    b_1.dreg[5] = b_1.t;
    b_1.iflg1 = a_1.numadd;
    b_1.prtpos = 1;
L2:
/*   I4: THIS SPINE WALK HAS NO CYCLE ESCAPE, SO (PACK CIRC) RAN FOREVER AND */
/*   IGNORED EVERY SIGINT.  RAISE THE FLAG AND TAKE THE NORMAL EXIT: THE     */
/*   CALLER'S 12440 STILL HAS TO PUT PRBUFF AND PRTPOS BACK, AND IT TESTS    */
/*   IBREAK ONCE IT HAS.                                                    */
    if (f4_break_pending) {
	f4_break_pending = 0;
	b_1.errtyp = 26;
	b_1.ibreak = TRUE_;
	goto L4;
    }
    if (*s <= b_1.nil) {
	goto L4;
    }
    if (*s <= a_1.natom || *s > a_1.nfreet) {
	*s = cons_(s, &b_1.nil);
    }
/* L3: */
    icar = carcdr_1.car[*s - 1];
    prin1_(&icar);
    *s = carcdr_1.cdr[*s - 1];
    goto L2;
L4:
    i__1 = b_1.iflg1 + b_1.prtpos - 1 - a_1.numadd;
    ret_val = mknum_(&i__1);
    b_1.iflg1 = b_1.nil;
    b_1.dreg[4] = i__;
    b_1.dreg[5] = rbsave;
    return ret_val;
/*             AFTER CALLING NCHARS, NCHARS=THE NUMBER OF CHARS IN S, */
/*             PRBUFF=THE PRINTNAME OF S, BUFF=OLD PRBUFF. */
/*             CALLING ROUTINE MUST RESET PRBUFF AND PRTPOS */
} /* nchars_ */

/*   P2: PRINT THE LIST S INTO A NEW STRING, FOR CONCAT, PACK AND UNPACK.    */
/*   THE STRING IS LEFT IN TEMP1 AND RETURNED; NIL MEANS IT COULD NOT EVEN   */
/*   BE STARTED, AND NCHARS HAS THEN NOT RUN.  OTHERWISE THE STATE IS WHAT   */
/*   NCHARS LEAVES -- PRTPOS ON THE A-STACK, THE CALLER'S LINE IN BUFF --    */
/*   AND THE CALLER RETURNS THROUGH LISPF4'S 12440 AS BEFORE.                */
/*   S MUST BE A REGISTER (NCHARS USES IT AS ITS CURSOR); ARG3 KEEPS THE     */
/*   LIST FOR THE SECOND PASS.  NONE OF THE THREE CALLERS USES ARG3, AND THE */
/*   PRINTER USES NO REGISTER AT ALL.                                        */
integer ccprint_(integer *s, integer *iflg)
{
    static integer i__, pass, nch;
    extern integer garb_(integer *);
    extern /* Subroutine */ int apop_(integer *);

    b_1.arg3 = *s;
    for (pass = 1; pass <= 2; ++pass) {
/*                                      A SAFE PLACE TO COLLECT: S, ARG3    */
/*                                      AND TEMP1 ARE ALL REGISTERS         */
	b_1.temp1 = matom_(&c__0);
	if (b_1.temp1 == b_1.nil) {
	    b_1.arg3 = b_1.nil;
	    return b_1.nil;
	}
	cc_defer = pass;
	cc_short = 0;
	cc_warn = FALSE_;
	b_1.iflg2 = b_1.t;
	nch = nchars_(s, iflg);
	terpri_();
/*                                      FLUSH THE LAST PARTIAL LINE TOO */
	b_1.iflg2 = b_1.nil;
	cc_defer = 0;
	if (cc_short == 0 || pass == 2 || b_1.ibreak) {
	    break;
	}
/*   IT DID NOT FIT WITHOUT A COLLECTION.  UNDO WHAT NCHARS DID (AS 12440    */
/*   DOES), DROP THE HALF-BUILT STRING, COLLECT, AND PRINT AGAIN.            */
	i__ = b_1.prtpos + a_1.numadd;
	apop_(&i__);
	b_1.prtpos = i__ - a_1.numadd;
	for (i__ = 1; i__ <= (integer) (sizeof b_1.prbuff / sizeof b_1.prbuff[0]); ++i__) {
	    b_1.prbuff[i__ - 1] = b_1.buff[i__ - 1];
	}
	b_1.temp1 = b_1.nil;
	*s = b_1.arg3;
	i__ = garb_(&c__3);
    }
    b_1.arg3 = b_1.nil;
/*   THE SECOND PASS STILL DID NOT FIT: THAT IS THE REAL THING.  SAY WHAT    */
/*   MATOM SAYS AT ITS L55 AND L50 -- 33 WITH NO ATOM LEFT, ELSE 37 -- AND   */
/*   LEAVE AN ERROR THAT IS ALREADY ON ITS WAY ALONE.                        */
    if (! b_1.ibreak && (cc_short >= 2 || cc_warn)) {
	b_1.errtyp = cc_short == 3 ? 33 : 37;
	b_1.ibreak = TRUE_;
    }
    cc_short = 0;
    cc_warn = FALSE_;
    return b_1.temp1;
} /* ccprint_ */

/* Subroutine */ int lspex_(void)
{
    /* System generated locals */
    integer i__1, i__2, i__3, i__4, i__5, i__6, i__7, i__8;

    /* Builtin functions */
    /* Subroutine */ int s_stop(char *, ftnlen);

    /* Local variables */
    extern integer cons_(integer *, integer *);
    extern /* Subroutine */ int mess_(integer *);
    extern integer mknum_(integer *);
    extern /* Subroutine */ int terpri_(void), iprint_(integer *);

/*             EXIT ROUTINE */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    b_1.lmarg = 12;
    terpri_();
    mess_(&c__4);
    mess_(&c__39);
    b_1.lunut = b_1.lunuts;
    i__2 = mknum_(&a_1.garbs);
    i__4 = mknum_(&a_1.cgarbs);
    i__6 = mknum_(&a_1.ngarbs);
    i__8 = mknum_(&a_1.agarbs);
    i__7 = cons_(&i__8, &b_1.nil);
    i__5 = cons_(&i__6, &i__7);
    i__3 = cons_(&i__4, &i__5);
    i__1 = cons_(&i__2, &i__3);
    iprint_(&i__1);
    mess_(&c__30);
    if (FALSE_) {
	return 0;
    }
    b_1.lmarg = 1;
/*        LINE ABOVE NEEDED IF YOU CAN SAVE CORE IMAGES */
/*        THAT YOU RUN AGAIN */
#ifdef FORTRAN_LIB
    s_stop(c_b3, (ftnlen)0);
#else
    exit(0);
#endif
    return 0;
} /* lspex_ */

/* Subroutine */ int mess_(integer *i__)
{
    /* System generated locals */
    integer i__1;

    /* Local variables */
    static integer k, i2, i1, i3, nw;
    extern /* Subroutine */ int rda4_(integer *, integer *, integer *,
	    integer *), wra4_(integer *, integer *, integer *, integer *);
    integer m;

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    m = *i__;
    if (m == 0) {
	goto L10;
    }
/*             N15: A MESSAGE KEPT IN C, PAST THE IMAGE'S TABLE */
    if (m > a_1.maxmes && m <= a_1.maxmes + NXMESS) {
	const char *xp;
	for (xp = xmess[m - a_1.maxmes - 1]; *xp; ++xp) {
	    f4_write(b_1.lunuts, (char *) xp, 1);
	}
	f4_write_lf(b_1.lunuts);
	return 0;
    }
/*             CLAMP A LOCAL COPY.  WRITING BACK THROUGH I WOULD CORRUPT THE */
/*             CALLER'S CONSTANT, AND A NEGATIVE M WOULD INDEX OUTSIDE IMESS. */
    if (m < 1 || m > a_1.maxmes) {
	m = 31;
    }
/* L1: */
/*             LUNUTS, NOT LUNUT, ON PURPOSE: A SYSTEM MESSAGE IS ALMOST */
/*             ALWAYS AN ERROR REPORT AND MUST REACH THE TERMINAL EVEN WHILE */
/*             OUTPUT IS REDIRECTED TO A FILE BY (IOTAB 5 N). */
    nw = a_1.nbmess / a_1.ibytes;
    i2 = nw * m;
    i__1 = i2 + 1 - nw;
    wra4_(&b_1.lunuts, b_1.imess, &i__1, &i2);
    return 0;
/*             READ MESSAGES FROM LUNSYS */
L10:
    i1 = 1;
    i2 = a_1.nbmess / a_1.ibytes;
    i3 = i2;
    i__1 = a_1.maxmes;
    for (k = 1; k <= i__1 || k == 1; ++k) {
	if (rda4_(&b_1.lunsys, b_1.imess, &i1, &i2) != 0) {
	    return 1;
	}
	i1 += i3;
/* L20: */
	i2 += i3;
    }
    return 0;
} /* mess_ */

/* Subroutine */ int dmpin2_(integer *lun, integer *card, integer *i1, 
	integer *i2)
{
    /* System generated locals */
    integer i__1, i__2;

    /* Builtin functions */
    integer s_rsue(cilist *), do_uio(integer *, char *, ftnlen), e_rsue(void);

    /* Local variables */
    static integer j;

    /* Fortran I/O blocks */
    static cilist io___233 = { 0, 0, 0, 0, 0 };


/*             DMPIN2 IS CALLED ONLY FROM ROLLIN. */
/*             CARD MUST HAVE THE SAME DECLARATION AS CAR, CDR ... */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*      I3 = MAXREC/JBYTES */
/*      DO 10 I = I1,I2,I3 */
/*        MAX = I+I3-1 */
/*        IF (MAX.GT.I2) MAX = I2 */
/* 10      READ (LUN) (CARD(J), J = I,MAX) */
    /* Parameter adjustments */
    --card;

    /* Function Body */
/* L10: */
#ifdef FORTRAN_LIB
    io___233.ciunit = *lun;
    s_rsue(&io___233);
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j) {
	do_uio(&c__1, (char *)&card[j], (ftnlen)sizeof(integer));
    }
    e_rsue();
#else
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j)
	if (f4_readu(*lun, (char *)&card[j], 4) != 0)
	    return 1;			/*  short read: image truncated  */
#endif
    return 0;
} /* dmpin2_ */

/* Subroutine */ int rda4_(integer *lun, integer *card, integer *i1, integer *
	i2)
{
    /* Format strings */
    static char fmt_100[] = "(100a4)";

    /* System generated locals */
    integer i__1, i__2;

    /* Builtin functions */
    integer s_rsfe(cilist *), do_fio(integer *, char *, ftnlen), e_rsfe(void);

    /* Local variables */
    static integer i__;

    /* Fortran I/O blocks */
    static cilist io___235 = { 0, 0, 0, fmt_100, 0 };


/*             RDA4 IS CALLED FROM MESS */
    /* Parameter adjustments */
    --card;

    /* Function Body */
#ifdef FORTRAN_LIB
    io___235.ciunit = *lun;
    s_rsfe(&io___235);
    i__1 = *i1;
    i__2 = *i2;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	do_fio(&c__1, (char *)&card[i__], (ftnlen)sizeof(integer));
    }
    e_rsfe();
#else
    f4_start_read(*lun);
    i__1 = *i1;
    i__2 = *i2;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
/*             E15: A SHORT READ INSIDE A RECORD JUST BLANK-FILLS, BUT A */
/*             FAILURE ON THE FIRST WORD MEANS THE FILE RAN OUT OF LINES. */
/*             REPORT THAT SO SYSTEM GENERATION CAN STOP INSTEAD OF */
/*             BUILDING A HALF-FILLED MESSAGE TABLE. */
	if (f4_read(*lun, (char *)&card[i__], 4) != 0 && i__ == i__1) {
	    return 1;
	}
    }
#endif
    return 0;
} /* rda4_ */

/* Subroutine */ int dmpin_(integer *lun, integer *area, integer *i1, integer 
	*i2)
{
    /* System generated locals */
    integer i__1, i__2;

    /* Builtin functions */
    integer s_rsue(cilist *), do_uio(integer *, char *, ftnlen), e_rsue(void);

    /* Local variables */
    static integer j;

    /* Fortran I/O blocks */
    static cilist io___237 = { 0, 0, 0, 0, 0 };


/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*      I3 = MAXREC/IBYTES */
/*      DO 10 I = I1,I2,I3 */
/*        MAX = I+I3-1 */
/*        IF (MAX.GT.I2) MAX = I2 */
    /* Parameter adjustments */
    --area;

    /* Function Body */
/* L10: */
#ifdef FORTRAN_LIB
    io___237.ciunit = *lun;
    s_rsue(&io___237);
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j) {
	do_uio(&c__1, (char *)&area[j], (ftnlen)sizeof(integer));
    }
    e_rsue();
#else
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j)
	if (f4_readu(*lun, (char *)&area[j], 4) != 0)
	    return 1;			/*  short read: image truncated  */
#endif
    return 0;
} /* dmpin_ */

/* Subroutine */ int dmpou2_(integer *lun, integer *line, integer *i1, 
	integer *i2)
{
    /* System generated locals */
    integer i__1, i__2;

    /* Builtin functions */
    integer s_wsue(cilist *), do_uio(integer *, char *, ftnlen), e_wsue(void);

    /* Local variables */
    static integer j;

    /* Fortran I/O blocks */
    static cilist io___239 = { 0, 0, 0, 0, 0 };


/*             DMPOU2 IS CALLED ONLY FROM ROLLOUT. */
/*            LINE MUST HAVE THE SAME DECLARATION AS CAR, CDR ... */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*     IF YOUR FORTRAN HAS A MAX RECORD LENGTH WHEN WRITING TO FILES */
/*     YOU MAY HAVE TO CHANGE BELOW. REMOVE LINE 10 AND THE COMMENTS */
/*     CHANGE MAXREC TO WHATEVER LENGT IS MAX ON YOUR COMPUTER */
/*      I3 = MAXREC/JBYTES */
/*      DO 10 I = I1,I2,I3 */
/*        MAX = I+I3-1 */
/*        IF (MAX.GT.I2) MAX = I2 */
/* 10      WRITE (LUN) (LINE(J), J = I,MAX) */
    /* Parameter adjustments */
    --line;

    /* Function Body */
/* L10: */
#ifdef FORTRAN_LIB
    io___239.ciunit = *lun;
    s_wsue(&io___239);
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j) {
	do_uio(&c__1, (char *)&line[j], (ftnlen)sizeof(integer));
    }
    e_wsue();
#else
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j)
	f4_write(*lun, (char *)&line[j], 4);
#endif
    return 0;
} /* dmpou2_ */

/* Subroutine */ int wra1_(integer *lun, integer *line, integer *i1, integer *
	i2)
{
    /* Format strings */
    static char fmt_100[] = "(150a1)";
    static char fmt_101[] = "(1x,150a1)";

    /* System generated locals */
    integer i__1, i__2;

    /* Builtin functions */
    integer s_wsfe(cilist *), do_fio(integer *, char *, ftnlen), e_wsfe(void);

    /* Local variables */
    static integer i__;

    /* Fortran I/O blocks */
    static cilist io___241 = { 0, 0, 0, fmt_100, 0 };
    static cilist io___243 = { 0, 0, 0, fmt_101, 0 };


/* INSERTED BY TR: */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    /* Parameter adjustments */
    --line;

    /* Function Body */
    if (*lun == b_1.lunuts) {
	goto L1;
    }
#ifdef FORTRAN_LIB
    io___241.ciunit = *lun;
    s_wsfe(&io___241);
    i__1 = *i1;
    i__2 = *i2;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	do_fio(&c__1, (char *)&line[i__], (ftnlen)sizeof(integer));
    }
    e_wsfe();
#else
    i__1 = *i1;
    i__2 = *i2;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	f4_write_char(*lun, &line[i__]);
    }
    f4_write_lf(*lun);
#endif
    return 0;
L1:
#ifdef FORTRAN_LIB
    io___243.ciunit = *lun;
    s_wsfe(&io___243);
    i__2 = *i1;
    i__1 = *i2;
    for (i__ = i__2; i__ <= i__1 || i__ == i__2; ++i__) {
	do_fio(&c__1, (char *)&line[i__], (ftnlen)sizeof(integer));
    }
    e_wsfe();
#else
    i__2 = *i1;
    i__1 = *i2;
    for (i__ = i__2; i__ <= i__1 || i__ == i__2; ++i__)
	f4_write_char(*lun, &line[i__]);
    f4_write_lf(*lun);
#endif
    return 0;
} /* wra1_ */

/* Subroutine */ int rda1_(integer *lun, integer *card, integer *i1, integer *
	i2, integer *ieof)
{
    /* Format strings */
    static char fmt_10[] = "($150a1)";
    static char fmt_101[] = "($150a1)";
    static char fmt_100[] = "(150a1)";

    /* System generated locals */
    integer i__1, i__2, i__3;

    /* Builtin functions */
    integer s_wsfe(cilist *), do_fio(integer *, char *, ftnlen), e_wsfe(void),
	     s_rsfe(cilist *), e_rsfe(void);

    /* Local variables */
    static integer i__, k;

    /* Fortran I/O blocks */
    static cilist io___244 = { 0, 0, 0, fmt_10, 0 };
    static cilist io___247 = { 0, 0, 0, fmt_101, 0 };
    static cilist io___248 = { 0, 0, 1, fmt_100, 0 };


/*             CALLED FROM SHIFT AND INIT2 */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    /* Parameter adjustments */
    --card;

    /* Function Body */
    *ieof = 1;
    if (*lun != b_1.lunins) {
	goto L40;
    }
    if (b_1.prtpos > 1) {
	goto L20;
    }
#ifdef FORTRAN_LIB
    io___244.ciunit = b_1.lunuts;
    s_wsfe(&io___244);
    i__1 = prompt_1.prolen;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	do_fio(&c__1, (char *)&prompt_1.protxt[i__ - 1], (ftnlen)sizeof(integer));
    }
    e_wsfe();
#else
    i__1 = prompt_1.prolen;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__)
	f4_write_char(b_1.lunuts, &prompt_1.protxt[i__ - 1]);
#endif
/* 10    FORMAT (1X,150A1) */
    goto L40;
L20:
    k = b_1.prtpos - 1;
#ifdef FORTRAN_LIB
    io___247.ciunit = b_1.lunuts;
    s_wsfe(&io___247);
    i__1 = k;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
	do_fio(&c__1, (char *)&b_1.prbuff[i__ - 1], (ftnlen)sizeof(integer));
    }
    e_wsfe();
#else
    i__1 = k;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__)
	f4_write_char(b_1.lunuts, &b_1.prbuff[i__ - 1]);
    f4_write_lf(b_1.lunuts);
#endif
/* 101   FORMAT(1X,150A1) */
    i__1 = k;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L21: */
	b_1.prbuff[i__ - 1] = chars_1.space;
    }
    b_1.prtpos = 1;
L40:
    i__ = *i1;
/*   K1: THE DEFAULT IS "THE CARD IS EXACTLY THE LINE", WHICH IS ALSO WHAT   */
/*   THE FORTRAN-RUNTIME BRANCH BELOW GIVES: FORMATTED READ HAS NO WAY TO    */
/*   SAY WHERE THE RECORD ENDED, SO THAT BRANCH KEEPS THE ORIGINAL CARD      */
/*   BEHAVIOUR.  THE C BRANCH REFINES BOTH VALUES AS IT READS.               */
    rd_lineend = *i2;
    rd_linecut = FALSE_;
#ifdef FORTRAN_LIB
    io___248.ciunit = *lun;
    i__1 = s_rsfe(&io___248);
    if (i__1 != 0) {
	goto L1;
    }
    i__2 = *i1;
    i__3 = *i2;
    for (i__ = i__2; i__ <= i__3 || i__ == i__2; ++i__) {
	i__1 = do_fio(&c__1, (char *)&card[i__], (ftnlen)sizeof(integer));
	if (i__1 != 0) {
	    goto L1;
	}
    }
    i__1 = e_rsfe();
#else
    f4_start_read(*lun);
/*   K1: ASSUME THE LINE FILLS THE CARD UNTIL THE NEWLINE IS SEEN.  THE READ */
/*   THAT PASSES IT IS THE ONE THAT TURNS F4_AT_LINE_END ON, AND THE NEWLINE */
/*   ITSELF ARRIVES AS A BLANK, SO THE LAST CHARACTER THAT WAS REALLY ON THE */
/*   LINE IS THE ONE BEFORE IT.                                              */
    rd_linecut = TRUE_;
    i__2 = *i1;
    i__3 = *i2;
    for (i__ = i__2; i__ <= i__3 || i__ == i__2; ++i__) {
	i__1 = f4_read_char(*lun, &card[i__]);
	if (i__1 != 0)
	    goto L1;
	if (rd_linecut && f4_at_line_end(*lun)) {
	    rd_linecut = FALSE_;
	    rd_lineend = i__ - 1;
	}
    }
#endif
    if (i__1 != 0) {
	goto L1;
    }
    return 0;
/*             END OF FILE.  IF THIS CALL ALREADY READ SOME CHARACTERS, THE */
/*             FILE'S LAST LINE HAD NO TERMINATING NEWLINE: BLANK-FILL AND */
/*             HAND IT OVER NOW, AND REPORT THE EOF ON THE NEXT CALL. */
L1:
    rd_linecut = FALSE_;
    rd_lineend = i__ - 1;
    if (i__ > *i1) {
	i__1 = *i2;
	for (k = i__; k <= i__1; ++k) {
	    card[k] = chars_1.space;
	}
	return 0;
    }
    *ieof = 2;
    return 0;
} /* rda1_ */

/*   G7: MPNAME -- "MOVES THE PNAME OF X TO THE BUFFER IN PACKED FORM" --
     stood here with no caller in either translation unit.  Removed rather
     than left to drift out of step with GETPN, which is the one decoder
     every string operation goes through.  */

/* Subroutine */ int wra4_(integer *lun, integer *line, integer *i1, integer *
	i2)
{
    /* Format strings */
    static char fmt_101[] = "(100a4)";

    /* System generated locals */
    integer i__1, i__2;

    /* Builtin functions */
    integer s_wsfe(cilist *), do_fio(integer *, char *, ftnlen), e_wsfe(void);

    /* Local variables */
    static integer i__, i3;

    /* Fortran I/O blocks */
    static cilist io___255 = { 0, 0, 0, fmt_101, 0 };


/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    /* Parameter adjustments */
    --line;

    /* Function Body */
    i3 = 1;
    i__1 = *i1;
    i__2 = *i2;
    for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__) {
	if (line[i__] != chars_1.space) {
	    i3 = i__;
	}
/* L10: */
    }
#ifdef FORTRAN_LIB
    io___255.ciunit = *lun;
    s_wsfe(&io___255);
    i__2 = *i1;
    i__1 = i3;
    for (i__ = i__2; i__ <= i__1 || i__ == i__2; ++i__) {
	do_fio(&c__1, (char *)&line[i__], (ftnlen)sizeof(integer));
    }
    e_wsfe();
#else
    i__2 = *i1;
    i__1 = i3;
    for (i__ = i__2; i__ <= i__1 || i__ == i__2; ++i__)
	f4_write(*lun, (char *)&line[i__], 4);
    f4_write_lf(*lun);
#endif
/* 101   FORMAT(1X,100A4) */
    return 0;
} /* wra4_ */

/* Subroutine */ int dmpout_(integer *lun, integer *area, integer *i1, 
	integer *i2)
{
    /* System generated locals */
    integer i__1, i__2;

    /* Builtin functions */
    integer s_wsue(cilist *), do_uio(integer *, char *, ftnlen), e_wsue(void);

    /* Local variables */
    static integer j;

    /* Fortran I/O blocks */
    static cilist io___256 = { 0, 0, 0, 0, 0 };


/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
/*      I3 = MAXREC/IBYTES */
/*      DO 10 I = I1,I2,I3 */
/*        MAX = I+I3-1 */
/*        IF (MAX.GT.I2) MAX = I2 */
    /* Parameter adjustments */
    --area;

    /* Function Body */
/* L10: */
#ifdef FORTRAN_LIB
    io___256.ciunit = *lun;
    s_wsue(&io___256);
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j) {
	do_uio(&c__1, (char *)&area[j], (ftnlen)sizeof(integer));
    }
    e_wsue();
#else
    i__1 = *i1;
    i__2 = *i2;
    for (j = i__1; j <= i__2 || j == i__1; ++j)
	f4_write(*lun, (char *)&area[j], 4);
#endif
    return 0;
} /* dmpout_ */

/*  Longest file name / status / format string XCALL and OPENF will accept.
    MKCHA clamps to this; anything longer is truncated rather than
    overrunning.  */
#define	XCALL_NAMELEN	255

integer openf_(integer *i__)
{
    /* System generated locals */
    integer ret_val;

    /* Local variables */
    extern /* Subroutine */ int mkcha_(integer *, char *, ftnlen, int *);
    integer x, ifile, iflg, imode, lun;
    int len;
    char name__[XCALL_NAMELEN + 1];
    char mode[4];

/*  (OPEN0 FILE INPUT MODE) reaches here as the list (FILE INPUT . MODE).
    INPUT non-NIL opens for reading, otherwise for writing; MODE non-NIL means
    a ROLLIN/ROLLOUT image, i.e. binary.  Returns the logical unit the file was
    opened on -- usable by INUNIT, OUTUNIT, ROLLIN and ROLLOUT -- or 0 if it
    could not be opened.  (This was a stub returning 0 unconditionally, so
    OPEN0 could only ever answer NIL.)  */

    x = *i__;
    *i__ = 0;
    if (x <= a_1.natom || x > a_1.nfreet) {
	return 0;
    }
    ifile = carcdr_1.car[x - 1];
    x = carcdr_1.cdr[x - 1];
    if (x <= a_1.natom || x > a_1.nfreet) {
	return 0;
    }
    iflg = carcdr_1.car[x - 1];
    imode = carcdr_1.cdr[x - 1];
/*                                      THE FILE NAME MUST BE AN ATOM */
    if (ifile <= b_1.nil || ifile > a_1.natomp) {
	return 0;
    }
    mkcha_(&ifile, name__, (ftnlen) XCALL_NAMELEN, &len);
    name__[len] = '\0';
    if (len < 1) {
	return 0;
    }
    strcpy(mode, iflg != b_1.nil ? "r" : "w");
    if (imode != b_1.nil) {
	strcat(mode, "b");
    }
/*                                      FIRST FREE UNIT ABOVE THE RESERVED */
/*                                      ONES (4 = SYSATOMS, 5/6 = TERMINAL) */
    for (lun = 10; lun <= b_1.maxlun; ++lun) {
	if (lun != b_1.lunsys && lun != b_1.lunins && lun != b_1.lunuts
		&& ! f4_isopen(lun)) {
	    break;
	}
    }
    if (lun > b_1.maxlun) {
	return 0;
    }
    if (f4_open(lun, name__, mode) != 0) {
	return 0;
    }
    *i__ = lun;
    ret_val = lun;
    return ret_val;
} /* openf_ */

/* Subroutine */ int rew_(integer *lun)
{
    /* System generated locals */
    alist al__1;

    /* Builtin functions */
#ifdef FORTRAN_LIB
    integer f_rew(alist *);

    al__1.aerr = 0;
    al__1.aunit = *lun;
    f_rew(&al__1);
#else
    return f4_rewind(*lun);
#endif
    return 0;
} /* rew_ */

/* Subroutine */ int eject_(integer *lun)
{
    /* Format strings */
    static char fmt_100[] = "(\0021\002)";

    /* Builtin functions */
    integer s_wsfe(cilist *), e_wsfe(void);

    /* Fortran I/O blocks */
    static cilist io___258 = { 0, 0, 0, fmt_100, 0 };

#ifdef FORTRAN_LIB
    io___258.ciunit = *lun;
    s_wsfe(&io___258);
    e_wsfe();
#else
    {
/*                                      THE FORTRAN WROTE '1' IN COLUMN 1, */
/*                                      I.E. CARRIAGE CONTROL FOR FORM FEED. */
/*                                      A BLANK -- WHICH IS WHAT USED TO GO */
/*                                      OUT HERE -- IS CARRIAGE CONTROL FOR */
/*                                      "SINGLE SPACE", SO (EJECT) DID NOTHING. */
	static const integer formfeed = '\f';
	f4_write_char(*lun, &formfeed);
    }
#endif
    return 0;
} /* eject_ */

integer xcall_(integer *fn, integer *x)
{
    /* System generated locals */
    integer ret_val, i__1;
    int	len2, len3, len4;
    olist o__1;
    cllist cl__1;

    /* Builtin functions */
    integer f_open(olist *), f_clos(cllist *);

    /* Local variables */
    extern /* Subroutine */ int mkcha_(integer *, char *, ftnlen, int *);
    static integer a1, a2, a3, a4;
    static struct { integer fill; char val[XCALL_NAMELEN+1]; char fill2[3]; } c2_st;
#define c2 c2_st.val
    static struct { integer fill; char val[XCALL_NAMELEN+1]; char fill2[3]; } c3_st;
#define c3 c3_st.val
    static struct { integer fill; char val[XCALL_NAMELEN+1]; char fill2[3]; } c4_st;
#define c4 c4_st.val
    extern integer getnum_(integer *);

/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */
    switch (*fn) {
	case 1:  goto L1000;
	case 2:  goto L2000;
	case 3:  goto L3000;
	case 4:  goto L4000;
	case 5:  goto L5000;
	case 6:  goto L6000;
	case 7:  goto L7000;
	case 8:  goto L8000;
	case 9:  goto L8000;
	case 10:  goto L9000;
    }
    goto L10000;
L1000:
    if (*x <= a_1.natom || *x > a_1.nfreet) {
	goto L10000;
    }
    a1 = carcdr_1.car[*x - 1];
    if (a1 <= a_1.nfreet || a1 > a_1.maxint) {
	goto L10000;
    }
    ret_val = a1;
    a1 = getnum_(&a1);
/*                                      LOGICAL UNIT MUST BE IN RANGE. */
    if (a1 < 1 || a1 > b_1.maxlun) {
	goto L10000;
    }
/*   F10: ... AND MUST NOT BE ONE OF THE RESERVED ONES.  OPENF ALREADY SKIPS  */
/*   4 (SYSATOMS), 5 AND 6 (THE TERMINAL) WHEN IT PICKS A FREE UNIT; XCALL    */
/*   DID NOT, SO (XCALL 1 '(5 "F" NEW FORMATTED)) REPOINTED STANDARD INPUT AT */
/*   AN OUTPUT FILE.  NOTHING IN THE LISP LAYER OR THE BUILD USES A UNIT      */
/*   BELOW 10.                                                               */
    if (a1 == b_1.lunsys || a1 == b_1.lunins || a1 == b_1.lunuts) {
	goto L10000;
    }
    *x = carcdr_1.cdr[*x - 1];
    if (*x <= a_1.natom || *x > a_1.nfreet) {
	goto L10000;
    }
    a2 = carcdr_1.car[*x - 1];
    if (a2 < b_1.nil || a2 > a_1.natomp) {
	goto L10000;
    }
    mkcha_(&a2, c2, (ftnlen)XCALL_NAMELEN, &len2);
    *x = carcdr_1.cdr[*x - 1];
/*   THE SPINE CELL MUST BE A CELL: THE BOUNDARY IS NATOM, THE SIZE OF THE   */
/*   ATOM AREA, NOT NATOMP, THE PART OF IT IN USE.  THE TWO TESTS ABOVE GET  */
/*   THIS RIGHT AND THESE TWO DID NOT; THE LOOSER FORM ADMITTED AN UNUSED    */
/*   ATOM SLOT, WHICH IS IN BOUNDS AND SO WAS HARMLESS, BUT THE FOUR SHOULD  */
/*   AGREE.  (THE *ELEMENT* TESTS BESIDE THEM CORRECTLY USE NATOMP: THEY ASK */
/*   FOR A LITERAL ATOM THAT EXISTS.)                                        */
    if (*x <= a_1.natom || *x > a_1.nfreet) {
	goto L10000;
    }
    a3 = carcdr_1.car[*x - 1];
    if (a3 <= b_1.nil || a3 > a_1.natomp) {
	goto L10000;
    }
    mkcha_(&a3, c3, (ftnlen)XCALL_NAMELEN, &len3);
    *x = carcdr_1.cdr[*x - 1];
    if (*x <= a_1.natom || *x > a_1.nfreet) {
	goto L10000;
    }
    a4 = carcdr_1.car[*x - 1];
    if (a4 <= b_1.nil || a4 > a_1.natomp) {
	goto L10000;
    }
    mkcha_(&a4, c4, (ftnlen)XCALL_NAMELEN, &len4);
#ifdef FORTRAN_LIB
    o__1.oerr = 1;
    o__1.ounit = a1;
    o__1.ofnmlen = XCALL_NAMELEN;
    o__1.ofnm = c2;
    o__1.orl = 0;
    o__1.osta = c3;
    o__1.oacc = 0;
    o__1.ofm = c4;
    o__1.oblnk = 0;
    i__1 = f_open(&o__1);
#else
    {
	    char   mode[4];
	    c2[len2] = '\0';
	    c3[len3] = '\0';
	    c4[len4] = '\0';
	    if (!stricmp(c3, "NEW"))
		    strcpy(mode, "w");
	    else if (!stricmp(c3, "APPEND"))
		    strcpy(mode, "a");
	    else
		    strcpy(mode, "r");
/*  `unix` is a GNU-mode predefined macro, so -std=c99 used to send the Linux
    build down the Windows branch and hand fopen "rt"/"wt".  Ask about the
    platform that actually needs the suffix.  */
#ifdef _WIN32
	    if (!stricmp(c4, "FORMATTED"))
		    strcat(mode, "t");
	    else
		    strcat(mode, "b");
#endif
	    i__1 = f4_open(a1, c2, mode);
    }
#endif
    if (i__1 != 0) {
	goto L10000;
    }

    return ret_val;

L2000:
    if (*x <= a_1.nfreet || *x > a_1.maxint) {
	goto L10000;
    }
    a1 = getnum_(x);
/*                                      LOGICAL UNIT MUST BE IN RANGE. */
    if (a1 < 1 || a1 > b_1.maxlun) {
	goto L10000;
    }
/*   F10: (XCALL 2 6) CLOSED STANDARD OUTPUT -- EVERYTHING AFTER IT VANISHED */
/*   AND THE INTERPRETER STILL EXITED 0.  (XCALL 2 5) CLOSED STANDARD INPUT. */
    if (a1 == b_1.lunsys || a1 == b_1.lunins || a1 == b_1.lunuts) {
	goto L10000;
    }
/*   N29: CLOSING THE SELECTED OUTPUT UNIT LEFT LUNUT POINTING AT IT, SO    */
/*   EVERY VALUE PRINTED AFTERWARDS WENT TO A CLOSED UNIT AND WAS LOST UNTIL */
/*   (OUTUNIT T).  WRITE A PENDING PARTIAL LINE INTO THE FILE, AS A CLOSE   */
/*   SHOULD, AND HAND OUTPUT BACK TO THE TERMINAL.  (CLOSING THE SELECTED   */
/*   INPUT UNIT ALREADY FALLS BACK TO THE TERMINAL, IN RDA1.)               */
    if (a1 == b_1.lunut && f4_isopen(a1)) {
	if (b_1.prtpos > b_1.lmarg && b_1.iflg1 == b_1.nil
		&& b_1.iflg2 == b_1.nil) {
	    terpri_();
	}
	b_1.lunut = b_1.lunuts;
    }
#ifdef FORTRAN_LIB
    cl__1.cerr = 1;
    cl__1.cunit = a1;
    cl__1.csta = 0;
    i__1 = f_clos(&cl__1);
#else
    i__1 = f4_close(a1);
#endif
/*                                      ! N15: A CLOSED UNIT CANNOT END A READ */
/*                                      ! (P23: ALSO WHEN THE CLOSE COMPLAINS; */
/*                                      ! THE UNIT IS CLOSED EITHER WAY)       */
    if (a1 == rd_eofunit) {
	rd_eofunit = 0;
    }
/*   P23: F4_CLOSE ANSWERS 2 WHEN SOMETHING WRITTEN TO THE UNIT NEVER        */
/*   REACHED THE FILE -- A FULL DISK, A UNIT OPENED FOR INPUT.  THE UNIT IS  */
/*   CLOSED, AND THE VALUE IS NIL SO THE CALLER CAN TELL; MAKEFILE DOES.     */
    if (i__1 != 0) {
	goto L10000;
    }
    ret_val = *x;
    return ret_val;
/*   N15: (XCALL 3 N) -- END-OF-FILE ON UNIT N ENDS THE READ IN PROGRESS   */
/*   INSTEAD OF CONTINUING FROM THE TERMINAL (0 = NO SUCH UNIT).  RETURNS  */
/*   THE PREVIOUS SETTING, SO LOAD AND READFILE CAN NEST.  SEE RD_EOFUNIT. */
L3000:
    if (*x <= a_1.nfreet || *x > a_1.maxint) {
	goto L10000;
    }
    a1 = getnum_(x);
    if (a1 < 0 || a1 > b_1.maxlun) {
	goto L10000;
    }
    ret_val = rd_eofunit + a_1.numadd;
    rd_eofunit = a1;
    return ret_val;
/*   N14: MAKEFILE OPENED ITS DESTINATION FOR WRITING -- TRUNCATING IT --  */
/*   BEFORE IT WROTE A BYTE, SO AN ABANDONED RUN HAD ALREADY DESTROYED THE */
/*   PREVIOUS GOOD COPY AND LEFT A FILE CUT OFF WHERE THE FAILURE HAPPENED. */
/*   IT NOW WRITES A TEMPORARY FILE BESIDE IT AND NEEDS TWO PRIMITIVES:    */
/*   (XCALL 4 (FROM TO)) RENAMES FROM OVER TO AND RETURNS TO;              */
/*   (XCALL 5 NAME) DELETES NAME AND RETURNS IT.  NIL MEANS IT FAILED.     */
/*   WINDOWS' RENAME WILL NOT REPLACE AN EXISTING FILE, SO THERE THE       */
/*   TARGET IS REMOVED FIRST.                                              */
L4000:
    if (*x <= a_1.natom || *x > a_1.nfreet) {
	goto L10000;
    }
    a2 = carcdr_1.car[*x - 1];
    a1 = carcdr_1.cdr[*x - 1];
    if (a2 <= b_1.nil || a2 > a_1.natomp || a1 <= a_1.natom || a1 >
	    a_1.nfreet) {
	goto L10000;
    }
    a3 = carcdr_1.car[a1 - 1];
    if (a3 <= b_1.nil || a3 > a_1.natomp) {
	goto L10000;
    }
    mkcha_(&a2, c2, (ftnlen)XCALL_NAMELEN, &len2);
    c2[len2] = '\0';
    mkcha_(&a3, c3, (ftnlen)XCALL_NAMELEN, &len3);
    c3[len3] = '\0';
    if (len2 < 1 || len3 < 1) {
	goto L10000;
    }
#ifdef _WIN32
    remove(c3);
#endif
    if (rename(c2, c3) != 0) {
	goto L10000;
    }
    ret_val = a3;
    return ret_val;
L5000:
    if (*x <= b_1.nil || *x > a_1.natomp) {
	goto L10000;
    }
    mkcha_(x, c2, (ftnlen)XCALL_NAMELEN, &len2);
    c2[len2] = '\0';
    if (len2 < 1 || remove(c2) != 0) {
	goto L10000;
    }
    ret_val = *x;
    return ret_val;
/*   U2.48: (XCALL 6 N) IS THE MILLISECOND CLOCK N (0-3, SEE F4_CLOCK_MS).   */
/*   THE VALUE IS A SMALL INTEGER; A CLOCK PAST THE SMALL-INTEGER RANGE      */
/*   STAYS AT THE TOP OF IT, AND ANYTHING BUT 0-3 ANSWERS NIL.               */
L6000:
    if (*x <= a_1.nfreet || *x > a_1.maxint) {
	goto L10000;
    }
    {
	long ms = f4_clock_ms((int) getnum_(x));
	if (ms < 0) {
	    goto L10000;
	}
	if (ms > (long) a_1.ismall) {
	    ms = (long) a_1.ismall;
	}
	ret_val = (integer) ms + a_1.numadd;
    }
    return ret_val;
/*   U3.14: (XCALL 7 (M N)) IS M TO THE POWER N AS A REAL, FOR EXPT WITH A    */
/*   FRACTIONAL EXPONENT.  NIL IF EITHER IS NOT A NUMBER OR THE RESULT IS NOT  */
/*   ONE (A NEGATIVE BASE, AN OVERFLOW).                                       */
L7000:
    if (*x <= a_1.natom || *x > a_1.nfreet) {
	goto L10000;
    }
    a1 = carcdr_1.car[*x - 1];
    a2 = carcdr_1.cdr[*x - 1];
    if (a2 <= a_1.natom || a2 > a_1.nfreet) {
	goto L10000;
    }
    a2 = carcdr_1.car[a2 - 1];
    if (a1 <= a_1.nfreet || a1 > a_1.maxint || a2 <= a_1.nfreet
	    || a2 > a_1.maxint) {
	goto L10000;
    }
    {
	extern doublereal gtreal_(integer *, integer *);
	extern integer mkreal_(real *);
	integer dummy;
	doublereal bm, bn, br;
	real rr;
	bm = a1 > a_1.bignum ? (doublereal) getnum_(&a1) : gtreal_(&a1, &dummy);
	bn = a2 > a_1.bignum ? (doublereal) getnum_(&a2) : gtreal_(&a2, &dummy);
	br = pow(bm, bn);
	if (br != br || br > 3.0e38 || br < -3.0e38) {
	    goto L10000;
	}
	rr = (real) br;
	ret_val = mkreal_(&rr);
    }
    return ret_val;
/*   XCALL 8 (OP X Y): THE MATHEMATICAL FUNCTIONS, VALUE A REAL.              */
/*   XCALL 9 (OP A B): INTEGER OPERATIONS, VALUE AN INTEGER.                  */
/*   BOTH ANSWER NIL FOR A BAD ARGUMENT OR A RESULT OUT OF RANGE.  Y AND B    */
/*   MAY BE LEFT OUT.                                                         */
L8000:
    {
	extern doublereal gtreal_(integer *, integer *);
	extern integer mkreal_(real *), mknum_(integer *);
	integer dummy, n, v[3];
	doublereal d[3], br;
	real rr;
	a1 = *x;
	for (n = 0; n < 3; ++n) {
	    d[n] = 0.;
	    v[n] = 0;
	    if (a1 <= a_1.natom || a1 > a_1.nfreet) {
		continue;
	    }
	    a2 = carcdr_1.car[a1 - 1];
	    a1 = carcdr_1.cdr[a1 - 1];
	    if (a2 <= a_1.nfreet || a2 > a_1.maxint) {
		goto L10000;
	    }
	    v[n] = getnum_(&a2);
	    d[n] = a2 > a_1.bignum ? (doublereal) v[n] : gtreal_(&a2, &dummy);
	}
	if (*fn == 9) {
	    long long r;
	    unsigned int u = (unsigned int) v[1];
	    switch (v[0]) {
		case 1:  r = v[1] & v[2];  break;
		case 2:  r = v[1] | v[2];  break;
		case 3:  r = v[1] ^ v[2];  break;
/*                                      4: ARITHMETIC SHIFT, 5: LOGICAL.      */
		case 4:
		    if (v[2] >= 0) {
			r = v[2] > 31 ? 0 : (long long) ((unsigned long long) (long long) v[1] << v[2]);
		    } else {
			r = v[2] < -31 ? (v[1] < 0 ? -1 : 0) : (v[1] >> -v[2]);
		    }
		    break;
		case 5:
		    if (v[2] >= 0) {
			r = v[2] > 31 ? 0 : (integer) (u << v[2]);
		    } else {
			r = v[2] < -31 ? 0 : (integer) (u >> -v[2]);
		    }
		    break;
/*                                      6: NEXT STATE OF THE RANDOM GENERATOR */
		case 6:
		    r = (long long) (((unsigned long long) u * 1103515245ULL + 12345ULL)
			    & 0x1fffffffULL);
		    break;
		default:  goto L10000;
	    }
	    if (r > 2147483647LL || r < -2147483647LL) {
		goto L10000;
	    }
	    dummy = (integer) r;
	    return mknum_(&dummy);
	}
/*                                      OP + 20: THE ANGLE IS IN DEGREES.     */
	n = v[0] > 20;
	if (n) {
	    v[0] -= 20;
	    if (v[0] >= 4 && v[0] <= 6) {
		d[1] *= 3.14159265358979323846 / 180.;
	    }
	}
	switch (v[0]) {
	    case 1:  br = sqrt(d[1]);  break;
	    case 2:  br = log(d[1]);  break;
	    case 3:  br = exp(d[1]);  break;
	    case 4:  br = sin(d[1]);  break;
	    case 5:  br = cos(d[1]);  break;
	    case 6:  br = tan(d[1]);  break;
	    case 7:  br = asin(d[1]);  break;
	    case 8:  br = acos(d[1]);  break;
	    case 9:  br = atan(d[1]);  break;
	    case 10:  br = atan2(d[1], d[2]);  break;
	    default:  goto L10000;
	}
	if (n && v[0] >= 7) {
	    br *= 180. / 3.14159265358979323846;
	}
	if (br != br || br > 3.0e38 || br < -3.0e38) {
	    goto L10000;
	}
	rr = (real) br;
	return mkreal_(&rr);
    }
/*   XCALL 10 X: A NUMBER IS A CHARACTER CODE, THE VALUE THE ONE-CHARACTER    */
/*   ATOM (NOT UPSHIFTED, WHATEVER SYSFLAG SAYS); A LITERAL ATOM OR STRING    */
/*   GIVES THE CODE OF ITS FIRST CHARACTER, NIL IF IT HAS NONE.               */
L9000:
    {
	extern integer matom_(integer *), getpn_(integer *, integer *, integer *,
		integer *), mknum_(integer *);
	integer main, jb, ipl, ich, one = 1, save;
	if (*x > a_1.nfreet && *x <= a_1.maxint) {
	    ich = getnum_(x);
	    if (ich < 1 || ich > 255) {
		goto L10000;
	    }
	    b_1.abuff[0] = ich | 0x20202000;
	    save = b_1.dreg[3];
	    b_1.dreg[3] = b_1.nil;
	    ret_val = matom_(&one);
	    b_1.dreg[3] = save;
	    return ret_val;
	}
	if (getpn_(x, &main, &jb, &ipl) < 0 || ipl < 1) {
	    goto L10000;
	}
	getch_(b_1.pname, &ich, &jb);
	ich &= 0xFF;
	return mknum_(&ich);
    }
L10000:
    ret_val = b_1.nil;
    return ret_val;
} /* xcall_ */

#undef c4
#undef c3
#undef c2


/* Subroutine */ int mkcha_(integer *addr__, char *a, ftnlen a_len, int *len)
{
#ifdef FORTRAN_LIB
    /* System generated locals */
    address a__1[2];
    integer i__1, i__2, i__3[2];
    char ch__1[1];

    /* Builtin functions */
    /* Subroutine */ int s_copy(char *, char *, ftnlen, ftnlen), s_cat(char *,
	     char **, integer *, integer *, ftnlen);

    /* Local variables */
    static integer iqqn, iqqq[50], iqqr, i__;

/*     RECUR 5 */
/* OMMON AND INTEGER DECLARATIONS */
/* OMMON AND INTEGER DECLARATIONS END */



    iqqr = b_1.pnp[*addr__ - 1];
    iqqn = b_1.pnp[*addr__];

    i__1 = iqqn - iqqr;
    if (len)
	    *len = i__1;
    for (i__ = 1; i__ <= i__1 || i__ == 1; ++i__) {
/* L60: */
	i__2 = iqqr - 1 + i__;
	getch_(b_1.pname, &iqqq[i__ - 1], &i__2);
    }

/*     A=CHAR(IQQQ(1)/CHDIV) */
    *(unsigned char *)&ch__1[0] = iqqq[0] % 256;
    s_copy(a, ch__1, a_len, (ftnlen)1);
    i__2 = iqqn - iqqr;
    for (i__ = 2; i__ <= i__2 || i__ == 2; ++i__) {
/*  70 A=A(1:I-1) // CHAR(IQQQ(I)/CHDIV) */
/* L70: */
/* Writing concatenation */
	i__3[0] = i__ - 1, a__1[0] = a;
	*(unsigned char *)&ch__1[0] = iqqq[i__ - 1] % 256;
	i__3[1] = 1, a__1[1] = ch__1;
	s_cat(a, a__1, i__3, &c__2, a_len);
    }
#else

    int	iqqr, iqqn, i__1, n;
    char	*p;
    integer smain, sjb, sipl;
    extern integer getpn_(integer *, integer *, integer *, integer *);

/*  N45: A SUBSTRING'S OWN PRINT NAME IS EMPTY -- ITS CHARACTERS ARE IN THE
    STRING IT IS A SUBSTRING OF -- SO READING PNP DIRECTLY MADE OPEN0 AND
    XCALL REFUSE (SUBSTRING "xfile.lisp" 2) AS A FILE NAME.  GETPN, THE
    DECODER EVERY STRING OPERATION USES, GIVES THE RIGHT BYTES.  */
    if (getpn_(addr__, &smain, &sjb, &sipl) < 0) {
	sjb = 1;
	sipl = 0;
    }
    iqqr = sjb;
    iqqn = sjb + sipl;

    i__1 = iqqn - iqqr;
/*  Never write past the caller's buffer.  LEN reports what was actually
    stored, so the caller can terminate the string in bounds.  */
    if (i__1 < 0)
	    i__1 = 0;
    if (i__1 > (int) a_len)
	    i__1 = (int) a_len;
    if (len)
	    *len = i__1;
    p = ((char *) b_1.pname) + iqqr - 1;
    for (n=0 ; n++ < i__1 ; )
	    *a++ = *p++;
#endif

    return 0;
} /* mkcha_ */

/* Subroutine */ static void brserv_(int sig)
{
/* --  INTERRUPT HANDLER */
/* --  A handler may only touch a volatile sig_atomic_t, so it just raises a */
/* --  flag; the interpreter turns that into ERRTYP/IBREAK when it polls. */
    (void) sig;
    f4_break_pending = 1;
    signal(SIGINT, brserv_);	/*  re-arm, for System V signal semantics  */
} /* brserv_ */


/* Subroutine */ int brset_(void)
{
/* -- THIS SUBROUTINE IS CALLED INITIALLY AND SHOULD SET UP TERMINAL */
/* -- INTERRUPTS SO THAT THE SUBROUTINE BRSERV IS CALLED WHENEVER THE */
/* -- USER TYPES AN INTERRUPT CHARACTER (E.G. CTRL-H ON DEC, */
/* -- CTRL-C ON VAX11, BREAK ON IBM) */
	signal(SIGINT, brserv_);
    return 0;
} /* brset_ */

static void usage(char *cmd) {
	fprintf(stderr, "Usage:\n");
	fprintf(stderr, "\t%s  [-ZN]...  FILE.IMG\n", cmd);
	fprintf(stderr, "\t%s  [-ZN]...  -x\n", cmd);
	fprintf(stderr, "\t%s  -h\n\n", cmd);

	fprintf(stderr, "\tWhere Z is one of:\n\n");
	fprintf(stderr, "\tc = car/cdr cells (default %d)\n", CELLS);
	fprintf(stderr, "\ta = atoms (default %d, minimum 100)\n", ATOMS);
	fprintf(stderr, "\ts = stack space (default %d, minimum 500)\n", STACK);
	fprintf(stderr, "\tp = print names / strings / reals / arrays (default %d)\n\n", ARRAY);
	fprintf(stderr, "\tp must be at least a + 100, and c at least a + 1000,\n");
	fprintf(stderr, "\tso raising -a may mean raising -p too.\n\n");

	fprintf(stderr, "\tN = a number, attached (-c200000) or as the next argument (-c 200000)\n\n");
	
	fprintf(stderr, "\t-x = do not load an image, however, require SYSATOMS file\n");
	fprintf(stderr, "\t-h = display this help message\n");
	fprintf(stderr, "\tFILE.IMG = an image file name\n\n");
	fprintf(stderr, "You'll typically want to start the system with at least the BASIC.IMG image.\n");
	fprintf(stderr, "Without that, the system is quite bare.\n\n");
}
