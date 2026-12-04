# The usage text showed the image file as optional, "[FILE.IMG]", but main()
# refuses to start without one unless -x is given ("Image file required").
# It now lists the three forms that run: options and FILE.IMG, options and
# -x, and -h.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rc=0
"$LISPF4" -h < /dev/null > help.txt 2>&1
grep -q '\[FILE\.IMG\]' help.txt && { echo "the usage text still shows the image file as optional:"; sed -n 2p help.txt; rc=1; }
grep -q '\[-ZN\]\.\.\.  FILE\.IMG$' help.txt || { echo "the usage text does not show FILE.IMG as required"; rc=1; }
grep -q '\[-ZN\]\.\.\.  -x$' help.txt || { echo "the usage text does not show the -x form"; rc=1; }
"$LISPF4" < /dev/null > none.txt 2>&1
st=$?
[ "$st" -ne 0 ] || { echo "no image and no -x: exit status 0"; rc=1; }
grep -q 'Image file required' none.txt || { echo "no image and no -x did not say an image is required"; rc=1; }
exit $rc
