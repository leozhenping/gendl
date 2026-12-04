#!/bin/bash

# Shipped as /opt/gendl/run-pipeline-tests.sh in the Gendl images: run
# the regression suite in the image's own Lisp and exit with its status.

# Path to pipeline tests
PIPELINE_TESTS_LISP="/opt/gendl/pipeline-tests.lisp"

echo "Running pipeline tests (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))..."

# The Lisp is started with address space layout randomization off
# (setarch -R) where the container allows it.  A container under
# Docker's default seccomp profile does not: there setarch answers
# "failed to set personality ... Operation not permitted" and starts
# nothing.  So it is tried on a command that does nothing first, and the
# Lisp is started without it where it is refused.
if setarch -R true 2>/dev/null; then
    NO_ASLR="setarch -R"
else
    NO_ASLR=""
    echo "setarch -R is not permitted in this container; running the tests without it."
fi

# gdl-ccl if the image has it, otherwise gdl-sbcl
if [ -e /opt/gendl/gdl/program/gdl-ccl ]; then
    GENDL_EXE=gdl-ccl
    $NO_ASLR /opt/gendl/gdl/program/gdl-ccl -n -b --load "$PIPELINE_TESTS_LISP"
else
    GENDL_EXE=gdl-sbcl
    $NO_ASLR /opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --load "$PIPELINE_TESTS_LISP"
fi
STATUS=$?

if [ $STATUS -ne 0 ]; then
    echo "$GENDL_EXE failed with exit status $STATUS (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
    exit $STATUS
fi

echo "Pipeline tests completed successfully (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))."
exit 0
