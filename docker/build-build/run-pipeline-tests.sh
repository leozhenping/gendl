#!/bin/bash

# Exit on any error
set -e

# Trap signals to ensure clean exit of child processes
trap 'kill -TERM $PID 2>/dev/null; wait $PID 2>/dev/null; exit 1' SIGINT SIGTERM

# Path to pipeline tests
PIPELINE_TESTS="/opt/gendl/gdl/pipeline-tests.lisp"

# Timeout for pipeline tests (60 seconds)
TIMEOUT=60

# Common Lisp evaluation command
CCL_EVAL="(progn (gendl:load-quicklisp) (gdl:start-gdl!) (load \"$PIPELINE_TESTS\"))"
SBCL_EVAL="(progn (gendl:load-quicklisp) (gdl:start-gdl!) (load \"$PIPELINE_TESTS\"))"

# Check for gdl-ccl and run it if available, otherwise fall back to gdl-sbcl
if [ -e /opt/gendl/gdl/program/gdl-ccl ]; then
    echo "Running pipeline tests with gdl-ccl..."
    # Run with timeout, redirect input/output, and run in background to trap signals
    timeout $TIMEOUT /opt/gendl/gdl/program/gdl-ccl -n -b -e "$CCL_EVAL" < /dev/null > /tmp/gdl-ccl.log 2>&1 &
    PID=$!
    wait $PID
    STATUS=$?
    cat /tmp/gdl-ccl.log
    rm -f /tmp/gdl-ccl.log
    if [ $STATUS -ne 0 ]; then
        echo "gdl-ccl failed with exit status $STATUS"
        exit 1
    fi
else
    echo "gdl-ccl not found, running pipeline tests with gdl-sbcl..."
    # Run with timeout, redirect input/output, and run in background to trap signals
    timeout $TIMEOUT /opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --eval "$SBCL_EVAL" < /dev/null > /tmp/gdl-sbcl.log 2>&1 &
    PID=$!
    wait $PID
    STATUS=$?
    cat /tmp/gdl-sbcl.log
    rm -f /tmp/gdl-sbcl.log
    if [ $STATUS -ne 0 ]; then
        echo "gdl-sbcl failed with exit status $STATUS"
        exit 1
    fi
fi

echo "Pipeline tests completed successfully."
exit 0
