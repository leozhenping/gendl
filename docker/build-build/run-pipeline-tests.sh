#!/bin/bash

# Exit on error to fail fast
set -e

# Trap signals to ensure clean exit of child processes
trap 'kill -TERM $PID 2>/dev/null; wait $PID 2>/dev/null; exit 1' SIGINT SIGTERM

# Path to pipeline tests
PIPELINE_TESTS_LISP="/opt/gendl/gdl/pipeline-tests.lisp"

# Timeout for pipeline tests (60 seconds)
TIMEOUT=60

# Check for gdl-ccl and run it if available, otherwise fall back to gdl-sbcl
if [ -e /opt/gendl/gdl/program/gdl-ccl ]; then
    echo "Running pipeline tests with gdl-ccl (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))..."
    "/opt/gendl/gdl/program/gdl-ccl -n -b --load \"$PIPELINE_TESTS_LISP\"" 
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "gdl-ccl failed with exit status $STATUS (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
        exit $STATUS
    fi
else
    echo "gdl-ccl not found, running pipeline tests with gdl-sbcl (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))..."
    "/opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --load \"$PIPELINE_TESTS_LISP\""
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "gdl-sbcl failed with exit status $STATUS (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
        exit $STATUS
    fi
fi

echo "Pipeline tests completed successfully (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))."
exit 0
