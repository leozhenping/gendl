#!/bin/bash

# Exit on error to fail fast
set -e

# Path to pipeline tests
PIPELINE_TESTS_LISP="/opt/gendl/pipeline-tests.lisp"

echo "Running pipeline tests (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))..."

# Check for gdl-ccl and run it if available, otherwise fall back to gdl-sbcl
if [ -e /opt/gendl/gdl/program/gdl-ccl ]; then
    setarch -R /opt/gendl/gdl/program/gdl-ccl -n -b --load "$PIPELINE_TESTS_LISP" 
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "setarch -R gdl-ccl failed with exit status $STATUS (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
        exit $STATUS
    fi
else
    setarch -R /opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --load "$PIPELINE_TESTS_LISP"
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "setarch -R gdl-sbcl failed with exit status $STATUS (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
        exit $STATUS
    fi
fi

echo "Pipeline tests completed successfully (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))."
exit 0
