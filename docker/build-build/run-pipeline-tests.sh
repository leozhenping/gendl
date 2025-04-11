#!/bin/bash

# Do NOT exit on error for now, so we can see all output
# set -e

# Trap signals to ensure clean exit of child processes
trap 'kill -TERM $PID 2>/dev/null; wait $PID 2>/dev/null; exit 1' SIGINT SIGTERM

# Path to pipeline tests
PIPELINE_TESTS="/opt/gendl/gdl/pipeline-tests.lisp"

# Timeout for pipeline tests (60 seconds)
TIMEOUT=60

# Check if timeout command is available
if ! command -v timeout >/dev/null 2>&1; then
    echo "Error: 'timeout' command not found. Please ensure coreutils is installed."
    exit 1
fi

# Function to run a command with logging and timeout
run_with_timeout() {
    local cmd="$1"
    local log_file="$2"

    echo "Running command: $cmd"
    # Check if the binary is executable
    binary=$(echo "$cmd" | awk '{print $1}')
    if [ ! -x "$binary" ]; then
        echo "Error: $binary is not executable or not found."
        ls -l "$binary" || true
        exit 1
    fi

    # Run the command with timeout and redirect output
    timeout --kill-after=10s $TIMEOUT $cmd < /dev/null > "$log_file" 2>&1 &
    PID=$!
    echo "Started process with PID $PID"

    # Wait for the process to complete
    wait $PID
    STATUS=$?

    # Print the log file
    if [ -f "$log_file" ]; then
        echo "Command output:"
        cat "$log_file"
        rm -f "$log_file"
    else
        echo "No log file generated at $log_file"
    fi

    return $STATUS
}

# Common Lisp evaluation commands with intermediate logging
CCL_EVAL="(progn (format t \"Loading Quicklisp...~%\") (force-output) (gendl:load-quicklisp) (format t \"Starting GDL...~%\") (force-output) (gdl:start-gdl!) (format t \"Loading pipeline tests...~%\") (force-output) (load \"$PIPELINE_TESTS\"))"
SBCL_EVAL="(progn (format t \"Loading Quicklisp...~%\") (force-output) (gendl:load-quicklisp) (format t \"Starting GDL...~%\") (force-output) (gdl:start-gdl!) (format t \"Loading pipeline tests...~%\") (force-output) (load \"$PIPELINE_TESTS\"))"

# Check for gdl-ccl and run it if available, otherwise fall back to gdl-sbcl
if [ -e /opt/gendl/gdl/program/gdl-ccl ]; then
    echo "Running pipeline tests with gdl-ccl..."
    run_with_timeout "/opt/gendl/gdl/program/gdl-ccl -n -b -e \"$CCL_EVAL\"" "/tmp/gdl-ccl.log"
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "gdl-ccl failed with exit status $STATUS"
        exit $STATUS
    fi
else
    echo "gdl-ccl not found, running pipeline tests with gdl-sbcl..."
    run_with_timeout "/opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --eval \"$SBCL_EVAL\"" "/tmp/gdl-sbcl.log"
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "gdl-sbcl failed with exit status $STATUS"
        exit $STATUS
    fi
fi

echo "Pipeline tests completed successfully."
exit 0
