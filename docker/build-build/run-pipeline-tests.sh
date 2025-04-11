#!/bin/bash

# Exit on error to fail fast
set -e

# Trap signals to ensure clean exit of child processes
trap 'kill -TERM $PID 2>/dev/null; wait $PID 2>/dev/null; exit 1' SIGINT SIGTERM

# Path to pipeline tests
PIPELINE_TESTS_LISP="/opt/gendl/gdl/pipeline-tests.lisp"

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

    echo "Running command: $cmd (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
    # Check if the binary is executable
    binary=$(echo "$cmd" | awk '{print $1}')
    if [ ! -x "$binary" ]; then
        echo "Error: $binary is not executable or not found (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))."
        ls -l "$binary" || true
        exit 1
    fi

    # Run the command with timeout and redirect output
    timeout --kill-after=10s $TIMEOUT $cmd < /dev/null > "$log_file" 2>&1 &
    PID=$!
    echo "Started process with PID $PID (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"

    # Wait for the process to complete
    wait $PID
    STATUS=$?

    # Always display the log file contents to stdout
    if [ -f "$log_file" ]; then
        echo "Command output (timestamp: $(date '+%Y-%m-%d %H:%M:%S')):"
        cat "$log_file"
    else
        echo "No log file generated at $log_file (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
    fi

    # Clean up the log file only on success
    if [ $STATUS -eq 0 ]; then
        rm -f "$log_file"
    else
        echo "Keeping log file at $log_file for debugging (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
    fi

    return $STATUS
}

# Check for gdl-ccl and run it if available, otherwise fall back to gdl-sbcl
if [ -e /opt/gendl/gdl/program/gdl-ccl ]; then
    echo "Running pipeline tests with gdl-ccl (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))..."
    run_with_timeout "/opt/gendl/gdl/program/gdl-ccl -n -b --load \"$PIPELINE_TESTS_LISP\"" "/tmp/gdl-ccl.log"
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "gdl-ccl failed with exit status $STATUS (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
        exit $STATUS
    fi
else
    echo "gdl-ccl not found, running pipeline tests with gdl-sbcl (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))..."
    run_with_timeout "/opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --load \"$PIPELINE_TESTS_LISP\"" "/tmp/gdl-sbcl.log"
    STATUS=$?
    if [ $STATUS -ne 0 ]; then
        echo "gdl-sbcl failed with exit status $STATUS (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))"
        exit $STATUS
    fi
fi

echo "Pipeline tests completed successfully (timestamp: $(date '+%Y-%m-%d %H:%M:%S'))."
exit 0
