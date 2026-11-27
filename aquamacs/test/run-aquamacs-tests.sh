#!/bin/bash
# Run the Aquamacs ERT test suite against the built Aquamacs binary.
#
# Usage:
#   aquamacs/test/run-aquamacs-tests.sh [SELECTOR]
#
# SELECTOR is a regexp matched against test names (default: "^aquamacs-").
# Examples:
#   aquamacs/test/run-aquamacs-tests.sh               # all aquamacs- tests
#   aquamacs/test/run-aquamacs-tests.sh "^aquamacs-menu-"
#   aquamacs/test/run-aquamacs-tests.sh aquamacs-menu-file-open
#
# The tests need the full Aquamacs initialization (menus, keymaps),
# which `aquamacs-setup' only does in an interactive session: the
# (unless noninteractive ...) guard in site-start.el skips it under
# --batch.  So this script starts the GUI app (a window appears
# briefly), runs the tests once startup is complete, writes the ERT
# report to a file, and quits.  The user's init file is not loaded.
#
# It must be run from the root of the source tree.  The exit status is
# 0 if all tests gave the expected result, 1 if any did not, and 2 if
# the run itself failed.

set -e

SELECTOR="${1:-^aquamacs-}"
TIMEOUT=120                     # seconds to wait for the run to finish

AQUAMACS_BIN="nextstep/Aquamacs.app/Contents/MacOS/Aquamacs"
TEST_DIR="aquamacs/test"

if [ ! -x "${AQUAMACS_BIN}" ]; then
    echo "Error: Aquamacs binary not found at ${AQUAMACS_BIN}" >&2
    echo "Build Aquamacs first with aquamacs/build/build-aquamacs.sh" >&2
    exit 2
fi

if ! ls "${TEST_DIR}"/*-tests.el >/dev/null 2>&1; then
    echo "No test files found in ${TEST_DIR}/" >&2
    exit 2
fi

WORK_DIR=$(mktemp -d -t aquamacs-tests)
trap 'rm -rf "${WORK_DIR}"' EXIT
DRIVER="${WORK_DIR}/driver.el"
REPORT="${WORK_DIR}/report.txt"

# The driver gets its parameters from the environment, so the selector
# needs no Lisp quoting.  ERT's batch reporter writes with `message',
# which in the GUI does not reach stdout; the advice copies each
# message to the report file.
cat > "${DRIVER}" <<'EOF'
(defun aquamacs-test-driver--run ()
  (let ((report (getenv "AQUAMACS_TEST_REPORT"))
        (status 2))
    (advice-add 'message :before
                (lambda (fmt &rest args)
                  (when fmt
                    (write-region (concat (apply #'format-message fmt args) "\n")
                                  nil report t 'silent)))
                '((name . aquamacs-test-driver--report)))
    ;; When a test fails, ERT visits the test file to report its line;
    ;; a local-variables prompt there would block the run.
    (setq enable-local-variables :safe)
    (condition-case err
        (progn
          (require 'ert)
          (dolist (f (directory-files (getenv "AQUAMACS_TEST_DIR") t
                                      "-tests\\.el\\'"))
            (load f nil t))
          (let ((stats (ert-run-tests-batch (getenv "AQUAMACS_TEST_SELECTOR"))))
            (setq status (if (zerop (ert-stats-completed-unexpected stats))
                             0 1))))
      ;; `debug' lets ERT's own handling of test failures run first.
      ((debug error) (message "Error running tests: %S" err)))
    ;; Don't save session state etc. into the user's preferences.
    (setq kill-emacs-hook nil)
    (kill-emacs status)))

;; Wait until Aquamacs has finished starting up.
(add-hook 'emacs-startup-hook
          (lambda () (run-at-time 2 nil #'aquamacs-test-driver--run)))
EOF

echo "Running ERT tests: selector = ${SELECTOR}"
echo "Test files: ${TEST_DIR}/*-tests.el"
echo

AQUAMACS_TEST_SELECTOR="${SELECTOR}" \
AQUAMACS_TEST_DIR="$(pwd)/${TEST_DIR}" \
AQUAMACS_TEST_REPORT="${REPORT}" \
    "${AQUAMACS_BIN}" --no-init-file -l "${DRIVER}" >/dev/null 2>&1 &
PID=$!

for ((i = 0; i < TIMEOUT; i++)); do
    kill -0 "${PID}" 2>/dev/null || break
    sleep 1
done
if kill -0 "${PID}" 2>/dev/null; then
    kill "${PID}"
    [ -f "${REPORT}" ] && cat "${REPORT}"
    echo "Error: tests did not finish within ${TIMEOUT} seconds" >&2
    exit 2
fi

set +e
wait "${PID}"
STATUS=$?
set -e

if [ -f "${REPORT}" ]; then
    cat "${REPORT}"
else
    echo "Error: Aquamacs produced no test report (exit status ${STATUS})" >&2
    exit 2
fi
exit "${STATUS}"
