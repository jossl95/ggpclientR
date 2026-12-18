#!/bin/sh
# Run the tests: ./run-tests.sh, or ./run-tests.sh client for the test files whose name matches "client".
# The package is installed first: background workers load the installed one. R_LIBS_USER may hold packages that are
# not installed system-wide. The test against the Python package runs when there is a Python with ggp_client:
# RETICULATE_PYTHON, else the virtual environment of the ggp_client repository next to this one (../ggp_client/.venv).
export LC_ALL=${LC_ALL:-C.UTF-8}
cd "$(dirname "$0")"
if [ -z "${RETICULATE_PYTHON:-}" ] && [ -x ../ggp_client/.venv/bin/python ]; then
  RETICULATE_PYTHON="$(cd ../ggp_client/.venv/bin && pwd)/python"
  export RETICULATE_PYTHON
fi
log=$(mktemp)
if ! R CMD INSTALL --no-docs . ${R_LIBS_USER:+-l "${R_LIBS_USER%%:*}"} >"$log" 2>&1; then
  cat "$log"
  rm -f "$log"
  echo "R CMD INSTALL failed: the tests would run against the version that was installed before."
  exit 1
fi
rm -f "$log"
Rscript -e 'f <- commandArgs(trailingOnly = TRUE); devtools::load_all(quiet = TRUE)
testthat::test_dir("tests/testthat", filter = if (length(f)) f[1], reporter = "summary", load_package = "none")' "$@"
