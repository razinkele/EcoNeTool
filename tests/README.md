# EcoNeTool Tests

This directory contains all test, validation, debug, and fix scripts for the EcoNeTool application.

## Test Suites

### Habitat Map Loading Tests (NEW)
Comprehensive tests for EMODnet EUSeaMap habitat data loading functionality.

**Files:**
- `test_habitat_functions.R` - Unit tests for habitat loading functions (~30s)
- `test_habitat_loading.R` - Integration tests across all regions/BBTs (~3 min)
- `run_tests.R` - Test runner for all habitat tests

**Quick Start:**
```bash
# Run all habitat tests
Rscript tests/run_tests.R

# Run unit tests only
Rscript tests/test_habitat_functions.R

# Run integration tests only
Rscript tests/test_habitat_loading.R
```

**Coverage:**
- ✅ All 5 European regions (Baltic, North Sea, Mediterranean, Atlantic, Arctic)
- ✅ 5+ BBT-specific areas
- ✅ Custom bbox sizes
- ✅ Invalid geometry handling
- ✅ Performance benchmarks
- ✅ Edge cases

See [test_habitat_loading.R](test_habitat_loading.R) and [test_habitat_functions.R](test_habitat_functions.R) for details.

---

## Directory Structure

### `testthat/`
The maintained suite. CI runs it offline (`testthat (offline)`); the nightly workflow adds the live API
tests (`RUN_LIVE_TESTS=true`) and the Rpath files (`test-rpath-*.R`, which need Rpath installed).

### `utils/`
Hand-run diagnostic scripts for exploring EwE and Rpath data (not tests).

### `rpath_data/`
Data used by the Rpath diagnostics.

The old `unit/` and `validation/` scripts, and four of the five scripts in `run_ecopath_tests.R`, were
removed: they sourced `R/functions/rpath_integration.R` and `R/functions/ecopath_import.R`, files that
are not in the repository's history, so none of them could run. Their ground is covered by
`testthat/test-rpath-*.R` and `testthat/test-import-attributes.R`.

## Running Tests

```r
testthat::test_dir("tests/testthat")                         # maintained suite
testthat::test_file("tests/testthat/test-rpath-ecosim.R")   # one file
source("tests/run_ecopath_tests.R")                          # legacy EwE import script
```

## Future Improvements

- [ ] Migrate to `testthat` framework for proper unit testing
- [ ] Add CI/CD integration
- [ ] Create test coverage reports
- [ ] Consolidate overlapping tests
- [ ] Add integration tests
