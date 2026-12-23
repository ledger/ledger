# Check the version that "ledger --version" prints (#3377).
#
#   cmake -DSOURCE_DIR=<source> [-DLEDGER=<ledger> -DEXPECTED=<version>]
#         -P test/CheckVersionString.cmake

cmake_minimum_required(VERSION 3.16.2)
include("${SOURCE_DIR}/cmake/LedgerVersionString.cmake")

function(check_version name prerelease date revision expected)
  set(Ledger_VERSION_MAJOR 3)
  set(Ledger_VERSION_MINOR 4)
  set(Ledger_VERSION_PATCH 1)
  set(Ledger_VERSION_PRERELEASE "${prerelease}")
  set(Ledger_VERSION_DATE "${date}")
  set(Ledger_VERSION_REVISION "${revision}")
  ledger_version_string(actual)
  if(NOT actual STREQUAL expected)
    message(SEND_ERROR "${name}: version is ${actual}, expected ${expected}")
  endif()
endfunction()

# A release keeps its established format, whatever revision the build passes.
check_version("release" "" "20251025" "" "3.4.1-20251025")
check_version("release with revision" "" "20251025" "81c26c7b" "3.4.1-20251025")
check_version("release candidate" "-rc.1" "20251025" "81c26c7b" "3.4.1-rc.1-20251025")

# A development build names its revision when the build passes one.  A source
# archive has no .git to take one from and still says that it is not a release.
check_version("development" "-dev" "20251025" "81c26c7b" "3.4.1-dev-81c26c7b")
check_version("source archive" "-dev" "20251025" "" "3.4.1-dev")

# The built binary prints the string that this build computed.
if(DEFINED LEDGER)
  execute_process(COMMAND "${LEDGER}" --args-only --version
    OUTPUT_VARIABLE output RESULT_VARIABLE result)
  string(REGEX MATCH "^Ledger ([^ ,]+)" _ "${output}")
  if(NOT result EQUAL 0 OR NOT CMAKE_MATCH_1 STREQUAL EXPECTED)
    message(SEND_ERROR
      "ledger --version exited ${result}, expected version ${EXPECTED}:\n${output}")
  endif()
endif()
