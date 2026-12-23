# ledger_version_string(<out>)
#
# Sets <out> to the version that "ledger --version" prints:
#
#   release      3.4.1-20251025
#   development  3.4.1-dev, or 3.4.1-dev-81c26c7b when the build passes
#                -DLedger_VERSION_REVISION=81c26c7b
#
# Everything but the revision comes from doc/LedgerVersion.cmake, so a source
# archive without .git still says which kind of build it is.  The revision is
# never read from .git: it would go stale until the next configure.
function(ledger_version_string _out)
  set(_version "${Ledger_VERSION_MAJOR}.${Ledger_VERSION_MINOR}.${Ledger_VERSION_PATCH}")
  string(APPEND _version "${Ledger_VERSION_PRERELEASE}")
  if(Ledger_VERSION_PRERELEASE STREQUAL "-dev")
    # The date is that of the last release, so it would mislead here.
    set(_suffix "${Ledger_VERSION_REVISION}")
  else()
    set(_suffix "${Ledger_VERSION_DATE}")
  endif()
  if(NOT _suffix STREQUAL "")
    string(APPEND _version "-${_suffix}")
  endif()
  set(${_out} "${_version}" PARENT_SCOPE)
endfunction()
