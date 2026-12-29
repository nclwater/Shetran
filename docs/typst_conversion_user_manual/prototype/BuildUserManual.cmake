# Build the user manual PDF. Used by build.sh, build.bat and the user_manual target.
#   cmake -P cmake/BuildUserManual.cmake
# Runs git at build time, so the commit on the title page is always the current one.
# MANUAL_MAIN and MANUAL_OUTPUT can be overridden with -D before -P.

cmake_minimum_required(VERSION 3.20)
if(NOT REPO_ROOT)
    get_filename_component(REPO_ROOT "${CMAKE_CURRENT_LIST_DIR}/.." ABSOLUTE)
endif()
if(NOT MANUAL_MAIN)
    set(MANUAL_MAIN "${REPO_ROOT}/docs/user_manual/main.typ")
endif()
if(NOT MANUAL_OUTPUT)
    set(MANUAL_OUTPUT "${REPO_ROOT}/build/manual/shetran_user_guide.pdf")
endif()

find_program(TYPST_EXECUTABLE NAMES typst)
if(NOT TYPST_EXECUTABLE)
    message(FATAL_ERROR "typst was not found in PATH. Install it from https://github.com/typst/typst/releases")
endif()

# Short commit id, with "-dirty" if tracked files have uncommitted changes.
# Left out if this is not a git checkout (e.g. a source zip) or git is missing.
set(_inputs)
find_program(GIT_EXECUTABLE NAMES git)
if(GIT_EXECUTABLE AND EXISTS "${REPO_ROOT}/.git")
    execute_process(COMMAND "${GIT_EXECUTABLE}" describe --always --dirty --exclude=*
        WORKING_DIRECTORY "${REPO_ROOT}" OUTPUT_VARIABLE _commit
        OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET)
    execute_process(COMMAND "${GIT_EXECUTABLE}" show -s --format=%cs HEAD
        WORKING_DIRECTORY "${REPO_ROOT}" OUTPUT_VARIABLE _date
        OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET)
    if(_commit)
        list(APPEND _inputs --input "commit=${_commit}")
    endif()
    if(_date)
        list(APPEND _inputs --input "date=${_date}")
    endif()
endif()

get_filename_component(_output_dir "${MANUAL_OUTPUT}" DIRECTORY)
file(MAKE_DIRECTORY "${_output_dir}")
execute_process(
    COMMAND "${TYPST_EXECUTABLE}" compile --ignore-system-fonts --root "${REPO_ROOT}"
        ${_inputs} "${MANUAL_MAIN}" "${MANUAL_OUTPUT}"
    RESULT_VARIABLE _result)
if(NOT _result EQUAL 0)
    message(FATAL_ERROR "Building the user manual failed.")
endif()
message(STATUS "User manual: ${MANUAL_OUTPUT}")
