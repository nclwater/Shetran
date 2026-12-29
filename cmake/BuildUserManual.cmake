# Build the PDFs of the manuals. Used by build.sh, build.bat and the user_manual target.
#   cmake -P cmake/BuildUserManual.cmake
# Runs git at build time, so the commit on the title page is always the current one.
# MANUALS (default: user;setup;theory;developer) can be overridden with -D before -P.

cmake_minimum_required(VERSION 3.20)
if(NOT REPO_ROOT)
    get_filename_component(REPO_ROOT "${CMAKE_CURRENT_LIST_DIR}/.." ABSOLUTE)
endif()
set(_all user setup theory developer)
if(NOT MANUALS)
    set(MANUALS ${_all})
endif()
set(_pdf_user shetran_user_guide)
set(_pdf_setup shetran_setup_guide)
set(_pdf_theory shetran_theory_manual)
set(_pdf_developer shetran_developer_guide)
set(_output_dir "${REPO_ROOT}/build/manual")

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

set(_options --ignore-system-fonts --root "${REPO_ROOT}")
file(MAKE_DIRECTORY "${_output_dir}")

# First pass: the labels of all manuals, so that references between them can be checked
# and show the right section numbers (docs/manual_common/links.typ).
set(_links "")
foreach(_manual IN LISTS _all)
    execute_process(
        COMMAND "${TYPST_EXECUTABLE}" eval ${_options} "query(<manual-targets>).first().value"
            --in "${REPO_ROOT}/docs/manual_${_manual}/main.typ"
        OUTPUT_VARIABLE _targets RESULT_VARIABLE _result)
    if(NOT _result EQUAL 0)
        message(FATAL_ERROR "Reading the labels of the ${_manual} manual failed.")
    endif()
    string(APPEND _links "${_separator}\"${_manual}\": ${_targets}")
    set(_separator ",\n")
endforeach()
file(WRITE "${_output_dir}/links.json" "{\n${_links}}\n")

# Second pass: the PDFs.
foreach(_manual IN LISTS MANUALS)
    set(_pdf "${_output_dir}/${_pdf_${_manual}}.pdf")
    execute_process(
        COMMAND "${TYPST_EXECUTABLE}" compile ${_options} ${_inputs} --input links=/build/manual/links.json
            "${REPO_ROOT}/docs/manual_${_manual}/main.typ" "${_pdf}"
        RESULT_VARIABLE _result)
    if(NOT _result EQUAL 0)
        message(FATAL_ERROR "Building the ${_manual} manual failed.")
    endif()
    message(STATUS "Manual: ${_pdf}")
endforeach()
