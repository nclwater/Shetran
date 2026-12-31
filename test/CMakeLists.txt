# Shared assertion support: a core owning the counters and pass/fail decision,
# one module per asserted type, and a facade the test programs use. Every test
# target compiles these; they are small and carry no state between targets.
set(SHETRAN_TEST_SUPPORT_SOURCES
    "${CMAKE_CURRENT_SOURCE_DIR}/support/test_support_core.f90"
    "${CMAKE_CURRENT_SOURCE_DIR}/support/test_support_integer.f90"
    "${CMAKE_CURRENT_SOURCE_DIR}/support/test_support_character.f90"
    "${CMAKE_CURRENT_SOURCE_DIR}/support/test_support_real.f90"
    "${CMAKE_CURRENT_SOURCE_DIR}/support/shetran_test_support.f90"
)

set(VISUALISATION_TEST_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/modules")
set(VISUALISATION_TEST_DATA_DIR "${CMAKE_CURRENT_BINARY_DIR}/data")
set(VISUALISATION_TEST_SCRATCH_DIR "${CMAKE_CURRENT_BINARY_DIR}/scratch")

file(MAKE_DIRECTORY
    "${VISUALISATION_TEST_MODULE_DIR}"
    "${VISUALISATION_TEST_DATA_DIR}"
    "${VISUALISATION_TEST_SCRATCH_DIR}"
)

foreach(fixture
    records_basic.txt
    strip_input.txt
    strip_expected.txt
)
    configure_file(
        "${CMAKE_CURRENT_SOURCE_DIR}/visualisation_read/data/${fixture}"
        "${VISUALISATION_TEST_DATA_DIR}/${fixture}"
        COPYONLY
    )
endforeach()

# CMake writes this fixture without a trailing record terminator.
file(WRITE "${VISUALISATION_TEST_DATA_DIR}/records_no_final_newline.txt" "final")

# visualisation_read_parser gains a `USE mod_error` dependency (commit 0f00bfa),
# which drags in its `sglobal` -> `mod_parameters` chain and stdlib's
# `to_string`. Compile that chain here and link the stdlib strings target the
# same way the main executable does.
add_executable(visualisation_read_tests
    "${CMAKE_SOURCE_DIR}/src/core/mod_parameters.f90"
    "${CMAKE_SOURCE_DIR}/src/core/sglobal.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_error.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_state_store.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_time_control.f90"
    "${CMAKE_SOURCE_DIR}/src/visualisation/visualisation_read_parser.f90"
    "${CMAKE_SOURCE_DIR}/src/visualisation/visualisation_read.f90"
    ${SHETRAN_TEST_SUPPORT_SOURCES}
    "${CMAKE_CURRENT_SOURCE_DIR}/visualisation_read/test_visualisation_read.f90"
)

target_link_libraries(visualisation_read_tests PRIVATE
    fortran_stdlib::fortran_stdlib_strings
)

set_target_properties(visualisation_read_tests PROPERTIES
    Fortran_MODULE_DIRECTORY "${VISUALISATION_TEST_MODULE_DIR}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
)

target_include_directories(visualisation_read_tests PRIVATE
    "${VISUALISATION_TEST_MODULE_DIR}"
)

apply_shetran_fortran_options(visualisation_read_tests)

add_test(
    NAME visualisation_read.unit
    COMMAND $<TARGET_FILE:visualisation_read_tests> unit "${VISUALISATION_TEST_DATA_DIR}"
)
set_tests_properties(visualisation_read.unit PROPERTIES
    WORKING_DIRECTORY "${VISUALISATION_TEST_SCRATCH_DIR}"
    LABELS "visualisation;unit"
)

# The OC row-width derivation is deliberately dependency-free, so this target
# compiles only that module and the shared assertion support.
set(OC_ROW_WIDTH_TEST_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/modules_oc_row_width")
file(MAKE_DIRECTORY "${OC_ROW_WIDTH_TEST_MODULE_DIR}")

add_executable(oc_row_width_tests
    "${CMAKE_SOURCE_DIR}/src/overland_channel/oc_row_width.f90"
    ${SHETRAN_TEST_SUPPORT_SOURCES}
    "${CMAKE_CURRENT_SOURCE_DIR}/oc_row_width/test_oc_row_width.f90"
)

set_target_properties(oc_row_width_tests PROPERTIES
    Fortran_MODULE_DIRECTORY "${OC_ROW_WIDTH_TEST_MODULE_DIR}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
)

target_include_directories(oc_row_width_tests PRIVATE
    "${OC_ROW_WIDTH_TEST_MODULE_DIR}"
)

apply_shetran_fortran_options(oc_row_width_tests)

add_test(
    NAME oc_row_width.unit
    COMMAND $<TARGET_FILE:oc_row_width_tests>
)
set_tests_properties(oc_row_width.unit PROPERTIES
    WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
    LABELS "oc;unit"
)

# The readers of boundary series and the interpolation in time tables live in
# utilsmod, which needs the state modules AL_C and AL_G for its other routines.
set(INPUT_SERIES_TEST_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/modules_input_series")
file(MAKE_DIRECTORY "${INPUT_SERIES_TEST_MODULE_DIR}")

add_executable(input_series_tests
    "${CMAKE_SOURCE_DIR}/src/core/mod_parameters.f90"
    "${CMAKE_SOURCE_DIR}/src/core/sglobal.f90"
    "${CMAKE_SOURCE_DIR}/src/util/tolerance_testing.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_error.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_state_store.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_time_control.f90"
    "${CMAKE_SOURCE_DIR}/src/core/state/AL_G.F90"
    "${CMAKE_SOURCE_DIR}/src/core/state/AL_C.F90"
    "${CMAKE_SOURCE_DIR}/src/util/utilsmod.f90"
    ${SHETRAN_TEST_SUPPORT_SOURCES}
    "${CMAKE_CURRENT_SOURCE_DIR}/input_series/test_input_series.f90"
)

target_link_libraries(input_series_tests PRIVATE
    fortran_stdlib::fortran_stdlib_strings
)

set_target_properties(input_series_tests PROPERTIES
    Fortran_MODULE_DIRECTORY "${INPUT_SERIES_TEST_MODULE_DIR}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
)

target_include_directories(input_series_tests PRIVATE
    "${INPUT_SERIES_TEST_MODULE_DIR}"
)

apply_shetran_fortran_options(input_series_tests)

add_test(
    NAME input_series.unit
    COMMAND $<TARGET_FILE:input_series_tests>
)
set_tests_properties(input_series.unit PROPERTIES
    WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
    LABELS "input;unit"
)

# mod_time_control keeps its state, so each case is a test of its own.
set(TIME_CONTROL_TEST_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/modules_time_control")
file(MAKE_DIRECTORY "${TIME_CONTROL_TEST_MODULE_DIR}")

add_executable(time_control_tests
    "${CMAKE_SOURCE_DIR}/src/core/mod_parameters.f90"
    "${CMAKE_SOURCE_DIR}/src/core/sglobal.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_error.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_state_store.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_time_control.f90"
    ${SHETRAN_TEST_SUPPORT_SOURCES}
    "${CMAKE_CURRENT_SOURCE_DIR}/time_control/test_time_control.f90"
)

target_link_libraries(time_control_tests PRIVATE
    fortran_stdlib::fortran_stdlib_strings
)

set_target_properties(time_control_tests PROPERTIES
    Fortran_MODULE_DIRECTORY "${TIME_CONTROL_TEST_MODULE_DIR}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
)

target_include_directories(time_control_tests PRIVATE
    "${TIME_CONTROL_TEST_MODULE_DIR}"
)

apply_shetran_fortran_options(time_control_tests)

foreach(case growth soft_start melt shorten blocks dates repeats doubling undo hotstart restart clock
             late_limit commit_twice invalid_step no_solution warnings
             tmax_zero tmax_large pmax_zero palfa_negative window
             step_limit reduced_tmax multiples late_tmax)
    add_test(
        NAME time_control.${case}
        COMMAND $<TARGET_FILE:time_control_tests> ${case}
    )
    set_tests_properties(time_control.${case} PROPERTIES
        WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
        LABELS "time_control;unit"
    )
endforeach()

# these cases must stop the program with the given error
set_tests_properties(time_control.late_limit time_control.commit_twice time_control.late_tmax PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1071"
)
set_tests_properties(time_control.no_solution PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1073")
set_tests_properties(time_control.invalid_step PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1025"
)
set_tests_properties(time_control.tmax_zero time_control.tmax_large time_control.pmax_zero
    time_control.palfa_negative time_control.window PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1070"
)

set(STATE_STORE_TEST_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/modules_state_store")
file(MAKE_DIRECTORY "${STATE_STORE_TEST_MODULE_DIR}")

add_executable(state_store_tests
    "${CMAKE_SOURCE_DIR}/src/core/mod_parameters.f90"
    "${CMAKE_SOURCE_DIR}/src/core/sglobal.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_error.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_state_store.f90"
    ${SHETRAN_TEST_SUPPORT_SOURCES}
    "${CMAKE_CURRENT_SOURCE_DIR}/state_store/test_state_store.f90"
)

target_link_libraries(state_store_tests PRIVATE
    fortran_stdlib::fortran_stdlib_strings
)

set_target_properties(state_store_tests PROPERTIES
    Fortran_MODULE_DIRECTORY "${STATE_STORE_TEST_MODULE_DIR}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
)

target_include_directories(state_store_tests PRIVATE
    "${STATE_STORE_TEST_MODULE_DIR}"
)

apply_shetran_fortran_options(state_store_tests)

foreach(case all wrong_shape wrong_type damaged list_longer list_shorter)
    add_test(
        NAME state_store.${case}
        COMMAND $<TARGET_FILE:state_store_tests> ${case}
    )
    set_tests_properties(state_store.${case} PROPERTIES
        WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
        LABELS "state_store;unit"
    )
endforeach()

# these cases must stop the program with the given error
set_tests_properties(state_store.wrong_shape state_store.wrong_type state_store.damaged PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1080"
)

set_tests_properties(state_store.list_longer state_store.list_shorter PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1071"
)

set(MESSAGES_TEST_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/modules_messages")
file(MAKE_DIRECTORY "${MESSAGES_TEST_MODULE_DIR}")

add_executable(messages_tests
    "${CMAKE_SOURCE_DIR}/src/core/mod_parameters.f90"
    "${CMAKE_SOURCE_DIR}/src/core/sglobal.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_error.f90"
    ${SHETRAN_TEST_SUPPORT_SOURCES}
    "${CMAKE_CURRENT_SOURCE_DIR}/messages/test_messages.f90"
)

target_link_libraries(messages_tests PRIVATE
    fortran_stdlib::fortran_stdlib_strings
)

set_target_properties(messages_tests PROPERTIES
    Fortran_MODULE_DIRECTORY "${MESSAGES_TEST_MODULE_DIR}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
)

target_include_directories(messages_tests PRIVATE
    "${MESSAGES_TEST_MODULE_DIR}"
)

apply_shetran_fortran_options(messages_tests)

foreach(case all counters fatal)
    add_test(
        NAME messages.${case}
        COMMAND $<TARGET_FILE:messages_tests> ${case}
    )
    set_tests_properties(messages.${case} PROPERTIES
        WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
        LABELS "messages;unit"
    )
endforeach()

# these cases must stop the program with the given count of messages
set_tests_properties(messages.counters PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1024 is +2"
)
set_tests_properties(messages.fatal PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1030 is +1"
)

set(TIME_SERIES_TEST_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/modules_time_series")
file(MAKE_DIRECTORY "${TIME_SERIES_TEST_MODULE_DIR}")

add_executable(time_series_tests
    "${CMAKE_SOURCE_DIR}/src/core/mod_parameters.f90"
    "${CMAKE_SOURCE_DIR}/src/core/sglobal.f90"
    "${CMAKE_SOURCE_DIR}/src/util/tolerance_testing.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_error.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_state_store.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_time_control.f90"
    "${CMAKE_SOURCE_DIR}/src/core/state/AL_G.F90"
    "${CMAKE_SOURCE_DIR}/src/core/state/AL_C.F90"
    "${CMAKE_SOURCE_DIR}/src/util/utilsmod.f90"
    "${CMAKE_SOURCE_DIR}/src/util/mod_time_series.f90"
    ${SHETRAN_TEST_SUPPORT_SOURCES}
    "${CMAKE_CURRENT_SOURCE_DIR}/time_series/test_time_series.f90"
)

target_link_libraries(time_series_tests PRIVATE
    fortran_stdlib::fortran_stdlib_strings
    fortran_stdlib::fortran_stdlib_system
)

set_target_properties(time_series_tests PROPERTIES
    Fortran_MODULE_DIRECTORY "${TIME_SERIES_TEST_MODULE_DIR}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
)

target_include_directories(time_series_tests PRIVATE
    "${TIME_SERIES_TEST_MODULE_DIR}"
)

apply_shetran_fortran_options(time_series_tests)

foreach(case all too_short missing_value unreadable dated_late dated_before_run dated_few_values
             dated_not_increasing dated_end_of_interval dated_blank_line
             dated_long_name flux_missing_value flux_too_short head_too_short)
    add_test(
        NAME time_series.${case}
        COMMAND $<TARGET_FILE:time_series_tests> ${case}
    )
    set_tests_properties(time_series.${case} PROPERTIES
        WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
        LABELS "time_series;unit"
    )
endforeach()

# these cases must stop the program with the given error
set_tests_properties(time_series.too_short time_series.missing_value time_series.dated_before_run
                     time_series.flux_missing_value PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1075"
)
set_tests_properties(time_series.unreadable time_series.dated_few_values time_series.dated_blank_line PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 0024"
)
set_tests_properties(time_series.flux_too_short time_series.head_too_short PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1045"
)
set_tests_properties(time_series.dated_late time_series.dated_not_increasing time_series.dated_end_of_interval
                     time_series.dated_long_name PROPERTIES
    PASS_REGULAR_EXPRESSION "error number 1079"
)

file(GLOB VISUALISATION_PLAN_SOURCES
    LIST_DIRECTORIES FALSE
    "${CMAKE_SOURCE_DIR}/examples/*/model/*visualisation_plan*.txt"
)
list(SORT VISUALISATION_PLAN_SOURCES)

set(VISUALISATION_PLAN_FIXTURES)
foreach(plan IN LISTS VISUALISATION_PLAN_SOURCES)
    file(RELATIVE_PATH relative_plan "${CMAKE_SOURCE_DIR}" "${plan}")
    if(relative_plan MATCHES "^examples/_")
        continue()
    endif()

    string(REGEX MATCH "^examples/([^/]+)/model/(.+)$" matched_plan "${relative_plan}")
    if(NOT matched_plan)
        message(FATAL_ERROR "Unexpected visualisation plan path: ${relative_plan}")
    endif()

    set(example_name "${CMAKE_MATCH_1}")
    set(plan_name "${CMAKE_MATCH_2}")
    set(fixture_directory
        "${CMAKE_CURRENT_BINARY_DIR}/fixtures/visualisation_plans/${example_name}/model")
    set(fixture_path "${fixture_directory}/${plan_name}")
    file(MAKE_DIRECTORY "${fixture_directory}")
    configure_file("${plan}" "${fixture_path}" COPYONLY)
    list(APPEND VISUALISATION_PLAN_FIXTURES "${fixture_path}")
endforeach()

list(LENGTH VISUALISATION_PLAN_FIXTURES VISUALISATION_PLAN_COUNT)
if(VISUALISATION_PLAN_COUNT EQUAL 0)
    message(FATAL_ERROR "No non-underscore example visualisation plans were found")
endif()
message(STATUS "Visualisation parser corpus: ${VISUALISATION_PLAN_COUNT} plans")

add_test(
    NAME visualisation_read.examples
    COMMAND $<TARGET_FILE:visualisation_read_tests> examples ${VISUALISATION_PLAN_FIXTURES}
)
set_tests_properties(visualisation_read.examples PROPERTIES
    WORKING_DIRECTORY "${VISUALISATION_TEST_SCRATCH_DIR}"
    LABELS "visualisation;examples"
)

# Adds a test program that needs only a few modules of SHETRAN:
#
#   add_module_test(<name> <label> SOURCES <files in src/> ... [LIBRARIES <targets> ...] [ARGS <arguments> ...]
#                   [CASES <names> ...])
#
# The program is `test/<name>/test_<name>.f90`, the target `<name>_tests`, the test `<name>.unit`. With CASES, there is one
# test `<name>.<case>` for each case instead, with the case as argument. The sources are compiled in the given order after
# mod_parameters.
function(add_module_test name label)
    cmake_parse_arguments(MODULE_TEST "" "" "SOURCES;LIBRARIES;ARGS;CASES" ${ARGN})
    set(module_dir "${CMAKE_CURRENT_BINARY_DIR}/modules_${name}")
    file(MAKE_DIRECTORY "${module_dir}")
    list(TRANSFORM MODULE_TEST_SOURCES PREPEND "${CMAKE_SOURCE_DIR}/src/")

    add_executable(${name}_tests
        "${CMAKE_SOURCE_DIR}/src/core/mod_parameters.f90"
        ${MODULE_TEST_SOURCES}
        ${SHETRAN_TEST_SUPPORT_SOURCES}
        "${CMAKE_CURRENT_SOURCE_DIR}/${name}/test_${name}.f90"
    )
    set_target_properties(${name}_tests PROPERTIES
        Fortran_MODULE_DIRECTORY "${module_dir}"
        RUNTIME_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/bin"
    )
    target_include_directories(${name}_tests PRIVATE "${module_dir}")
    target_link_libraries(${name}_tests PRIVATE ${MODULE_TEST_LIBRARIES})
    apply_shetran_fortran_options(${name}_tests)

    if(MODULE_TEST_CASES)
        foreach(case IN LISTS MODULE_TEST_CASES)
            add_test(NAME ${name}.${case} COMMAND $<TARGET_FILE:${name}_tests> ${case})
            list(APPEND tests ${name}.${case})
        endforeach()
    else()
        add_test(NAME ${name}.unit COMMAND $<TARGET_FILE:${name}_tests> ${MODULE_TEST_ARGS})
        set(tests ${name}.unit)
    endif()
    set_tests_properties(${tests} PROPERTIES
        WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
        LABELS "${label};unit"
    )
endfunction()

add_module_test(lake_levels oc
    SOURCES
        core/sglobal.f90
        util/tolerance_testing.f90
        util/mod_error.f90
        util/mod_state_store.f90
        util/mod_time_control.f90
        core/state/AL_D.f90
        overland_channel/OCmod2.f90
    LIBRARIES fortran_stdlib::fortran_stdlib_strings
)

add_module_test(strict_number input SOURCES util/mod_strict_number.f90)

add_module_test(table2d input
    SOURCES util/mod_strict_number.f90 util/mod_table2d.f90
    LIBRARIES fortran_stdlib::fortran_stdlib_strings
    ARGS "${CMAKE_CURRENT_SOURCE_DIR}/zq_input/data/zq_tables"
)

add_module_test(field_rules input SOURCES util/mod_field_rules.f90)

add_module_test(yaml input
    SOURCES util/mod_strict_number.f90 util/mod_yaml.f90
    LIBRARIES fortran_stdlib::fortran_stdlib_strings
    ARGS "${CMAKE_CURRENT_SOURCE_DIR}/yaml/data" "${CMAKE_CURRENT_SOURCE_DIR}/zq_input/data/zq_sample.yaml"
)

add_module_test(zq_gate oc
    SOURCES
        core/sglobal.f90
        util/mod_error.f90
        util/mod_state_store.f90
        util/mod_strict_number.f90
        util/mod_table2d.f90
        overland_channel/zq/mod_zq_gate.f90
    LIBRARIES fortran_stdlib::fortran_stdlib_strings
)

add_module_test(zq_connection oc
    SOURCES
        core/sglobal.f90
        util/mod_error.f90
        util/mod_state_store.f90
        util/mod_strict_number.f90
        util/mod_table2d.f90
        overland_channel/zq/mod_zq_gate.f90
        overland_channel/zq/mod_zq_connection.f90
    LIBRARIES fortran_stdlib::fortran_stdlib_strings
)

add_module_test(zq_input oc
    SOURCES
        core/sglobal.f90
        util/mod_error.f90
        util/mod_state_store.f90
        util/mod_strict_number.f90
        util/mod_table2d.f90
        util/mod_field_rules.f90
        util/mod_yaml.f90
        overland_channel/zq/mod_zq_gate.f90
        overland_channel/zq/mod_zq_connection.f90
        overland_channel/zq/mod_zq_input.f90
    LIBRARIES fortran_stdlib::fortran_stdlib_strings
    ARGS "${CMAKE_CURRENT_SOURCE_DIR}/zq_input/data"
)

add_module_test(zq_watch oc
    SOURCES
        overland_channel/zq/mod_zq_watch.f90
)

# mod_zq_network and mod_time_control keep their state, so each case is a test of its own.
add_module_test(zq_network oc
    SOURCES
        core/sglobal.f90
        util/tolerance_testing.f90
        util/mod_error.f90
        util/mod_state_store.f90
        util/mod_time_control.f90
        core/state/AL_G.F90
        core/state/AL_C.F90
        core/state/AL_D.f90
        util/utilsmod.f90
        util/mod_strict_number.f90
        util/mod_table2d.f90
        util/mod_field_rules.f90
        util/mod_yaml.f90
        overland_channel/OCmod2.f90
        overland_channel/zq/mod_zq_gate.f90
        overland_channel/zq/mod_zq_connection.f90
        overland_channel/zq/mod_zq_input.f90
        overland_channel/zq/mod_zq_watch.f90
        overland_channel/zq/mod_zq_network.f90
    LIBRARIES fortran_stdlib::fortran_stdlib_strings
    CASES flows checks tmax errors_model errors_times other_hotstart messages
)

# these cases must stop the program with the given error
set_tests_properties(zq_network.errors_model PROPERTIES PASS_REGULAR_EXPRESSION "error number 1083")
set_tests_properties(zq_network.errors_times PROPERTIES PASS_REGULAR_EXPRESSION "error number 1085")
set_tests_properties(zq_network.other_hotstart PROPERTIES PASS_REGULAR_EXPRESSION "error number 1080")

# `messages` reads the log files of these two
set_tests_properties(zq_network.errors_model zq_network.errors_times PROPERTIES FIXTURES_SETUP zq_network_logs)
set_tests_properties(zq_network.messages PROPERTIES FIXTURES_REQUIRED zq_network_logs)

# A complete run of an example: no water flows back through a closed outlet.
add_test(
    NAME zq_flap.model
    COMMAND "${CMAKE_COMMAND}"
        "-DSHETRAN=$<TARGET_FILE:SHETRAN>"
        "-DMODEL=${CMAKE_SOURCE_DIR}/examples/zq-flap/model"
        "-DRUN=${CMAKE_CURRENT_BINARY_DIR}/zq_flap"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/zq_flap/check_zq_flap.cmake"
)
set_tests_properties(zq_flap.model PROPERTIES LABELS "oc;model" TIMEOUT 600)

# All test programs, built by `build.sh --test` and `build.bat --test`. A new
# test program must be added here.
add_custom_target(shetran_tests)
add_dependencies(shetran_tests
    SHETRAN
    visualisation_read_tests
    oc_row_width_tests
    input_series_tests
    time_control_tests
    state_store_tests
    messages_tests
    time_series_tests
    lake_levels_tests
    strict_number_tests
    table2d_tests
    field_rules_tests
    yaml_tests
    zq_gate_tests
    zq_connection_tests
    zq_input_tests
    zq_watch_tests
    zq_network_tests
)
