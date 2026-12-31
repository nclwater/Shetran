# Runs the example zq-flap, and checks that no step lets water back through the flap (connection 1), and that the volume is kept
# when the flap closes.
#
#   cmake -DSHETRAN=<executable> -DMODEL=<folder with the input files> -DRUN=<folder for the run> -P check_zq_flap.cmake

file(REMOVE_RECURSE "${RUN}")
file(COPY "${MODEL}/" DESTINATION "${RUN}")

# writes the discharge of every step to zq_test.csv
set(ENV{SHETRAN_TEST_ZQ} 1)
execute_process(
    COMMAND "${SHETRAN}" -f rundata_cockeratscalehill-500m.txt
    WORKING_DIRECTORY "${RUN}"
    RESULT_VARIABLE exit_code
    OUTPUT_FILE "${RUN}/shetran_stdout.log"
    ERROR_FILE "${RUN}/shetran_stderr.log"
)
if(NOT exit_code EQUAL 0)
    message(FATAL_ERROR "SHETRAN stopped with ${exit_code}, see ${RUN}")
endif()

# connection,time_h,step_h,level_source,level_target,discharge,table_discharge,state
set(start "^1,[^,]*,[^,]*,[^,]*,[^,]*, *")
file(STRINGS "${RUN}/zq_test.csv" steps_forward REGEX "${start}[0-9.]*[1-9][0-9.]*E")
file(STRINGS "${RUN}/zq_test.csv" steps_back REGEX "${start}-[0-9.]*[1-9][0-9.]*E")
file(STRINGS "${RUN}/zq_test.csv" steps_closed REGEX "${start}-?0\\.0*E")
list(LENGTH steps_forward n_forward)
list(LENGTH steps_back n_back)
list(LENGTH steps_closed n_closed)
message(STATUS "Steps with flow out of the lake: ${n_forward}, back into it: ${n_back}, without flow: ${n_closed}")

if(n_back GREATER 0)
    list(GET steps_back 0 first)
    message(FATAL_ERROR "Water flows back through the closed flap, first in: ${first}")
endif()
if(n_forward LESS 1000 OR n_closed LESS 500)
    message(FATAL_ERROR "The flap has to open and to close in this model, otherwise the test shows nothing")
endif()

# The flap closes in the step to 16.1 h. The gate in the river is closed, too, so link 9 has inflow only and must rise.
# It falls if the flow is set to 0 without solving the step again: the volume is then missing.
foreach(time 16.0 16.1)
    file(STRINGS "${RUN}/zq_test.csv" line REGEX "^1,${time}00000,")
    if(NOT line MATCHES "^1,[^,]*,[^,]*,[^,]*, *([0-9]+)\\.([0-9]+),")
        message(FATAL_ERROR "No step ends at ${time} h, see ${RUN}/zq_test.csv")
    endif()
    list(APPEND levels "${CMAKE_MATCH_1}${CMAKE_MATCH_2}")
endforeach()
list(GET levels 0 level_before)
list(GET levels 1 level_after)
message(STATUS "Level of link 9 before and after the flap closes [1E-8 m]: ${level_before}, ${level_after}")
if(NOT level_after GREATER level_before)
    message(FATAL_ERROR "Link 9 falls while it has inflow only: the step has lost water")
endif()
