if(NOT DEFINED FPC_EXECUTABLE
    OR NOT DEFINED PASCAL_SOURCE
    OR NOT DEFINED PASCALSCRIPT_EXECUTABLE
    OR NOT DEFINED OUTPUT_DIR
    OR NOT DEFINED FPC_OUTPUT_FILE
    OR NOT DEFINED PASCALSCRIPT_OUTPUT_FILE
    OR NOT DEFINED FPC_PROGRAM)
    message(FATAL_ERROR "Missing required arguments for Pascal output comparison")
endif()

if(NOT DEFINED PS_BITNESS)
    set(PS_BITNESS 32)
endif()

file(MAKE_DIRECTORY "${OUTPUT_DIR}")

set(PROGRAM_RUN_PREFIX)
if(CMAKE_HOST_UNIX)
    set(PROGRAM_RUN_PREFIX /bin/sh -c "ulimit -f 1024 && exec \"$@\"" sh)
endif()

execute_process(
    COMMAND
        "${FPC_EXECUTABLE}"
        -MObjFPC
        "-FaFreePascalCompatibility${PS_BITNESS}"
        "-FE${OUTPUT_DIR}"
        "-FU${OUTPUT_DIR}"
        "${PASCAL_SOURCE}"
    RESULT_VARIABLE COMPILE_RESULT
    OUTPUT_VARIABLE COMPILE_OUTPUT
    ERROR_VARIABLE COMPILE_ERROR
)
if(NOT COMPILE_RESULT STREQUAL "0")
    message(FATAL_ERROR
        "FPC compilation failed for ${PASCAL_SOURCE}\n${COMPILE_OUTPUT}${COMPILE_ERROR}")
endif()

execute_process(
    COMMAND ${PROGRAM_RUN_PREFIX} "${FPC_PROGRAM}"
    RESULT_VARIABLE FPC_RESULT
    OUTPUT_FILE "${FPC_OUTPUT_FILE}"
    ERROR_VARIABLE FPC_ERROR
    TIMEOUT 10
)
if(NOT FPC_RESULT STREQUAL "0")
    message(FATAL_ERROR
        "FPC program failed for ${PASCAL_SOURCE} (result: ${FPC_RESULT})\n${FPC_ERROR}")
endif()

execute_process(
    COMMAND ${PROGRAM_RUN_PREFIX} "${PASCALSCRIPT_EXECUTABLE}" "${PASCAL_SOURCE}"
    RESULT_VARIABLE PASCALSCRIPT_RESULT
    OUTPUT_FILE "${PASCALSCRIPT_OUTPUT_FILE}"
    ERROR_VARIABLE PASCALSCRIPT_ERROR
    TIMEOUT 10
)
if(NOT PASCALSCRIPT_RESULT STREQUAL "0")
    message(FATAL_ERROR
        "PascalScript failed for ${PASCAL_SOURCE} (result: ${PASCALSCRIPT_RESULT})\n${PASCALSCRIPT_ERROR}")
endif()

# Non deterministic examples (random, timing) are only checked to compile and run with both
if(DEFINED COMPARE_OUTPUT AND NOT COMPARE_OUTPUT)
    message(STATUS "Output comparison skipped for ${PASCAL_SOURCE} (non deterministic output)")
    return()
endif()

execute_process(
    COMMAND "${CMAKE_COMMAND}" -E compare_files
        "${FPC_OUTPUT_FILE}" "${PASCALSCRIPT_OUTPUT_FILE}"
    RESULT_VARIABLE COMPARE_RESULT
)
if(NOT COMPARE_RESULT STREQUAL "0")
    message(FATAL_ERROR
        "Pascal output differs for ${PASCAL_SOURCE}; FPC stdout: ${FPC_OUTPUT_FILE}; "
        "PascalScript stdout: ${PASCALSCRIPT_OUTPUT_FILE}")
endif()
