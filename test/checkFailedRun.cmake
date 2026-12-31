# Check that a run which has to give up reports it: the expected message AND a
# non-zero exit status. ctest cannot check both by itself, because
# PASS_REGULAR_EXPRESSION makes it ignore the exit status, and WILL_FAIL alone
# would also accept a deck that was rejected for some unrelated reason.
#
#   cmake -DCMD=<command, |-separated> -DEXPECT=<text> -P checkFailedRun.cmake

string(REPLACE "|" ";" CMD "${CMD}")
list(REMOVE_ITEM CMD "")   # left by an empty MPIEXEC_PREFLAGS
execute_process(COMMAND ${CMD}
  RESULT_VARIABLE status OUTPUT_VARIABLE out ERROR_VARIABLE out)

string(FIND "${out}" "${EXPECT}" found)
if(found EQUAL -1)
  message(FATAL_ERROR "Did not find '${EXPECT}' in the output:\n${out}")
endif()

if(status EQUAL 0)
  message(FATAL_ERROR "The run gave up but exited with status 0:\n${out}")
endif()

message(STATUS "Run gave up with exit status ${status}, as it should")
