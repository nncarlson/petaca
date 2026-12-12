# Tests for the json module and its integration with fYAJL.
foreach(n RANGE 1 9)
  add_executable(json-ex${n} json-ex${n}.F90)
  target_link_libraries(json-ex${n} petaca)
  add_test(json-ex${n} json-ex${n})
endforeach()
