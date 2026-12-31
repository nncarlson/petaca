function(petaca_add_example target source)
  add_executable(${target} ${source})
  target_link_libraries(${target} PRIVATE Petaca::petaca)
  petaca_compile_settings(${target})
endfunction()

# The collection example also tests the public target's transitive dependencies.
petaca_add_example(petaca_collection collection.F90)
if(PETACA_BUILD_TESTING)
  add_test(NAME petaca_collection COMMAND petaca_collection)
endif()

if(PETACA_BUILD_EXAMPLES)
  petaca_add_example(map_any_example map_any_example.F90)
  petaca_add_example(timer_tree_example timer_tree_example.F90)
endif()
