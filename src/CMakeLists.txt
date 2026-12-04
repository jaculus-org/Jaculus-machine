cmake_minimum_required(VERSION 3.0)

set(JAC_MACHINE_SRC
    "jac/machine/machine.cpp"
    "jac/machine/context.cpp"
    "jac/machine/compiler/ast.cpp"
    "jac/machine/compiler/astHoist.cpp"
    "jac/machine/compiler/cfg2bc.cpp"
    "jac/machine/compiler/ast2cfg.cpp"
    "jac/machine/compiler/opBodies.cpp"
    "jac/machine/compiler/cfg.cpp"
    "jac/machine/compiler/cfgText.cpp"
    "jac/machine/compiler/cfgValidate.cpp"
)

set(JAC_CFG_OP_BODIES "")
file(GLOB body_paths CONFIGURE_DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/jac/machine/compiler/opBodies/*.jc")
foreach(body_path IN LISTS body_paths)
    get_filename_component(body_key "${body_path}" NAME_WE)
    set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${body_path}")
    file(READ "${body_path}" body)
    string(APPEND JAC_CFG_OP_BODIES "static constexpr std::string_view ${body_key} = R\"JAC_CFG(${body})JAC_CFG\";\n")
endforeach()
configure_file(jac/machine/compiler/opBodiesData.h.in opBodiesData.h @ONLY)


if(ESP_PLATFORM)
    idf_component_register(
        SRCS ${JAC_MACHINE_SRC}
        INCLUDE_DIRS .
    )
    target_include_directories(${COMPONENT_LIB} PRIVATE "${CMAKE_CURRENT_BINARY_DIR}")

    set(QUICKJS_ENABLE_BIGNUM_EXT ${CONFIG_QUICKJS_ENABLE_BIGNUM_EXT})

else()
    option(QUICKJS_ENABLE_BIGNUM_EXT "Enable QuickJS Bignum extensions" OFF)
    option(QUICKJS_DUMP_LEAKS "Dump memory leaks" OFF)

endif()


Include(FetchContent)
FetchContent_Declare(
    QuickJS
    URL               https://github.com/bellard/quickjs/archive/19abf1888db5884a5758036ff6e7fa2b340acedc.tar.gz
    PATCH_COMMAND     ${CMAKE_COMMAND} -E copy ${CMAKE_CURRENT_SOURCE_DIR}/quickjs.CMakeLists.txt <SOURCE_DIR>/CMakeLists.txt
    CMAKE_ARGS        -DESP_PLATFORM=${ESP_PLATFORM} -DQUICKJS_ENABLE_BIGNUM_EXT=${QUICKJS_ENABLE_BIGNUM_EXT} -DQUICKJS_DUMP_LEAKS=${QUICKJS_DUMP_LEAKS}
)
FetchContent_MakeAvailable(QuickJS)

if(ESP_PLATFORM)
    target_link_libraries(${COMPONENT_LIB} PUBLIC quickjs)
else()

    add_library(jac-machine STATIC ${JAC_MACHINE_SRC})
    target_include_directories(jac-machine PRIVATE "${CMAKE_CURRENT_BINARY_DIR}")
    target_include_directories(jac-machine PUBLIC .)
    set_target_properties(jac-machine PROPERTIES LINKER_LANGUAGE CXX)
    target_link_libraries(jac-machine PUBLIC quickjs)
    target_compile_options(jac-machine PUBLIC -Wall -Wextra -Wold-style-cast -Wshadow -Wimplicit-fallthrough -Wno-unused-parameter -Wno-cast-function-type -Wno-missing-field-initializers -Wno-old-style-cast)

endif()
