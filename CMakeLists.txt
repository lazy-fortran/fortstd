cmake_minimum_required(VERSION 3.20)
project(fortstd VERSION 0.1.0 LANGUAGES C Fortran)

include(GNUInstallDirs)
include(CMakePackageConfigHelpers)

option(FORTSTD_BUILD_TESTS "Build fortstd tests" ${PROJECT_IS_TOP_LEVEL})
option(FORTSTD_INSTALL "Install fortstd and its package files" ${PROJECT_IS_TOP_LEVEL})

# nvfortran reads a backslash in a string as an escape unless told otherwise.
if(CMAKE_Fortran_COMPILER_ID MATCHES "NVHPC|PGI")
    add_compile_options($<$<COMPILE_LANGUAGE:Fortran>:-Mbackslash>)
endif()

if(NOT TARGET fortrt::fortrt)
    find_package(fortrt CONFIG QUIET)
endif()
if(NOT TARGET fortrt::fortrt)
    include(FetchContent)
    set(FORTRT_INSTALL ${FORTSTD_INSTALL})
    FetchContent_Declare(fortrt
        GIT_REPOSITORY https://github.com/lazy-fortran/fortrt.git
        GIT_TAG 9e016eab49f9a229d87d9e2c47e5096146f9a847
    )
    FetchContent_MakeAvailable(fortrt)
endif()

file(GLOB FORTSTD_SOURCES CONFIGURE_DEPENDS
    "${CMAKE_CURRENT_SOURCE_DIR}/src/*.[fF]90"
    "${CMAKE_CURRENT_SOURCE_DIR}/src/*.c"
    "${CMAKE_CURRENT_SOURCE_DIR}/src/gen/*.f90"
    "${CMAKE_CURRENT_SOURCE_DIR}/src/system/*.[fF]90"
    "${CMAKE_CURRENT_SOURCE_DIR}/src/system/*/*.F90"
)
add_library(fortstd ${FORTSTD_SOURCES})
add_library(fortstd::fortstd ALIAS fortstd)
set_target_properties(fortstd PROPERTIES
    Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
    POSITION_INDEPENDENT_CODE ON
)
target_link_libraries(fortstd PUBLIC fortrt::fortrt)
target_include_directories(fortstd PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_BINARY_DIR}/modules>
    $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}/fortstd>
)

# The same macros as the feature "platform" in fpm.toml, here for the system
# that is built for.
if(EMSCRIPTEN)
    set(FORTSTD_PLATFORM FORTSTD_WEB FORTSTD_POSIX)
elseif(WIN32)
    set(FORTSTD_PLATFORM FORTSTD_WINDOWS)
elseif(APPLE)
    set(FORTSTD_PLATFORM FORTSTD_MACOS FORTSTD_POSIX)
elseif(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    set(FORTSTD_PLATFORM FORTSTD_LINUX FORTSTD_POSIX)
endif()
target_compile_definitions(fortstd PRIVATE ${FORTSTD_PLATFORM})

if(FORTSTD_BUILD_TESTS)
    enable_testing()
    foreach(name IN ITEMS string hash cli json_parse)
        add_executable(fortstd_test_${name} test/test_${name}.f90)
        target_link_libraries(fortstd_test_${name} PRIVATE fortstd)
        add_test(NAME fortstd_${name} COMMAND fortstd_test_${name})
    endforeach()
    foreach(name IN ITEMS system program network ready service keeper watch parallel terminal)
        add_executable(fortstd_test_${name} test/system/test_${name}.F90)
        target_link_libraries(fortstd_test_${name} PRIVATE fortstd)
        target_compile_definitions(fortstd_test_${name} PRIVATE ${FORTSTD_PLATFORM})
        add_test(NAME fortstd_${name} COMMAND fortstd_test_${name})
    endforeach()
endif()

if(FORTSTD_INSTALL)
    install(TARGETS fortstd EXPORT fortstdTargets
        LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
        ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
        RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
    )
    install(DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules/"
        DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}/fortstd
        FILES_MATCHING PATTERN "*.mod"
    )
    install(EXPORT fortstdTargets NAMESPACE fortstd::
        DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortstd
    )
    configure_package_config_file(cmake/fortstdConfig.cmake.in
        "${CMAKE_CURRENT_BINARY_DIR}/fortstdConfig.cmake"
        INSTALL_DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortstd
    )
    install(FILES "${CMAKE_CURRENT_BINARY_DIR}/fortstdConfig.cmake"
        DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortstd
    )
endif()
