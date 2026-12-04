cmake_minimum_required(VERSION 3.20)
project(cpp-cell-parser CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
    set(CMAKE_BUILD_TYPE "Release" CACHE STRING
        "Choose the build type, e.g. Release or Debug." FORCE)
endif()

find_package(LLVM REQUIRED CONFIG)
find_package(Clang REQUIRED CONFIG)
message(STATUS "Using LLVM ${LLVM_PACKAGE_VERSION} from ${LLVM_DIR}")

add_executable(cpp-cell-parser src/main.cpp)

target_include_directories(cpp-cell-parser SYSTEM PRIVATE ${LLVM_INCLUDE_DIRS} ${CLANG_INCLUDE_DIRS})
separate_arguments(LLVM_DEFINITIONS_LIST NATIVE_COMMAND ${LLVM_DEFINITIONS})
target_compile_definitions(cpp-cell-parser PRIVATE ${LLVM_DEFINITIONS_LIST})

# Our PPCallbacks subclass needs typeinfo for its base, which LLVM built without RTTI doesn't have.
if(NOT LLVM_ENABLE_RTTI)
    target_compile_options(cpp-cell-parser PRIVATE -fno-rtti)
endif()

# Prefer the shared libraries when they exist.
if(TARGET clang-cpp)
    target_link_libraries(cpp-cell-parser PRIVATE clang-cpp)
else()
    target_link_libraries(cpp-cell-parser PRIVATE clangInterpreter clangFrontend clangLex clangAST clangBasic)
endif()

if(LLVM_LINK_LLVM_DYLIB)
    target_link_libraries(cpp-cell-parser PRIVATE LLVM)
else()
    llvm_map_components_to_libnames(LLVM_LIBS support)
    target_link_libraries(cpp-cell-parser PRIVATE ${LLVM_LIBS})
endif()

install(TARGETS cpp-cell-parser DESTINATION bin)
