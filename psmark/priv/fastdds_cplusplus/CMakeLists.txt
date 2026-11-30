include(ExternalProject)

ExternalProject_Add(Foonathan
        GIT_REPOSITORY https://github.com/eProsima/foonathan_memory_vendor.git
        GIT_TAG v1.4.1
        INSTALL_DIR ${INSTALL_DIR}/foonathan
        CMAKE_CACHE_ARGS
        -DCMAKE_INSTALL_PREFIX:PATH=<INSTALL_DIR>
        -DCMAKE_PREFIX_PATH:PATH=${CMAKE_PREFIX_PATH};${INSTALL_DIR}
        -DBUILD_SHARED_LIBS:BOOL=ON
        -DCMAKE_BUILD_TYPE:STRING=${CMAKE_BUILD_TYPE}
        -DCMAKE_TOOLCHAIN_FILE:PATH=${CMAKE_TOOLCHAIN_FILE}
        -DBUILD_MEMORY_TOOLS=OFF
)

ExternalProject_Add(FastCDR
        GIT_REPOSITORY https://github.com/eProsima/Fast-CDR.git
        GIT_TAG v2.3.6
        INSTALL_DIR ${INSTALL_DIR}/fastcdr
        CMAKE_CACHE_ARGS
        -DCMAKE_INSTALL_PREFIX:PATH=<INSTALL_DIR>
        -DCMAKE_PREFIX_PATH:PATH=${CMAKE_PREFIX_PATH};${INSTALL_DIR}
        -DBUILD_SHARED_LIBS:BOOL=ON
        -DCMAKE_BUILD_TYPE:STRING=${CMAKE_BUILD_TYPE}
        -DCMAKE_TOOLCHAIN_FILE:PATH=${CMAKE_TOOLCHAIN_FILE}
)

ExternalProject_Add(FastDDS
        GIT_REPOSITORY https://github.com/eProsima/Fast-DDS.git
        GIT_TAG v3.6.2
        INSTALL_DIR ${INSTALL_DIR}/fastdds
        CMAKE_CACHE_ARGS
        -DCMAKE_INSTALL_PREFIX:PATH=<INSTALL_DIR>
        -DCMAKE_PREFIX_PATH:PATH=${CMAKE_PREFIX_PATH};${INSTALL_DIR};${INSTALL_DIR}/foonathan;${INSTALL_DIR}/fastcdr
        -DBUILD_SHARED_LIBS:BOOL=ON
        -DCMAKE_BUILD_TYPE:STRING=${CMAKE_BUILD_TYPE}
        -DCMAKE_TOOLCHAIN_FILE:PATH=${CMAKE_TOOLCHAIN_FILE}
        -DTHIRDPARTY:BOOL=ON  # install asio, tinyxml2 from Git
        -DSECURITY:BOOL=OFF
        -DSHM_TRANSPORT_DEFAULT:BOOL=OFF
)

set(ENV{LD_LIBRARY_PATH} $ENV{LD_LIBRARY_PATH}:${INSTALL_DIR}/fastdds/lib)
link_directories(${INSTALL_DIR}/fastdds/lib)

add_library(psmark_fastdds SHARED)
add_dependencies(psmark_fastdds FastDDS)
target_include_directories(psmark_fastdds PRIVATE ${INSTALL_DIR}/fastcdr/include ${INSTALL_DIR}/fastdds/include ${ERTS_ROOT}/include)


target_sources(psmark_fastdds
    PRIVATE
        DDS_IDL/FastDDSPSMarkPubSubTypes.cxx
        DDS_IDL/FastDDSPSMarkTypeObjectSupport.cxx
        NIF/FastDDSDataReaderListenerImpl.cpp
        NIF/FastDDSNIF.cpp
    
    PUBLIC
        FILE_SET HEADERS
        FILES 
            DDS_IDL/FastDDSPSMark.hpp
            DDS_IDL/FastDDSPSMarkCdrAux.hpp
            DDS_IDL/FastDDSPSMarkPubSubTypes.hpp
            DDS_IDL/FastDDSPSMarkTypeObjectSupport.hpp
            NIF/FastDDSDataReaderListenerImpl.h
)

target_link_libraries(psmark_fastdds PRIVATE fastdds)