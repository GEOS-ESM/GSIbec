# Build list of subdirs with files to add
set(_subdirs gsi gsigeos gsigfs )
foreach( _subdir IN LISTS _subdirs )
    add_subdirectory( ${_subdir} )
    list( TRANSFORM ${_subdir}_src_files PREPEND ${_subdir}/ )
    list( APPEND ${PROJECT_NAME}_src_files ${${_subdir}_src_files} )
endforeach()

include(GNUInstallDirs)
ecbuild_add_library( TARGET ${PROJECT_NAME}
                     SOURCES ${${PROJECT_NAME}_src_files}
                     INSTALL_HEADERS LISTED
                     LINKER_LANGUAGE ${${PROJECT_NAME}_LINKER_LANGUAGE})

option(GSIBEC_OPT_AVX2_HOTKERNELS
  "Apply -O3 -march=core-avx2 -fp-model=source -no-fma to hot GSI BEC kernels on Intel Fortran"
  ON)

if(GSIBEC_OPT_AVX2_HOTKERNELS
   AND CMAKE_Fortran_COMPILER_ID MATCHES "^Intel"
   AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64)$")

  set(_gsibec_avx2_sources
    gsi/hybrid_ensemble_isotropic.F90
    gsi/general_sub2grid_mod.f90
    # Optional additional hot kernels (enable and test separately if desired):
    # gsi/smoothrf.F90
    # gsi/smooth_polcarf.f90
    # gsi/portable_fftpack_mod.F90
  )

  set_property(SOURCE ${_gsibec_avx2_sources}
    APPEND PROPERTY COMPILE_OPTIONS
      -O3
      -march=core-avx2
      -fp-model=precise
      -no-fma
  )
endif()

if( TARGET OpenMP::OpenMP_Fortran )
  target_link_libraries( ${PROJECT_NAME} PUBLIC OpenMP::OpenMP_Fortran )
endif()
if( TARGET OpenMP::OpenMP_C )
  target_link_libraries( ${PROJECT_NAME} PRIVATE OpenMP::OpenMP_C )
endif()

#if(OPENMP)
#  target_link_libraries( ${PROJECT_NAME} PUBLIC OpenMP::OpenMP_Fortran )
#endif()
target_link_libraries( ${PROJECT_NAME} PUBLIC NetCDF::NetCDF_Fortran )
target_link_libraries( ${PROJECT_NAME} PUBLIC MPI::MPI_Fortran )
target_link_libraries( ${PROJECT_NAME} PUBLIC ${LAPACK_LIBRARIES} )

# NCEP spectral library
if( ip_FOUND )
    target_link_libraries( gsibec PUBLIC ip::ip_d)
    target_compile_definitions(gsibec PRIVATE USE_SP_MOD=1)
endif()

# Enable including of local header Fortran file templates
target_include_directories( ${PROJECT_NAME} PUBLIC $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/..> )

# Fortran module output directory for build and install interfaces
set( MODULE_DIR module/${PROJECT_NAME}/${CMAKE_Fortran_COMPILER_ID}/${CMAKE_Fortran_COMPILER_VERSION} )
set_target_properties( ${PROJECT_NAME} PROPERTIES Fortran_MODULE_DIRECTORY ${CMAKE_BINARY_DIR}/${MODULE_DIR} )
install( DIRECTORY ${CMAKE_BINARY_DIR}/${MODULE_DIR}/ DESTINATION ${MODULE_DIR} )
target_include_directories( ${PROJECT_NAME} INTERFACE
                            $<BUILD_INTERFACE:${CMAKE_BINARY_DIR}/${MODULE_DIR}>
                            $<INSTALL_INTERFACE:${MODULE_DIR}> )

