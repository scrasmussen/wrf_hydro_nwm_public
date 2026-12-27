add_library(bmi_interface bmi.f90)

add_library(bmi_wrf_hydro_nwm
  bmi_wrf_hydro_nwm_interface.f90
  bmi_wrf_hydro_nwm_registry.f90
  bmi_wrf_hydro_nwm.f90)

target_link_libraries(bmi_wrf_hydro_nwm
  bmi_interface
  noahmp_data
  wrfhydro_lib
  module_NoahMP_hrldas)

# wrf_hydro runs with denormal numbers flushed to zero when its main program
# is compiled with -ftz, as Intel builds are (the top-level CMakeLists.txt).
# A host's main program need not set that up, so the BMI does while the model
# runs (bmi_wrf_hydro_nwm.f90).
set_target_properties(bmi_wrf_hydro_nwm PROPERTIES Fortran_PREPROCESS ON)
if (CMAKE_Fortran_FLAGS MATCHES "(^| )-ftz( |$)")
  target_compile_definitions(bmi_wrf_hydro_nwm PRIVATE BMI_FLUSH_DENORMALS)
endif()

# create bind c library for use with Python
add_library(bmi_wrf_hydro_nwm_bind_c SHARED
  bmi_wrf_hydro_nwm_bind_c_interface.f90
  bmi_wrf_hydro_nwm_bind_c.f90)

target_link_libraries(bmi_wrf_hydro_nwm_bind_c
  bmi_interface
  noahmp_data
  wrfhydro_lib
  bmi_wrf_hydro_nwm
  module_NoahMP_hrldas
  )

# With Intel's compilers, the model calls the math functions of Intel's
# libimf (sinf, cosf, expf, pow, ...). A call from a shared library goes to the
# first library in the process that defines the function. wrf_hydro loads
# libimf before glibc's libm, but a host such as Python has loaded libm before
# it loads this library, so the model would get glibc's functions. Those round
# some results differently, which changes the run. So the
# library carries its own copy of libimf, hidden from the rest of the process:
# the model gets Intel's functions whatever the host loaded first, and the
# host keeps its own. The copy is the whole archive (about 4.5 MB): CMake puts
# it before the model's archives on the link line, where it would only serve
# the calls of the code before it.
if (CMAKE_Fortran_COMPILER_ID MATCHES "Intel")
  find_library(BMI_STATIC_LIBIMF NAMES libimf.a
    HINTS ${CMAKE_Fortran_IMPLICIT_LINK_DIRECTORIES} NO_DEFAULT_PATH)
  mark_as_advanced(BMI_STATIC_LIBIMF)
  if (BMI_STATIC_LIBIMF)
    target_link_libraries(bmi_wrf_hydro_nwm_bind_c "$<LINK_LIBRARY:WHOLE_ARCHIVE,${BMI_STATIC_LIBIMF}>")
    target_link_options(bmi_wrf_hydro_nwm_bind_c PRIVATE "LINKER:--exclude-libs,libimf.a")
  else()
    message(WARNING "No libimf.a among the Intel compiler's libraries: through a "
      "host that loads glibc's libm first, such as Python, the C binding of the "
      "BMI may give results that differ from wrf_hydro's")
  endif()
endif()

# setup WRF-Hydro BMI Fortran driver
add_executable(wrf_hydro_bmi
  wrf_hydro_nwm_bmi_driver.f90)

target_link_libraries(wrf_hydro_bmi
  bmi_wrf_hydro_nwm)

# optional runtime checks and warnings, see BMI_RUNTIME_CHECKS in the top-level
# CMakeLists.txt
bmi_show_warnings()
foreach(bmi_target bmi_interface bmi_wrf_hydro_nwm bmi_wrf_hydro_nwm_bind_c wrf_hydro_bmi)
  target_compile_options(${bmi_target} PRIVATE ${BMI_RUNTIME_CHECK_FLAGS})
endforeach()

# setup WRF-Hydro BMI Python driver
file(CREATE_LINK
  "${CMAKE_CURRENT_SOURCE_DIR}/wrf_hydro_nwm_bmi_driver.py"
  "${CMAKE_BINARY_DIR}/Run/wrf_hydro_bmi.py"
  SYMBOLIC)

