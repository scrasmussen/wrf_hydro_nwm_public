!  Parallel netCDF input for decomposed WRF-Hydro fields.
!
!  Replaces the "rank IO_id reads the whole global plane, then MPI_Scatterv it
!  to everybody" pattern with a read in which every rank pulls only its own
!  tile straight out of the file.  Two things go away: the serial read itself,
!  and the scatter/broadcast/memcpy needed to distribute it.
!
!  Every entry point here is safe to call unconditionally and returns .false.
!  when it did not handle the read, so a call site reads:
!
!      if (.not. hydro_par_read_file_2d_real(...)) then
!         <original rank-0 read + decompose>
!      endif
!
!  Opening a file walks a three-step ladder, stopping at the first that works:
!
!    1. nf90_open_par  - true MPI-IO/parallel-HDF5 open.  Needs a netCDF built
!                        with --has-parallel4=yes (module netcdf-mpi on Derecho)
!                        and a netCDF-4/HDF5 file.
!    2. nf90_open      - every rank opens the file independently, read-only.
!                        Correct for any format, including the classic
!                        (64-bit offset) geo_em files that step 1 rejects, and
!                        already used this way by read_3d_soil().
!    3. give up        - caller falls back to the original serial path.
!
!  The choice is made collectively (MPI_Allreduce), because the fallback path
!  is collective: ranks disagreeing about which path to take would deadlock.

module module_hydro_parallel_io

   use netcdf
   use mpi
   use iso_fortran_env, only: int64
   use module_cpl_land, only: HYDRO_COMM_WORLD
   use module_mpp_land, only: my_id, io_id, numprocs,                          &
                              global_nx, global_ny, local_nx, local_ny,        &
                              local_startx, local_starty,                      &
                              global_rt_nx, global_rt_ny,                      &
                              local_rt_nx, local_rt_ny,                        &
                              local_startx_rt, local_starty_rt

   implicit none
   private

   ! Files opened by hydro_par_open(); an ncid in this table is valid on every
   ! rank, which is what tells a reader it may do a hyperslab read on it.
   integer, parameter :: MAX_PAR_FILES = 16
   integer, save      :: par_ncid(MAX_PAR_FILES) = -1
   integer, save      :: n_par_open = 0

   logical, save :: par_io_ready   = .false.
   logical, save :: par_io_enabled = .false.
   logical, save :: par_io_reported = .false.

   ! HYDRO_PARALLEL_IO_TRACE=1: every rank logs each collective (numbered) and
   ! each netCDF open/read/close to stderr, so a hang can be located from the
   ! output alone -- the rank with the lowest collective number, or a "start"
   ! with no matching "done", is where it stopped.
   logical, save :: par_io_trace = .false.
   integer, save :: n_coll = 0

   ! ROMIO (the MPI-IO layer in Cray MPICH) reads "<text>:" at the front of a
   ! file name as a file-system DRIVER selector (ufs:, nfs:, lustre:, ...),
   ! taking everything before the FIRST colon anywhere in the path. A plain
   ! name containing a colon -- HYDRO_RST.2020-04-25_00:00_DOMAIN1 -- therefore
   ! fails in MPI_File_open with ADIO_FileSysType_prefix: *iofstypeunsupported,
   ! which netCDF reports only as "Error initializing for parallel access".
   ! Giving such a name an explicit, valid prefix is ROMIO's own escape hatch:
   ! it strips only that prefix and uses the rest verbatim, colons included.
   ! HYDRO_PARALLEL_IO_FSPREFIX overrides the default ("lustre" -> lustre:,
   ! "none" -> no prefix). Only MPI-IO calls ever see the prefixed name.
   character(len=32), save :: fs_prefix = "ufs:"

   ! Per registered handle: was it opened through MPI-IO (step 1)? Only those
   ! files get COLLECTIVE reads; a per-rank open (step 2) has no MPI-IO file
   ! underneath and must stay independent. par_fidx is its statistics slot.
   logical, save :: par_mpiio(MAX_PAR_FILES) = .false.
   integer, save :: par_fidx(MAX_PAR_FILES)  = 1

   ! Per-file read statistics, reported by hydro_par_io_report().
   ! st_val rows: 1 opens, 2 reads, 3 declined reads, 4 open s, 5 read s,
   ! 6 close s, 7 bytes. Slot 1 collects handles the CALLER opened (wrfinput,
   ! via hydro_par_lsm2d_direct), which have no file name here.
   integer, parameter :: MAX_STAT = 32
   integer, save      :: n_stat = 1
   character(len=256), save :: st_name(MAX_STAT) = "(handle opened by caller)"
   integer, save      :: st_mode(MAX_STAT) = 3      ! 1 MPI-IO, 2 per-rank, 3 caller
   real(8), save      :: st_val(7, MAX_STAT) = 0.0d0
   real(8), save      :: st_reported = -1.0d0
   integer, save      :: n_gate_declined = 0

   public :: hydro_par_io_init
   public :: hydro_par_io_active
   public :: hydro_par_open
   public :: hydro_par_close
   public :: hydro_par_is_open
   public :: hydro_par_get_2d_real
   public :: hydro_par_get_2d_int
   public :: hydro_par_get_2d_int8
   public :: hydro_par_read_file_2d_real
   public :: hydro_par_read_file_2d_int
   public :: hydro_par_read_file_2d_int8
   ! Grid-aware wrappers: these know where this rank's tile sits, so a call
   ! site does not have to repeat the index arithmetic.
   public :: hydro_par_read_lsm2d
   public :: hydro_par_read_rt2d
   public :: hydro_par_read_rt2d_int
   public :: hydro_par_read_rt2d_int8
   public :: hydro_par_lsm2d_from
   public :: hydro_par_rt2d_from
   public :: hydro_par_lsm2d_direct
   public :: hydro_par_lsm2d_int_from
   public :: hydro_par_lsm3d_from
   public :: hydro_par_io_report
   public :: hydro_par_mpiio_name

contains

!-----------------------------------------------------------------------------
!  Decide once whether parallel reads are attempted at all.
!
!  Controlled only by the HYDRO_PARALLEL_IO environment variable (default
!  off), so the same binary can be timed with and without the parallel path
!  and nothing else changes.
!
!  For true MPI-IO, build against a netCDF reporting
!  "nc-config --has-parallel4 = yes" (module netcdf-mpi hdf5-mpi on Derecho).
!  Against serial netCDF this still works, via ladder step 2 below.
!-----------------------------------------------------------------------------
   subroutine hydro_par_io_init()
      implicit none
      character(len=32) :: envval
      integer           :: stat

      integer           :: flags(2), ierr
      logical           :: mpi_up

      if (par_io_ready) return
      par_io_ready = .true.

      par_io_enabled = .false.

      call get_environment_variable("HYDRO_PARALLEL_IO", envval, status=stat)
      if (stat == 0) then
         select case (trim(adjustl(envval)))
         case ("0", "off", "OFF", "false", "FALSE", "no", "NO")
            par_io_enabled = .false.
         case ("1", "on", "ON", "true", "TRUE", "yes", "YES")
            par_io_enabled = .true.
         end select
      endif

      call get_environment_variable("HYDRO_PARALLEL_IO_TRACE", envval, status=stat)
      if (stat == 0) par_io_trace = (trim(adjustl(envval)) == "1")

      call get_environment_variable("HYDRO_PARALLEL_IO_FSPREFIX", envval, status=stat)
      if (stat == 0) then
         envval = adjustl(envval)
         if (trim(envval) == "none" .or. len_trim(envval) == 0) then
            fs_prefix = ""
         else if (envval(len_trim(envval):len_trim(envval)) == ":") then
            fs_prefix = trim(envval)
         else
            fs_prefix = trim(envval)//":"
         endif
      endif

      ! Rank IO_id's reading of the environment is THE answer, broadcast to
      ! all. gate() skips its collective when this is off, so if ranks could
      ! see different environments (a launcher not forwarding a variable), the
      ! ones that think it is on would wait in an Allreduce the others never
      ! enter. This is reached only from collective call sites (gate and
      ! hydro_par_open), so the broadcast itself is safe.
      call MPI_Initialized(mpi_up, ierr)
      if (mpi_up .and. numprocs > 1) then
         flags = 0
         if (par_io_enabled) flags(1) = 1
         if (par_io_trace)   flags(2) = 1
         call MPI_Bcast(flags, 2, MPI_INTEGER, io_id, HYDRO_COMM_WORLD, ierr)
         par_io_enabled = (flags(1) == 1)
         par_io_trace   = (flags(2) == 1)
         ! same file name on every rank requires the same prefix on every rank
         call MPI_Bcast(fs_prefix, len(fs_prefix), MPI_CHARACTER, io_id, &
                        HYDRO_COMM_WORLD, ierr)
      endif

   end subroutine hydro_par_io_init

!-----------------------------------------------------------------------------
   subroutine ptrace(msg)
      implicit none
      character(len=*), intent(in) :: msg
      if (.not. par_io_trace) return
      write(0, '("[PARIO r=",I0,"] ",A)') my_id, trim(msg)
      flush(0)
   end subroutine ptrace

!-----------------------------------------------------------------------------
!  numprocs is read live rather than cached at init: a single rank owns the
!  whole domain and has nothing to parallelise, but if this is ever first
!  called before MPP_LAND_INIT has set numprocs, caching the answer then would
!  latch the feature off for the rest of the run.
!-----------------------------------------------------------------------------
   logical function hydro_par_io_active()
      implicit none

      if (.not. par_io_ready) call hydro_par_io_init()

      hydro_par_io_active = par_io_enabled .and. (numprocs > 1)

      !! report once, here rather than in init, so numprocs is known
      if (.not. par_io_reported .and. numprocs > 0) then
         par_io_reported = .true.
         if (my_id == io_id) then
            if (hydro_par_io_active) then
               write(6, '(A)') "[PARIO] parallel netCDF input ENABLED " // &
                  "(set HYDRO_PARALLEL_IO=0 to disable)"
            else
               write(6, '(A)') "[PARIO] parallel netCDF input DISABLED " // &
                  "(set HYDRO_PARALLEL_IO=1 to enable)"
            endif
            call flush(6)
         endif
      endif
   end function hydro_par_io_active

!-----------------------------------------------------------------------------
!  Collective open.  .true. means every rank holds a usable ncid.
!-----------------------------------------------------------------------------
   logical function hydro_par_open(fileName, ncid)
      implicit none
      character(len=*), intent(in)  :: fileName
      integer,          intent(out) :: ncid
      integer :: iret, ierr, mine, allok, i
      character(len=1024) :: fname, mpiname
      logical :: lexist, used_mpiio
      integer :: idx
      real(8) :: t0
      ! VOLATILE is load-bearing. Measured with CCE 19 at -O2 (both the serial
      ! and the netcdf-mpi netcdf-fortran): if the variable already holds a
      ! value when nf90_open / nf90_open_par is called, the call returns
      ! NF90_NOERR but the variable KEEPS its old value -- the compiler acts as
      ! if the open cannot write it. Here that was lncid = -1: callers got an
      ! unregistered handle, skipped their read, never closed it, and after 16
      ! opens MAX_PAR_FILES was exhausted. Fine at -O0, fine with VOLATILE.
      ! (get_2d_netcdf's VOLATILE ierr/g_array look like the same workaround.)
      integer, volatile :: lncid

      hydro_par_open = .false.
      ncid = -1

      if (.not. hydro_par_io_active()) return
      if (n_par_open >= MAX_PAR_FILES) return
      t0 = MPI_Wtime()

      ! nf90_open_par is COLLECTIVE: every rank must enter it, with the same
      ! file, or the ones that did enter wait forever. So (1) everyone uses rank
      ! IO_id's file name, whatever the caller passed, and (2) the collective
      ! open is only attempted once every rank has confirmed the file exists.
      ! (1) is not hypothetical: the LSM restart name used to reach the other
      ! ranks blank, and that is exactly how this hung.
      fname = fileName
      call MPI_Bcast(fname, len(fname), MPI_CHARACTER, io_id, HYDRO_COMM_WORLD, ierr)
      if (trim(fname) /= trim(fileName)) then
         write(0, '("[PARIO r=",I0,"] WARNING: hydro_par_open called with ''",A, &
                    &"'' but rank IO_id has ''",A,"''; using rank IO_id''s")') &
               my_id, trim(fileName), trim(fname)
         flush(0)
      endif
      inquire(file=trim(fname), exist=lexist)
      if (.not. agree(lexist)) then
         call ptrace("open skipped: file missing on some rank: "//trim(fname))
         return
      endif

      ! Step 1: real parallel open.  NF90_MPIIO is deprecated in newer netCDF
      ! (nc_open_par implies it), so if the combined mode is rejected, retry
      ! with the plain mode before giving up on MPI-IO altogether.
      ! The MPI-IO name may carry a driver prefix (see fs_prefix); the
      ! existence check above and the serial step 2 below use the plain name,
      ! since to them "ufs:" would just be part of the file name.
      mpiname = hydro_par_mpiio_name(fname)
      call ptrace("open_par start "//trim(mpiname))
      lncid = -1
      iret = nf90_open_par(trim(mpiname), ior(NF90_NOWRITE, NF90_MPIIO), &
                           HYDRO_COMM_WORLD, MPI_INFO_NULL, lncid)
      if (iret /= NF90_NOERR) then
         iret = nf90_open_par(trim(mpiname), NF90_NOWRITE, &
                              HYDRO_COMM_WORLD, MPI_INFO_NULL, lncid)
      endif
      used_mpiio = (iret == NF90_NOERR)
      if (iret == NF90_NOERR) then
         call ptrace("open_par done (step 1, MPI-IO)")
      else
         call ptrace("open_par failed: "//trim(nf90_strerror(iret))//" -> step 2")
      endif

      ! Step 2: independent per-rank open (any format, no MPI-IO involved).
      ! netCDF-4 defaults parallel variable access to independent, which is
      ! what disjoint per-rank tiles want, so the two paths read alike.
      if (iret /= NF90_NOERR) then
         iret = nf90_open(trim(fname), NF90_NOWRITE, lncid)
         call ptrace("open (step 2, per-rank) iret="//trim(nf90_strerror(iret)))
      endif

      mine = 0
      if (iret == NF90_NOERR) mine = 1

      ! Everyone must agree, or the collective fallback path would deadlock.
      n_coll = n_coll + 1
      call ptrace("coll "//itoa(n_coll)//" enter (open agree)")
      call MPI_Allreduce(mine, allok, 1, MPI_INTEGER, MPI_MIN, &
                         HYDRO_COMM_WORLD, ierr)
      call ptrace("coll "//itoa(n_coll)//" done")

      idx = stat_index(fname)
      st_val(4, idx) = st_val(4, idx) + (MPI_Wtime() - t0)

      if (allok /= 1) then
         if (mine == 1) iret = nf90_close(lncid)
         ncid = -1
         return
      endif

      st_val(1, idx) = st_val(1, idx) + 1.0d0
      st_mode(idx)   = merge(1, 2, used_mpiio)
      ncid = lncid
      call ptrace("open ncid="//itoa(ncid))
      do i = 1, MAX_PAR_FILES
         if (par_ncid(i) < 0) then
            par_ncid(i)  = ncid
            par_mpiio(i) = used_mpiio
            par_fidx(i)  = idx
            n_par_open   = n_par_open + 1
            exit
         endif
      end do

      hydro_par_open = .true.
   end function hydro_par_open

!-----------------------------------------------------------------------------
   subroutine hydro_par_close(ncid)
      implicit none
      integer, intent(inout) :: ncid
      integer :: iret, i, idx
      real(8) :: t0

      if (ncid < 0) return
      idx = 1
      do i = 1, MAX_PAR_FILES
         if (par_ncid(i) == ncid) then
            idx          = par_fidx(i)
            par_ncid(i)  = -1
            par_mpiio(i) = .false.
            n_par_open   = max(0, n_par_open - 1)
            exit
         endif
      end do
      call ptrace("close start ncid="//itoa(ncid))
      t0 = MPI_Wtime()
      iret = nf90_close(ncid)
      st_val(6, idx) = st_val(6, idx) + (MPI_Wtime() - t0)
      call ptrace("close done")
      ncid = -1
   end subroutine hydro_par_close

!-----------------------------------------------------------------------------
!  Was this ncid opened on every rank by hydro_par_open?  A reader handed an
!  ncid it did not open itself uses this to decide whether a hyperslab read is
!  legal, or whether the handle is the traditional rank-IO_id-only one.
!-----------------------------------------------------------------------------
   logical function hydro_par_is_open(ncid)
      implicit none
      integer, intent(in) :: ncid
      integer :: i

      hydro_par_is_open = .false.
      if (ncid < 0) return
      do i = 1, MAX_PAR_FILES
         if (par_ncid(i) == ncid) then
            hydro_par_is_open = .true.
            return
         endif
      end do
   end function hydro_par_is_open

!-----------------------------------------------------------------------------
!  Work out the netCDF start/count for this rank's tile.
!
!  Leading two dimensions take the tile window; any further dimension (a soil
!  level, a trailing time axis) takes a single element, kidx on dimension 3 and
!  1 elsewhere.  Returns .false. if the variable is missing, has fewer than two
!  dimensions, or is not big enough to contain the requested window - the last
!  of which is what catches a field that is not on the grid the caller assumed.
!-----------------------------------------------------------------------------
   logical function par_slab(ncid, varName, i0, j0, nx, ny, kidx, &
                             varid, nd, start, count)
      implicit none
      integer,          intent(in)  :: ncid, i0, j0, nx, ny, kidx
      character(len=*), intent(in)  :: varName
      integer,          intent(out) :: varid, nd
      integer,          intent(out) :: start(NF90_MAX_VAR_DIMS)
      integer,          intent(out) :: count(NF90_MAX_VAR_DIMS)
      integer :: iret, i, dimlen
      integer :: dimids(NF90_MAX_VAR_DIMS)

      par_slab = .false.
      varid = -1
      nd    = 0

      iret = nf90_inq_varid(ncid, trim(varName), varid)
      if (iret /= NF90_NOERR) return

      iret = nf90_inquire_variable(ncid, varid, ndims=nd, dimids=dimids)
      if (iret /= NF90_NOERR) return
      if (nd < 2) return

      do i = 1, nd
         if (i == 1) then
            start(i) = i0
            count(i) = nx
         else if (i == 2) then
            start(i) = j0
            count(i) = ny
         else if (i == 3) then
            start(i) = kidx
            count(i) = 1
         else
            start(i) = 1
            count(i) = 1
         endif

         iret = nf90_inquire_dimension(ncid, dimids(i), len=dimlen)
         if (iret /= NF90_NOERR) return
         if (start(i) < 1 .or. start(i) + count(i) - 1 > dimlen) return
      end do

      par_slab = .true.
   end function par_slab

!-----------------------------------------------------------------------------
!  Read this rank's tile of a 2-D real field from an already-open file.
!
!  flipY reproduces the north-south flip that nreadRT2d_* applies to the whole
!  global plane.  Global model row j comes from file row nyGlobal-j+1, so the
!  tile [j0, j0+ny-1] is the contiguous file block starting at
!  nyGlobal-j0-ny+2, reversed after reading.
!-----------------------------------------------------------------------------
   logical function hydro_par_get_2d_real(ncid, varName, arr, i0, j0, nx, ny, &
                                          kidx, flipY, nyGlobal)
      implicit none
      integer,           intent(in)  :: ncid, i0, j0, nx, ny
      character(len=*),  intent(in)  :: varName
      real,              intent(out) :: arr(nx, ny)
      integer, optional, intent(in)  :: kidx
      logical, optional, intent(in)  :: flipY
      integer, optional, intent(in)  :: nyGlobal
      integer :: varid, nd, iret, j, jstart, k
      integer :: start(NF90_MAX_VAR_DIMS), count(NF90_MAX_VAR_DIMS)
      logical :: doFlip, okw
      real(8) :: t0
      real, allocatable :: tmp(:,:)

      hydro_par_get_2d_real = .false.

      doFlip = .false.
      if (present(flipY)) doFlip = flipY
      k = 1
      if (present(kidx)) k = kidx

      ! No early returns before prep_read: on an MPI-IO file the read is
      ! collective, so every rank must reach prep_read's agreement even when
      ! its own window is bad.
      jstart = j0
      okw = .true.
      if (doFlip) then
         if (present(nyGlobal)) then
            jstart = nyGlobal - j0 - ny + 2
            okw = (jstart >= 1)
         else
            okw = .false.
         endif
      endif

      if (.not. prep_read(ncid, varName, i0, jstart, nx, ny, k, okw, &
                          varid, nd, start, count)) return

      call ptrace("get start "//trim(varName))
      t0 = MPI_Wtime()
      iret = nf90_get_var(ncid, varid, arr, start=start(1:nd), count=count(1:nd))
      call ptrace("get done  "//trim(varName))
      if (iret /= NF90_NOERR) then
         call note_decline(ncid)
         return
      endif
      call note_read(ncid, t0, real(storage_size(arr), 8) / 8.0d0 * nx * ny)

      if (doFlip) then
         allocate(tmp(nx, ny))
         do j = 1, ny
            tmp(:, j) = arr(:, ny - j + 1)
         end do
         arr = tmp
         deallocate(tmp)
      endif

      hydro_par_get_2d_real = .true.
   end function hydro_par_get_2d_real

!-----------------------------------------------------------------------------
   logical function hydro_par_get_2d_int(ncid, varName, arr, i0, j0, nx, ny, &
                                         kidx, flipY, nyGlobal)
      implicit none
      integer,           intent(in)  :: ncid, i0, j0, nx, ny
      character(len=*),  intent(in)  :: varName
      integer,           intent(out) :: arr(nx, ny)
      integer, optional, intent(in)  :: kidx
      logical, optional, intent(in)  :: flipY
      integer, optional, intent(in)  :: nyGlobal
      integer :: varid, nd, iret, j, jstart, k
      integer :: start(NF90_MAX_VAR_DIMS), count(NF90_MAX_VAR_DIMS)
      logical :: doFlip, okw
      real(8) :: t0
      integer, allocatable :: tmp(:,:)

      hydro_par_get_2d_int = .false.

      doFlip = .false.
      if (present(flipY)) doFlip = flipY
      k = 1
      if (present(kidx)) k = kidx

      ! No early returns before prep_read: on an MPI-IO file the read is
      ! collective, so every rank must reach prep_read's agreement even when
      ! its own window is bad.
      jstart = j0
      okw = .true.
      if (doFlip) then
         if (present(nyGlobal)) then
            jstart = nyGlobal - j0 - ny + 2
            okw = (jstart >= 1)
         else
            okw = .false.
         endif
      endif

      if (.not. prep_read(ncid, varName, i0, jstart, nx, ny, k, okw, &
                          varid, nd, start, count)) return

      call ptrace("get start "//trim(varName))
      t0 = MPI_Wtime()
      iret = nf90_get_var(ncid, varid, arr, start=start(1:nd), count=count(1:nd))
      call ptrace("get done  "//trim(varName))
      if (iret /= NF90_NOERR) then
         call note_decline(ncid)
         return
      endif
      call note_read(ncid, t0, real(storage_size(arr), 8) / 8.0d0 * nx * ny)

      if (doFlip) then
         allocate(tmp(nx, ny))
         do j = 1, ny
            tmp(:, j) = arr(:, ny - j + 1)
         end do
         arr = tmp
         deallocate(tmp)
      endif

      hydro_par_get_2d_int = .true.
   end function hydro_par_get_2d_int

!-----------------------------------------------------------------------------
   logical function hydro_par_get_2d_int8(ncid, varName, arr, i0, j0, nx, ny, &
                                          kidx, flipY, nyGlobal)
      implicit none
      integer,             intent(in)  :: ncid, i0, j0, nx, ny
      character(len=*),    intent(in)  :: varName
      integer(kind=int64), intent(out) :: arr(nx, ny)
      integer, optional,   intent(in)  :: kidx
      logical, optional,   intent(in)  :: flipY
      integer, optional,   intent(in)  :: nyGlobal
      integer :: varid, nd, iret, j, jstart, k
      integer :: start(NF90_MAX_VAR_DIMS), count(NF90_MAX_VAR_DIMS)
      logical :: doFlip, okw
      real(8) :: t0
      integer(kind=int64), allocatable :: tmp(:,:)

      hydro_par_get_2d_int8 = .false.

      doFlip = .false.
      if (present(flipY)) doFlip = flipY
      k = 1
      if (present(kidx)) k = kidx

      ! No early returns before prep_read: on an MPI-IO file the read is
      ! collective, so every rank must reach prep_read's agreement even when
      ! its own window is bad.
      jstart = j0
      okw = .true.
      if (doFlip) then
         if (present(nyGlobal)) then
            jstart = nyGlobal - j0 - ny + 2
            okw = (jstart >= 1)
         else
            okw = .false.
         endif
      endif

      if (.not. prep_read(ncid, varName, i0, jstart, nx, ny, k, okw, &
                          varid, nd, start, count)) return

      call ptrace("get start "//trim(varName))
      t0 = MPI_Wtime()
      iret = nf90_get_var(ncid, varid, arr, start=start(1:nd), count=count(1:nd))
      call ptrace("get done  "//trim(varName))
      if (iret /= NF90_NOERR) then
         call note_decline(ncid)
         return
      endif
      call note_read(ncid, t0, real(storage_size(arr), 8) / 8.0d0 * nx * ny)

      if (doFlip) then
         allocate(tmp(nx, ny))
         do j = 1, ny
            tmp(:, j) = arr(:, ny - j + 1)
         end do
         arr = tmp
         deallocate(tmp)
      endif

      hydro_par_get_2d_int8 = .true.
   end function hydro_par_get_2d_int8

!-----------------------------------------------------------------------------
!  Open, read one tile, close.  For call sites that are handed a file name
!  rather than an ncid.  netCDF-4 opens are metadata-only, so paying one per
!  variable is far cheaper than the global read plus scatter it replaces.
!-----------------------------------------------------------------------------
   logical function hydro_par_read_file_2d_real(fileName, varName, arr, &
                                                i0, j0, nx, ny, flipY, nyGlobal)
      implicit none
      character(len=*),  intent(in)  :: fileName, varName
      integer,           intent(in)  :: i0, j0, nx, ny
      real,              intent(out) :: arr(nx, ny)
      logical, optional, intent(in)  :: flipY
      integer, optional, intent(in)  :: nyGlobal
      integer :: ncid
      logical :: ok

      hydro_par_read_file_2d_real = .false.
      if (.not. hydro_par_open(trim(fileName), ncid)) return

      ok = hydro_par_get_2d_real(ncid, varName, arr, i0, j0, nx, ny, &
                                 flipY=flipY, nyGlobal=nyGlobal)
      call hydro_par_close(ncid)
      hydro_par_read_file_2d_real = ok
   end function hydro_par_read_file_2d_real

!-----------------------------------------------------------------------------
   logical function hydro_par_read_file_2d_int(fileName, varName, arr, &
                                               i0, j0, nx, ny, flipY, nyGlobal)
      implicit none
      character(len=*),  intent(in)  :: fileName, varName
      integer,           intent(in)  :: i0, j0, nx, ny
      integer,           intent(out) :: arr(nx, ny)
      logical, optional, intent(in)  :: flipY
      integer, optional, intent(in)  :: nyGlobal
      integer :: ncid
      logical :: ok

      hydro_par_read_file_2d_int = .false.
      if (.not. hydro_par_open(trim(fileName), ncid)) return

      ok = hydro_par_get_2d_int(ncid, varName, arr, i0, j0, nx, ny, &
                                flipY=flipY, nyGlobal=nyGlobal)
      call hydro_par_close(ncid)
      hydro_par_read_file_2d_int = ok
   end function hydro_par_read_file_2d_int

!-----------------------------------------------------------------------------
   logical function hydro_par_read_file_2d_int8(fileName, varName, arr, &
                                                i0, j0, nx, ny, flipY, nyGlobal)
      implicit none
      character(len=*),    intent(in)  :: fileName, varName
      integer,             intent(in)  :: i0, j0, nx, ny
      integer(kind=int64), intent(out) :: arr(nx, ny)
      logical, optional,   intent(in)  :: flipY
      integer, optional,   intent(in)  :: nyGlobal
      integer :: ncid
      logical :: ok

      hydro_par_read_file_2d_int8 = .false.
      if (.not. hydro_par_open(trim(fileName), ncid)) return

      ok = hydro_par_get_2d_int8(ncid, varName, arr, i0, j0, nx, ny, &
                                 flipY=flipY, nyGlobal=nyGlobal)
      call hydro_par_close(ncid)
      hydro_par_read_file_2d_int8 = ok
   end function hydro_par_read_file_2d_int8

!=============================================================================
!  Grid-aware wrappers.
!
!  Each one declines (returns .false.) unless the array it was handed really is
!  this rank's tile on the grid it claims.  That check is the reason the index
!  arithmetic lives here and not at the call sites: a caller reading some other
!  window would otherwise get a silently wrong hyperslab rather than a fallback.
!
!  Every wrapper returns the SAME answer on every rank, via agree() below.
!  That is not tidiness: the fallback these functions guard is collective
!  (decompose_data_real / decompose_RT_real), so a split decision - some ranks
!  reading in parallel while the rest wait in a scatter - would hang the run.
!  Per-rank disagreement is genuinely reachable, because the window bounds
!  check in par_slab() tests this rank's tile against the file's dimensions.
!=============================================================================

!-----------------------------------------------------------------------------
!  Reduce a local success flag to the unanimous answer.
!-----------------------------------------------------------------------------
   logical function agree(ok)
      implicit none
      logical, intent(in) :: ok
      integer :: mine, allok, ierr

      mine = 0
      if (ok) mine = 1
      n_coll = n_coll + 1
      call ptrace("coll "//itoa(n_coll)//" enter (agree)")
      call MPI_Allreduce(mine, allok, 1, MPI_INTEGER, MPI_MIN, &
                         HYDRO_COMM_WORLD, ierr)
      call ptrace("coll "//itoa(n_coll)//" done")
      agree = (allok == 1)
   end function agree

!-----------------------------------------------------------------------------
   function itoa(i) result(str)
      implicit none
      integer, intent(in) :: i
      character(len=:), allocatable :: str
      character(len=16) :: buf
      write(buf, '(I0)') i
      str = trim(buf)
   end function itoa

!-----------------------------------------------------------------------------
!  Unanimous "shall we attempt the parallel path at all".  Must be evaluated by
!  every rank before any of them opens a file, because the open is collective.
!-----------------------------------------------------------------------------
   logical function gate(cond)
      implicit none
      logical, intent(in) :: cond

      !! Short-circuit before the reduction when the feature is off, so a
      !! disabled build adds no collective calls at all and is a true no-op.
      !! hydro_par_io_active() is uniform across ranks (same build flag, same
      !! environment variable, same numprocs), so this cannot split them.
      gate = .false.
      if (.not. hydro_par_io_active()) return

      gate = agree(cond)
      if (.not. gate) n_gate_declined = n_gate_declined + 1
   end function gate

!-----------------------------------------------------------------------------
!  LSM grid, by file name.
!-----------------------------------------------------------------------------
   logical function hydro_par_read_lsm2d(fileName, varName, arr, ix, jx)
      implicit none
      character(len=*), intent(in)  :: fileName, varName
      integer,          intent(in)  :: ix, jx
      real,             intent(out) :: arr(ix, jx)

      hydro_par_read_lsm2d = .false.
      if (.not. gate(ix == local_nx .and. jx == local_ny)) return

      hydro_par_read_lsm2d = agree(hydro_par_read_file_2d_real(fileName, &
                                 varName, arr, local_startx, local_starty, ix, jx))
   end function hydro_par_read_lsm2d

!-----------------------------------------------------------------------------
!  Routing grid, by file name.  flipY for the callers that mirror the global
!  plane north-to-south (nreadRT2d_*); the restart readers do not.
!-----------------------------------------------------------------------------
   logical function hydro_par_read_rt2d(fileName, varName, arr, ixrt, jxrt, flipY)
      implicit none
      character(len=*),  intent(in)  :: fileName, varName
      integer,           intent(in)  :: ixrt, jxrt
      real,              intent(out) :: arr(ixrt, jxrt)
      logical, optional, intent(in)  :: flipY

      hydro_par_read_rt2d = .false.
      if (.not. gate(ixrt == local_rt_nx .and. jxrt == local_rt_ny)) return

      hydro_par_read_rt2d = agree(hydro_par_read_file_2d_real(fileName,       &
                                 varName, arr, local_startx_rt, local_starty_rt, &
                                 ixrt, jxrt, flipY=flipY, nyGlobal=global_rt_ny))
   end function hydro_par_read_rt2d

!-----------------------------------------------------------------------------
   logical function hydro_par_read_rt2d_int(fileName, varName, arr, ixrt, jxrt, flipY)
      implicit none
      character(len=*),  intent(in)  :: fileName, varName
      integer,           intent(in)  :: ixrt, jxrt
      integer,           intent(out) :: arr(ixrt, jxrt)
      logical, optional, intent(in)  :: flipY

      hydro_par_read_rt2d_int = .false.
      if (.not. gate(ixrt == local_rt_nx .and. jxrt == local_rt_ny)) return

      hydro_par_read_rt2d_int = agree(hydro_par_read_file_2d_int(fileName,    &
                                 varName, arr, local_startx_rt, local_starty_rt, &
                                 ixrt, jxrt, flipY=flipY, nyGlobal=global_rt_ny))
   end function hydro_par_read_rt2d_int

!-----------------------------------------------------------------------------
   logical function hydro_par_read_rt2d_int8(fileName, varName, arr, ixrt, jxrt, flipY)
      implicit none
      character(len=*),    intent(in)  :: fileName, varName
      integer,             intent(in)  :: ixrt, jxrt
      integer(kind=int64), intent(out) :: arr(ixrt, jxrt)
      logical, optional,   intent(in)  :: flipY

      hydro_par_read_rt2d_int8 = .false.
      if (.not. gate(ixrt == local_rt_nx .and. jxrt == local_rt_ny)) return

      hydro_par_read_rt2d_int8 = agree(hydro_par_read_file_2d_int8(fileName,  &
                                 varName, arr, local_startx_rt, local_starty_rt, &
                                 ixrt, jxrt, flipY=flipY, nyGlobal=global_rt_ny))
   end function hydro_par_read_rt2d_int8

!-----------------------------------------------------------------------------
!  LSM grid, from a file already opened by hydro_par_open (so valid everywhere).
!-----------------------------------------------------------------------------
   logical function hydro_par_lsm2d_from(ncid, varName, arr, ix, jx)
      implicit none
      integer,          intent(in)  :: ncid, ix, jx
      character(len=*), intent(in)  :: varName
      real,             intent(out) :: arr(ix, jx)

      hydro_par_lsm2d_from = .false.
      if (.not. gate(hydro_par_is_open(ncid) .and. &
                     ix == local_nx .and. jx == local_ny)) return

      hydro_par_lsm2d_from = agree(hydro_par_get_2d_real(ncid, varName, arr, &
                                  local_startx, local_starty, ix, jx))
   end function hydro_par_lsm2d_from

!-----------------------------------------------------------------------------
!  Routing grid, from a file already opened by hydro_par_open.
!-----------------------------------------------------------------------------
   logical function hydro_par_rt2d_from(ncid, varName, arr, ixrt, jxrt)
      implicit none
      integer,          intent(in)  :: ncid, ixrt, jxrt
      character(len=*), intent(in)  :: varName
      real,             intent(out) :: arr(ixrt, jxrt)

      hydro_par_rt2d_from = .false.
      if (.not. gate(hydro_par_is_open(ncid) .and. &
                     ixrt == local_rt_nx .and. jxrt == local_rt_ny)) return

      hydro_par_rt2d_from = agree(hydro_par_get_2d_real(ncid, varName, arr, &
                                 local_startx_rt, local_starty_rt, ixrt, jxrt))
   end function hydro_par_rt2d_from

!-----------------------------------------------------------------------------
!  LSM grid, from an ncid the CALLER opened on every rank itself (the HRLDAS
!  readers do a plain unguarded nf90_open, so each rank already holds a usable
!  handle).  No registry check, so the read attempt is the validity test: if
!  the handle turns out to be unusable anywhere, agree() sends everyone to the
!  original path together.
!-----------------------------------------------------------------------------
   logical function hydro_par_lsm2d_direct(ncid, varName, arr, ix, jx, i0, j0)
      implicit none
      integer,          intent(in)    :: ncid, ix, jx
      character(len=*), intent(in)    :: varName
      real,             intent(inout) :: arr(ix, jx)
      !! window the caller asked for; must be this rank's tile or we decline,
      !! which is what keeps the 1x1 header probes off the parallel path
      integer, optional, intent(in)   :: i0, j0
      logical :: window_ok

      window_ok = .true.
      if (present(i0)) window_ok = window_ok .and. (i0 == local_startx)
      if (present(j0)) window_ok = window_ok .and. (j0 == local_starty)

      hydro_par_lsm2d_direct = .false.
      if (.not. gate(ncid >= 0 .and. window_ok .and. &
                     ix == local_nx .and. jx == local_ny)) return

      hydro_par_lsm2d_direct = agree(hydro_par_get_2d_real(ncid, varName, arr, &
                                    local_startx, local_starty, ix, jx))
   end function hydro_par_lsm2d_direct

!-----------------------------------------------------------------------------
!  Integer field on the LSM grid, from a file opened by hydro_par_open.
!-----------------------------------------------------------------------------
   logical function hydro_par_lsm2d_int_from(ncid, varName, arr, ix, jx)
      implicit none
      integer,          intent(in)  :: ncid, ix, jx
      character(len=*), intent(in)  :: varName
      integer,          intent(out) :: arr(ix, jx)

      hydro_par_lsm2d_int_from = .false.
      if (.not. gate(hydro_par_is_open(ncid) .and. &
                     ix == local_nx .and. jx == local_ny)) return

      hydro_par_lsm2d_int_from = agree(hydro_par_get_2d_int(ncid, varName, arr, &
                                      local_startx, local_starty, ix, jx))
   end function hydro_par_lsm2d_int_from

!-----------------------------------------------------------------------------
!  Layered LSM field stored as (x, layer, y) - the order the NoahMP restart
!  uses, with the layer in the MIDDLE rather than trailing, which is why this
!  cannot go through the 2-D slab builder.
!-----------------------------------------------------------------------------
   logical function hydro_par_lsm3d_from(ncid, varName, arr, ix, nk, jx)
      implicit none
      integer,          intent(in)  :: ncid, ix, nk, jx
      character(len=*), intent(in)  :: varName
      real,             intent(out) :: arr(ix, nk, jx)
      integer :: varid, nd, iret, i, dimlen, ok
      integer :: dimids(NF90_MAX_VAR_DIMS)
      integer :: start(NF90_MAX_VAR_DIMS), count(NF90_MAX_VAR_DIMS)
      real(8) :: t0

      hydro_par_lsm3d_from = .false.
      if (.not. gate(hydro_par_is_open(ncid) .and. &
                     ix == local_nx .and. jx == local_ny)) return

      ok = 0
      attempt: do
         iret = nf90_inq_varid(ncid, trim(varName), varid)
         if (iret /= NF90_NOERR) exit attempt

         iret = nf90_inquire_variable(ncid, varid, ndims=nd, dimids=dimids)
         if (iret /= NF90_NOERR) exit attempt
         if (nd < 3) exit attempt

         start(1) = local_startx ; count(1) = ix
         start(2) = 1            ; count(2) = nk
         start(3) = local_starty ; count(3) = jx
         do i = 4, nd
            start(i) = 1 ; count(i) = 1
         end do

         do i = 1, nd
            iret = nf90_inquire_dimension(ncid, dimids(i), len=dimlen)
            if (iret /= NF90_NOERR) exit attempt
            if (start(i) + count(i) - 1 > dimlen) exit attempt
         end do

         ok = 1
         exit attempt
      end do attempt

      ! Window validated; the read itself is outside the loop so that, on an
      ! MPI-IO file, every rank reaches the collective agreement below.
      if (.not. collective_ready(ncid, varid, ok == 1)) then
         hydro_par_lsm3d_from = agree(.false.)
         return
      endif

      call ptrace("get start "//trim(varName))
      t0 = MPI_Wtime()
      iret = nf90_get_var(ncid, varid, arr, start=start(1:nd), count=count(1:nd))
      call ptrace("get done  "//trim(varName))
      if (iret == NF90_NOERR) then
         call note_read(ncid, t0, 4.0d0 * ix * nk * jx)
      else
         call note_decline(ncid)
      endif

      hydro_par_lsm3d_from = agree(iret == NF90_NOERR)
   end function hydro_par_lsm3d_from

!=============================================================================
!  Collective reads and read statistics.
!=============================================================================

!-----------------------------------------------------------------------------
!  The name to hand to an MPI-IO open/create: the plain name, unless it
!  contains a colon, in which case fs_prefix is prepended so ROMIO does not
!  mistake the text before the colon for a file-system driver. Public so the
!  parallel WRITE path uses exactly the same rule (output HYDRO_RST names
!  contain colons too).
!-----------------------------------------------------------------------------
   function hydro_par_mpiio_name(fname) result(mname)
      implicit none
      character(len=*), intent(in) :: fname
      character(len=len_trim(fs_prefix) + len_trim(fname)) :: mname
      if (.not. par_io_ready) call hydro_par_io_init()
      if (index(fname, ':') > 0) then
         mname = trim(fs_prefix)//trim(fname)
      else
         mname = trim(fname)
      endif
   end function hydro_par_mpiio_name

!-----------------------------------------------------------------------------
!  Was this ncid opened through MPI-IO (so a collective read is possible)?
!-----------------------------------------------------------------------------
   logical function is_mpiio(ncid)
      implicit none
      integer, intent(in) :: ncid
      integer :: i
      is_mpiio = .false.
      if (ncid < 0) return
      do i = 1, MAX_PAR_FILES
         if (par_ncid(i) == ncid) then
            is_mpiio = par_mpiio(i)
            return
         endif
      end do
   end function is_mpiio

!-----------------------------------------------------------------------------
!  Decide whether this rank may go on to nf90_get_var.
!
!  MPI-IO file: the read is made COLLECTIVE, so MPI-IO can merge each rank's
!  row-strided tile into large contiguous accesses (independent mode issued
!  ~one request per row). A collective read must be entered by EVERY rank, so
!  the go/no-go is agreed first -- a rank whose window is bad would otherwise
!  skip the call and hang the rest -- and so is the access-mode switch.
!  Any other handle (per-rank or caller-opened): independent, purely local.
!-----------------------------------------------------------------------------
   logical function collective_ready(ncid, varid, ok)
      implicit none
      integer, intent(in) :: ncid, varid
      logical, intent(in) :: ok
      integer :: iret

      collective_ready = .false.
      if (is_mpiio(ncid)) then
         if (.not. agree(ok)) then
            call note_decline(ncid)
            return
         endif
         iret = nf90_var_par_access(ncid, varid, NF90_COLLECTIVE)
         if (.not. agree(iret == NF90_NOERR)) then
            call ptrace("collective access refused -> declined")
            call note_decline(ncid)
            return
         endif
      else
         if (.not. ok) then
            call note_decline(ncid)
            return
         endif
      endif
      collective_ready = .true.
   end function collective_ready

!-----------------------------------------------------------------------------
!  par_slab + collective_ready, for the 2-D getters.
!-----------------------------------------------------------------------------
   logical function prep_read(ncid, varName, i0, j0, nx, ny, kidx, ok_in, &
                              varid, nd, start, count)
      implicit none
      integer,          intent(in)  :: ncid, i0, j0, nx, ny, kidx
      character(len=*), intent(in)  :: varName
      logical,          intent(in)  :: ok_in
      integer,          intent(out) :: varid, nd
      integer,          intent(out) :: start(NF90_MAX_VAR_DIMS)
      integer,          intent(out) :: count(NF90_MAX_VAR_DIMS)
      logical :: ok

      varid = -1
      nd    = 0
      ok    = ok_in
      if (ok) ok = par_slab(ncid, varName, i0, j0, nx, ny, kidx, &
                            varid, nd, start, count)
      prep_read = collective_ready(ncid, varid, ok)
   end function prep_read

!-----------------------------------------------------------------------------
   integer function stat_index(fname)
      implicit none
      character(len=*), intent(in) :: fname
      integer :: i
      do i = 2, n_stat
         if (trim(st_name(i)) == trim(fname)) then
            stat_index = i
            return
         endif
      end do
      if (n_stat < MAX_STAT) then
         n_stat = n_stat + 1
         st_name(n_stat) = fname
         stat_index = n_stat
      else
         stat_index = 1          ! table full: lump into the catch-all slot
      endif
   end function stat_index

   integer function stat_of_ncid(ncid)
      implicit none
      integer, intent(in) :: ncid
      integer :: i
      stat_of_ncid = 1
      do i = 1, MAX_PAR_FILES
         if (par_ncid(i) == ncid .and. ncid >= 0) then
            stat_of_ncid = par_fidx(i)
            return
         endif
      end do
   end function stat_of_ncid

   subroutine note_read(ncid, t0, nbytes)
      implicit none
      integer, intent(in) :: ncid
      real(8), intent(in) :: t0, nbytes
      integer :: idx
      idx = stat_of_ncid(ncid)
      st_val(2, idx) = st_val(2, idx) + 1.0d0
      st_val(5, idx) = st_val(5, idx) + (MPI_Wtime() - t0)
      st_val(7, idx) = st_val(7, idx) + nbytes
   end subroutine note_read

   subroutine note_decline(ncid)
      implicit none
      integer, intent(in) :: ncid
      integer :: idx
      idx = stat_of_ncid(ncid)
      st_val(3, idx) = st_val(3, idx) + 1.0d0
   end subroutine note_decline

!-----------------------------------------------------------------------------
!  One line per file: what was opened how, how long opening / reading /
!  closing took, and how many reads were declined back to the serial path.
!
!  COLLECTIVE (reductions across ranks): call from a point every rank
!  reaches. It is called from iot_begin, i.e. at every output, and prints only
!  when something changed since the last report, so the first print covers
!  init and later ones show any per-hour reads.
!  Times and counts are the MAX over ranks (the slowest rank gates the
!  collective reads); bytes are the SUM (total read by all ranks).
!-----------------------------------------------------------------------------
   subroutine hydro_par_io_report()
      implicit none
      real(8) :: vmax(7, MAX_STAT), vsum(MAX_STAT), bytes(MAX_STAT), tot
      integer :: ierr, i, gd
      character(len=8) :: mode

      if (.not. hydro_par_io_active()) return   ! uniform: no collectives when off

      call MPI_Allreduce(st_val, vmax, 7*MAX_STAT, MPI_DOUBLE_PRECISION, MPI_MAX, &
                         HYDRO_COMM_WORLD, ierr)
      bytes = st_val(7, :)      ! contiguous copy: never hand MPI a strided section
      call MPI_Allreduce(bytes, vsum, MAX_STAT, MPI_DOUBLE_PRECISION, MPI_SUM, &
                         HYDRO_COMM_WORLD, ierr)
      call MPI_Allreduce(n_gate_declined, gd, 1, MPI_INTEGER, MPI_MAX, &
                         HYDRO_COMM_WORLD, ierr)

      tot = sum(vmax(1:3, :)) + gd
      if (tot == st_reported) return             ! nothing new; uniform after the reductions
      st_reported = tot
      if (my_id /= io_id) return

      write(6, '(A)') "[PARIO-SUMMARY] cumulative per-file reads (times = max over ranks):"
      do i = 1, n_stat
         if (vmax(1, i) + vmax(2, i) + vmax(3, i) == 0.0d0) cycle
         select case (st_mode(i))
         case (1);   mode = "MPI-IO"
         case (2);   mode = "per-rank"
         case default; mode = "caller"
         end select
         write(6, '("[PARIO-SUMMARY] ",A8," opens=",I4," reads=",I5," declined=",I4, &
                  &" open_s=",F8.3," read_s=",F8.3," close_s=",F7.3," GB=",F8.3,"  ",A)') &
               mode, nint(vmax(1,i)), nint(vmax(2,i)), nint(vmax(3,i)), &
               vmax(4,i), vmax(5,i), vmax(6,i), vsum(i) / 1.0d9, trim(st_name(i))
      end do
      write(6, '("[PARIO-SUMMARY] gate-declined (dims/window, before any open) = ",I0)') gd
      call flush(6)
   end subroutine hydro_par_io_report

end module module_hydro_parallel_io
