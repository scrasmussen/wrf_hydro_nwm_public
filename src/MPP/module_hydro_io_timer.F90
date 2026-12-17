!  Wall-clock breakdown of the gridded output writers.
!
!  Measures where the write phase goes before any of it is parallelised:
!  how much is the gather to rank IO_id, how much is rank IO_id allocating and
!  filling global planes, how much is nf90_put_var itself, and how much is
!  barriers.  Times are taken on every rank but only rank IO_id's are
!  reported, since it is the rank the others end up waiting for.
!
!  A writer brackets itself with iot_begin(file) / iot_end(file).  Shared
!  helpers (w_rst_nc2, write paths used by several files) time into whatever
!  file is currently open, and record nothing when none is, so a helper called
!  from some other writer is not misattributed.
!
!  iot_begin puts an MPI_Barrier in front of the writer and times it as
!  "wait".  Without it, a rank arriving late from compute would show up as
!  gather time on rank IO_id.  Set HYDRO_IO_TIMERS=0 to remove both the
!  barrier and the report.
!
!  Output, one line per file per output time, on rank IO_id:
!     [IOTIME] HYDRO_RST total= 12.345 wait= ... gather= ... put= ... GB= 11.30 put_GB/s= ...

module module_hydro_io_timer

   use mpi
   use module_cpl_land, only: HYDRO_COMM_WORLD
   use module_mpp_land, only: my_id, io_id
   use module_hydro_parallel_io, only: hydro_par_io_report

   implicit none
   private

   integer, parameter, public :: IOT_HYDRO_RST = 1
   integer, parameter, public :: IOT_RESTART   = 2
   integer, parameter, public :: IOT_RTOUT     = 3
   integer, parameter, public :: IOT_LDASOUT   = 4
   integer, parameter         :: IOT_NFILE     = 4

   integer, parameter, public :: IOT_WAIT      = 1  ! entry barrier (load imbalance, not I/O)
   integer, parameter, public :: IOT_DEFINE    = 2  ! create / def_* / enddef / coords / reopen
   integer, parameter, public :: IOT_PACK      = 3  ! local masking + float->int packing
   integer, parameter, public :: IOT_INIT      = 4  ! rank-IO_id allocate + fill of global planes
   integer, parameter, public :: IOT_GATHER    = 5  ! gather of what is actually written
   integer, parameter, public :: IOT_UNUSED    = 6  ! gather of a plane that is never written
   integer, parameter, public :: IOT_PUT       = 7  ! nf90_put_var (+ put helper's local copy)
   integer, parameter, public :: IOT_SYNC      = 8  ! explicit mpp_land_sync barriers
   integer, parameter, public :: IOT_ONED      = 9  ! 1-D reach/lake/basin gather + put
   integer, parameter, public :: IOT_CLOSE     = 10 ! nf90_close (flushes HDF5 buffers)
   integer, parameter         :: IOT_NPHASE    = 10

   character(len=6), parameter :: phase_name(IOT_NPHASE) = &
      [character(len=6) :: "wait", "define", "pack", "init", "gather", &
                           "unused", "put", "sync", "oned", "close"]
   character(len=9), parameter :: file_name(IOT_NFILE) = &
      [character(len=9) :: "HYDRO_RST", "RESTART", "RTOUT", "LDASOUT"]

   real(8), save :: acc(IOT_NPHASE, IOT_NFILE) = 0.0d0
   real(8), save :: t_begin(IOT_NFILE)        = 0.0d0
   real(8), save :: bytes_put(IOT_NFILE)      = 0.0d0
   integer, save :: cur_file = 0

   logical, save :: ready   = .false.
   logical, save :: enabled = .true.

   public :: iot_enabled, iot_now, iot_begin, iot_end, iot_add, iot_add_bytes

contains

   subroutine iot_setup()
      character(len=16) :: envval
      integer :: stat

      if (ready) return
      ready = .true.
      call get_environment_variable("HYDRO_IO_TIMERS", envval, status=stat)
      if (stat == 0) then
         select case (trim(adjustl(envval)))
         case ("0", "off", "OFF", "false", "FALSE", "no", "NO")
            enabled = .false.
         end select
      endif
   end subroutine iot_setup

   logical function iot_enabled()
      if (.not. ready) call iot_setup()
      iot_enabled = enabled
   end function iot_enabled

   real(8) function iot_now()
      iot_now = MPI_Wtime()
   end function iot_now

!-----------------------------------------------------------------------------
!  Must be called by every rank (it contains a barrier).
!-----------------------------------------------------------------------------
   subroutine iot_begin(ifile)
      integer, intent(in) :: ifile
      integer :: ierr
      real(8) :: t0

      ! Every rank passes through here at every output, so it is the natural
      ! collective point for the parallel-read summary. It prints only when
      ! the read statistics changed: the first output reports init.
      call hydro_par_io_report()

      if (.not. iot_enabled()) return
      t0 = MPI_Wtime()
      call MPI_Barrier(HYDRO_COMM_WORLD, ierr)
      acc(:, ifile)     = 0.0d0
      bytes_put(ifile)  = 0.0d0
      acc(IOT_WAIT, ifile) = MPI_Wtime() - t0
      t_begin(ifile)    = MPI_Wtime()
      cur_file          = ifile
   end subroutine iot_begin

!-----------------------------------------------------------------------------
!  Accumulate MPI_Wtime()-t0 into a phase of the file currently being written.
!-----------------------------------------------------------------------------
   subroutine iot_add(iphase, t0)
      integer, intent(in) :: iphase
      real(8), intent(in) :: t0

      if (.not. enabled .or. cur_file == 0) return
      acc(iphase, cur_file) = acc(iphase, cur_file) + (MPI_Wtime() - t0)
   end subroutine iot_add

   subroutine iot_add_bytes(nbytes)
      real(8), intent(in) :: nbytes

      if (.not. enabled .or. cur_file == 0) return
      bytes_put(cur_file) = bytes_put(cur_file) + nbytes
   end subroutine iot_add_bytes

!-----------------------------------------------------------------------------
!  Report and close the bracket.  "total" excludes the entry wait; "other" is
!  total minus the named phases, i.e. whatever was not instrumented.
!-----------------------------------------------------------------------------
   subroutine iot_end(ifile)
      integer, intent(in) :: ifile
      real(8) :: total, named, rate
      character(len=512) :: line
      character(len=32)  :: buf
      integer :: p

      if (.not. enabled) return
      if (cur_file /= ifile) return
      cur_file = 0
      if (my_id /= io_id) return

      total = MPI_Wtime() - t_begin(ifile)
      named = sum(acc(IOT_DEFINE:IOT_NPHASE, ifile))

      write(line, '("[IOTIME] ",A," total=",F9.3)') trim(file_name(ifile)), total
      do p = 1, IOT_NPHASE
         if (acc(p, ifile) > 0.0d0 .or. p == IOT_WAIT) then
            write(buf, '(1X,A,"=",F8.3)') trim(phase_name(p)), acc(p, ifile)
            line = trim(line) // trim(buf)
         endif
      end do
      write(buf, '(1X,"other=",F8.3)') total - named
      line = trim(line) // trim(buf)
      write(buf, '(1X,"GB=",F7.3)') bytes_put(ifile) / 1.0d9
      line = trim(line) // trim(buf)
      if (acc(IOT_PUT, ifile) > 0.0d0) then
         rate = bytes_put(ifile) / 1.0d9 / acc(IOT_PUT, ifile)
         write(buf, '(1X,"put_GB/s=",F7.3)') rate
         line = trim(line) // trim(buf)
      endif
      write(6, '(A)') trim(line)
      call flush(6)
   end subroutine iot_end

end module module_hydro_io_timer
