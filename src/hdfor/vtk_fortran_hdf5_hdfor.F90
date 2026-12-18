!< The HDF5 layer of the VTKHDF format, over HDFor (pure Fortran): no HDF5 library.
module vtk_fortran_hdf5
!< The HDF5 layer of the VTKHDF format, over HDFor (pure Fortran): no HDF5 library.
!<
!< The same module, the same public interface as `vtk_fortran_hdf5.F90` (the C library bound), with every procedure written over
!< HDFor (https://github.com/szaghi/HDFor): files, groups, links, attributes, datasets (fixed or growing, compressed, written by
!< blocks), read back. The FoBiS modes `*-hdfor` build this file and exclude the other.
!<
!< The identifiers of the C library are kept: an identifier is a slot of a table here, the file and the path of an object. A
!< file is open in a slot of its own (`hdf5_file` of HDFor); a group or a dataset is its path in the file; closing one frees its
!< slot. Dimensions are given in the Fortran order (the first one varies fastest), as HDFor takes them.
!<
!< A dataset that grows is declared by HDFor with no limit on its last dimension, its chunks of whole rows (its last Fortran
!< dimension) as many as fit in `chunk_bytes`. With MPI (`comm`) a dataset written by every rank is shared: each rank writes its
!< part, collectively. Values are read in another kind as the HDF5 library converts them (`convert=.true.`: a value that does
!< not fit is an error, where the library clips it).
!<
!< Without `VTKFORTRAN_USE_HDF5` the procedures are stubs returning an error, and `is_hdf5_enabled` is `.false.`.
use, intrinsic :: iso_c_binding
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
#ifdef VTKFORTRAN_USE_HDF5
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, HDF5_UNLIMITED, HDF5_ERROR_UNSUPPORTED
#endif
#ifdef VTKFORTRAN_USE_MPI
use hdfor_mpi, only : mpi_store
use mpi_f08, only : MPI_Comm, MPI_Allgather, MPI_Allreduce, MPI_Comm_size, MPI_Comm_rank, MPI_INTEGER8, MPI_SUM, MPI_MAX
#endif
implicit none
private

public :: is_hdf5_enabled
public :: hid_kind
public :: h5_initialize
public :: h5_file_create
public :: h5_mpi_sum
public :: is_mpi_enabled
public :: h5_file_open
public :: h5_file_flush
public :: h5_file_close
public :: h5_group_create
public :: h5_group_open
public :: h5_group_close
public :: h5_link_exists
public :: h5_link_soft
public :: h5_link_target
public :: h5_object_copy
public :: h5_group_names
public :: h5_attribute_write
public :: h5_attribute_read
public :: h5_attribute_exists
public :: h5_dataset_write_R8P, h5_dataset_write_R4P, h5_dataset_write_I8P, h5_dataset_write_I4P, h5_dataset_write_I2P
public :: h5_dataset_write_I1P
public :: h5_dataset_write_strings
public :: h5_dataset_append_strings
public :: h5_dataset_append_R8P, h5_dataset_append_R4P, h5_dataset_append_I8P, h5_dataset_append_I4P
public :: h5_dataset_append_I2P, h5_dataset_append_I1P
public :: h5_dataset_slab_R8P, h5_dataset_slab_R4P, h5_dataset_slab_I8P, h5_dataset_slab_I4P, h5_dataset_slab_I2P
public :: h5_dataset_slab_I1P
public :: h5_mpi_allgather
public :: h5_mpi_rank
public :: h5_mpi_max
public :: h5_name_invalid
public :: h5_dataset_open
public :: h5_dataset_close
public :: h5_dataset_dims
public :: h5_dataset_chunk
public :: h5_dataset_resize
public :: h5_dataset_info
public :: h5_dataset_read_bytes
public :: h5_dataset_read
public :: h5_deflate_available
public :: h5_parallel_filters_available
public :: DEFAULT_CHUNK_BYTES

integer, parameter :: hid_kind = c_int64_t !< Kind of the identifiers (as `hid_t` of the C library).

#ifdef VTKFORTRAN_USE_HDF5
logical, parameter :: is_hdf5_enabled = .true.  !< The library is built with HDF5 (VTKFORTRAN_USE_HDF5): HDFor here.
#ifdef VTKFORTRAN_USE_MPI
logical, parameter :: is_mpi_enabled = .true.   !< The library is built with MPI (VTKFORTRAN_USE_MPI): parallel HDF5 files.
#else
logical, parameter :: is_mpi_enabled = .false.  !< The library is built with MPI (VTKFORTRAN_USE_MPI): parallel HDF5 files.
#endif
#else
logical, parameter :: is_hdf5_enabled = .false. !< The library is built with HDF5 (VTKFORTRAN_USE_HDF5).
logical, parameter :: is_mpi_enabled = .false.  !< The library is built with MPI (VTKFORTRAN_USE_MPI): parallel HDF5 files.
#endif

integer(I8P), parameter :: DEFAULT_CHUNK_BYTES = 1048576_I8P !< Bytes of a chunk at most (but one row), default.

#ifdef VTKFORTRAN_USE_HDF5
integer,      parameter :: MAX_FILES = 64     !< Files open at once.
integer,      parameter :: KIND_FREE = 0      !< A free slot.
integer,      parameter :: KIND_FILE = 1      !< A file.
integer,      parameter :: KIND_GROUP = 2     !< A group.
integer,      parameter :: KIND_DATASET = 3   !< A dataset.

type :: open_file
  !< A file open.
  type(hdf5_file) :: f                  !< The file.
  logical         :: is_open = .false.  !< The slot is in use.
  logical         :: is_parallel = .false. !< Written by the ranks of a communicator.
  integer(I4P)    :: comm = 0_I4P       !< The communicator (Fortran handle).
endtype open_file

type :: object
  !< An identifier: a file, a group or a dataset.
  integer                       :: kind = KIND_FREE !< What it is.
  integer                       :: file = 0         !< The slot of its file.
  character(len=:), allocatable :: path             !< Its path in the file.
endtype object

type(open_file), target, save :: files(MAX_FILES) !< The files open.
type(object), allocatable, save :: objects(:)     !< The identifiers given.
#endif

interface h5_attribute_write
  !< Write an attribute: a string, or a rank-1 array of `I4P`, `I8P` or `R8P` values.
  module procedure h5_attribute_write_string, h5_attribute_write_I4P, h5_attribute_write_I8P, h5_attribute_write_R8P
endinterface h5_attribute_write

interface h5_attribute_read
  !< Read an attribute: a string, or a rank-1 array of `I8P` or `R8P` values (converted from the stored type).
  module procedure h5_attribute_read_string, h5_attribute_read_I8P, h5_attribute_read_R8P
endinterface h5_attribute_read

interface h5_dataset_read
  !< Read the values of a dataset, converted to the kind of the output.
  module procedure h5_dataset_read_R8P, h5_dataset_read_R4P, h5_dataset_read_I8P, h5_dataset_read_I4P, &
                   h5_dataset_read_I2P, h5_dataset_read_I1P
endinterface h5_dataset_read

contains
  function h5_initialize() result(error)
  !< Nothing to start: HDFor has no library state. An error without HDF5 (`VTKFORTRAN_USE_HDF5`).
  integer(I4P) :: error !< Error status.

  error = 1_I4P
#ifdef VTKFORTRAN_USE_HDF5
  error = 0_I4P
#endif
  endfunction h5_initialize

  ! files, groups and links

  function h5_file_create(filename, file_id, comm) result(error)
  !< Create a file (an existing one is overwritten); with `comm` (a Fortran MPI communicator) a parallel file, created by every
  !< rank of it (the library built with MPI, `VTKFORTRAN_USE_MPI`).
  character(*),          intent(in)           :: filename !< File name.
  integer(hid_kind),     intent(out)          :: file_id  !< File identifier.
  integer(I4P),          intent(in), optional :: comm     !< MPI communicator (Fortran handle, `MPI_Comm%MPI_VAL`).
  integer(I4P)                                :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                            :: e        !< Error of HDFor.
  integer                                     :: s        !< Slot of the file.

  error = 1_I4P
  file_id = -1_hid_kind
  if (present(comm) .and. .not.is_mpi_enabled) return
  s = free_file()
  if (s == 0) return
  if (present(comm)) then
#ifdef VTKFORTRAN_USE_MPI
    call files(s)%f%create(trim(filename), e, store=mpi_store(comm))
#endif
    files(s)%is_parallel = .true.
    files(s)%comm = comm
  else
    call files(s)%f%create(trim(filename), e)
    files(s)%is_parallel = .false.
  endif
  if (e%failed()) return
  files(s)%is_open = .true.
  file_id = new_object(KIND_FILE, s, '/')
  error = 0_I4P
#else
  file_id = -1_hid_kind
  error = 1_I4P
  if (present(comm)) error = 1_I4P
#endif
  endfunction h5_file_create

  function h5_file_open(filename, file_id, readwrite, comm) result(error)
  !< Open an existing file, read-only or (`readwrite=.true.`) for reading and writing; with `comm` (a Fortran MPI
  !< communicator) as a parallel file, opened by every rank of it (as `h5_file_create`).
  character(*),          intent(in)           :: filename  !< File name.
  integer(hid_kind),     intent(out)          :: file_id   !< File identifier.
  logical,               intent(in), optional :: readwrite !< Open for writing too.
  integer(I4P),          intent(in), optional :: comm      !< MPI communicator (Fortran handle).
  integer(I4P)                                :: error     !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                            :: e         !< Error of HDFor.
  integer                                     :: s         !< Slot of the file.

  error = 1_I4P
  file_id = -1_hid_kind
  if (present(comm) .and. .not.is_mpi_enabled) return
  s = free_file()
  if (s == 0) return
  if (present(comm)) then
#ifdef VTKFORTRAN_USE_MPI
    if (is_true(readwrite)) then
      call files(s)%f%open(trim(filename), e, action='readwrite', store=mpi_store(comm))
    else
      call files(s)%f%open(trim(filename), e)
    endif
#endif
    files(s)%is_parallel = is_true(readwrite)
    files(s)%comm = comm
  elseif (is_true(readwrite)) then
    call files(s)%f%open(trim(filename), e, action='readwrite')
  else
    call files(s)%f%open(trim(filename), e)
  endif
  if (e%failed()) return
  files(s)%is_open = .true.
  file_id = new_object(KIND_FILE, s, '/')
  error = 0_I4P
#else
  file_id = -1_hid_kind
  error = 1_I4P
  if (present(readwrite) .or. present(comm)) error = 1_I4P
#endif
  endfunction h5_file_open

  function h5_file_flush(file_id) result(error)
  !< Make what was written so far readable.
  integer(hid_kind), intent(in) :: file_id !< File identifier.
  integer(I4P)                  :: error   !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)              :: e       !< Error of HDFor.
  integer                       :: s       !< Slot of the file.

  error = 1_I4P
  s = file_of(file_id)
  if (s == 0) return
  call files(s)%f%flush(e)
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P + 0_I4P * int(file_id, I4P)
#endif
  endfunction h5_file_flush

  function h5_file_close(file_id) result(error)
  !< Close a file; the identifiers of its groups and datasets still open are freed.
  integer(hid_kind), intent(inout) :: file_id !< File identifier, -1 once closed.
  integer(I4P)                     :: error   !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                 :: e       !< Error of HDFor.
  integer                          :: s       !< Slot of the file.
  integer                          :: i       !< Counter.

  error = 1_I4P
  s = file_of(file_id)
  if (s > 0) then
    call files(s)%f%close(e)
    if (.not.e%failed()) error = 0_I4P
    files(s)%is_open = .false.
    files(s)%is_parallel = .false.
    do i=1, size(objects)
      if (objects(i)%file == s) call free_object(int(i, hid_kind))
    enddo
  endif
#else
  error = 1_I4P
#endif
  file_id = -1_hid_kind
  endfunction h5_file_close

  function h5_group_create(loc_id, name, group_id, track_order) result(error)
  !< Create a group; with `track_order=.true.` the creation order of its links is kept (VTKHDF assemblies).
  integer(hid_kind), intent(in)           :: loc_id      !< Parent (file or group).
  character(*),      intent(in)           :: name        !< Group name.
  integer(hid_kind), intent(out)          :: group_id    !< Group identifier.
  logical,           intent(in), optional :: track_order !< Track the creation order of the links.
  integer(I4P)                            :: error       !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                        :: e           !< Error of HDFor.
  character(len=:), allocatable           :: path        !< Path of the group.
  integer                                 :: s           !< Slot of the file.

  error = 1_I4P
  group_id = -1_hid_kind
  if (.not.resolve(loc_id, name, s, path)) return
  if (files(s)%f%has(path)) return ! the library refuses a group that exists
  if (present(track_order)) then
    call files(s)%f%create_group(path, e, track_order=track_order)
  else
    call files(s)%f%create_group(path, e)
  endif
  if (e%failed()) return
  group_id = new_object(KIND_GROUP, s, path)
  error = 0_I4P
#else
  error = 1_I4P
  group_id = -1_hid_kind
  if (present(track_order)) error = 1_I4P
#endif
  endfunction h5_group_create

  function h5_group_open(loc_id, name, group_id) result(error)
  !< Open a group.
  integer(hid_kind), intent(in)  :: loc_id   !< Parent (file or group).
  character(*),      intent(in)  :: name     !< Group name (or path).
  integer(hid_kind), intent(out) :: group_id !< Group identifier.
  integer(I4P)                   :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  character(len=:), allocatable  :: path     !< Path of the group.
  integer                        :: s        !< Slot of the file.

  error = 1_I4P
  group_id = -1_hid_kind
  if (.not.resolve(loc_id, name, s, path)) return
  if (.not.is_group(s, path)) return
  group_id = new_object(KIND_GROUP, s, path)
  error = 0_I4P
#else
  error = 1_I4P
  group_id = -1_hid_kind
#endif
  endfunction h5_group_open

  function h5_group_close(group_id) result(error)
  !< Close a group.
  integer(hid_kind), intent(inout) :: group_id !< Group identifier, -1 once closed.
  integer(I4P)                     :: error    !< Error status.

  error = 1_I4P
#ifdef VTKFORTRAN_USE_HDF5
  if (is_object(group_id, KIND_GROUP)) then
    call free_object(group_id)
    error = 0_I4P
  endif
#endif
  group_id = -1_hid_kind
  endfunction h5_group_close

  function h5_link_exists(loc_id, name) result(exists)
  !< Return true if the link (group or dataset) `name` exists in `loc_id`.
  integer(hid_kind), intent(in) :: loc_id !< Parent (file or group).
  character(*),      intent(in) :: name   !< Link name.
  logical                       :: exists !< True if the link exists.
#ifdef VTKFORTRAN_USE_HDF5
  character(len=:), allocatable :: path   !< Path of the link.
  integer                       :: s      !< Slot of the file.

  exists = .false.
  if (.not.resolve(loc_id, name, s, path)) return
  exists = files(s)%f%has(path)
#else
  exists = .false.
#endif
  endfunction h5_link_exists

  function h5_link_soft(target, loc_id, name) result(error)
  !< Create the soft (symbolic) link `name` in `loc_id`, pointing to the path `target`.
  character(*),      intent(in) :: target !< Path of the linked object.
  integer(hid_kind), intent(in) :: loc_id !< Group of the link.
  character(*),      intent(in) :: name   !< Link name.
  integer(I4P)                  :: error  !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)              :: e      !< Error of HDFor.
  character(len=:), allocatable :: path   !< Path of the link.
  integer                       :: s      !< Slot of the file.

  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) return
  call files(s)%f%link(path, trim(target), e)
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
#endif
  endfunction h5_link_soft

  function h5_link_target(loc_id, name, target) result(error)
  !< Return the path a soft (symbolic) link `name` of `loc_id` points to; an error (`target` empty) for a hard link (a
  !< group or dataset) or a missing one.
  integer(hid_kind),             intent(in)  :: loc_id !< Group of the link.
  character(*),                  intent(in)  :: name   !< Link name.
  character(len=:), allocatable, intent(out) :: target !< Path of the linked object.
  integer(I4P)                               :: error  !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                           :: e      !< Error of HDFor.
  character(len=:), allocatable              :: path   !< Path of the link.
  integer                                    :: s      !< Slot of the file.

  target = ''
  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) return
  call files(s)%f%link_target(path, target, e)
  if (e%failed()) then
    target = ''
  elseif (len(target) > 0) then
    error = 0_I4P
  endif
#else
  target = ''
  error = 1_I4P
#endif
  endfunction h5_link_target

  function h5_object_copy(src_loc, src_name, dst_loc, dst_name) result(error)
  !< Copy the object (group or dataset, with all it holds) `src_name` of `src_loc` to `dst_name` of `dst_loc`, in the same
  !< or another file.
  integer(hid_kind), intent(in) :: src_loc  !< Source file or group.
  character(*),      intent(in) :: src_name !< Source object.
  integer(hid_kind), intent(in) :: dst_loc  !< Destination file or group.
  character(*),      intent(in) :: dst_name !< Destination name.
  integer(I4P)                  :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)              :: e        !< Error of HDFor.
  character(len=:), allocatable :: from, to !< Paths of the source and of the copy.
  integer                       :: s, d     !< Slots of the files.

  error = 1_I4P
  if (.not.resolve(src_loc, src_name, s, from)) return
  if (.not.resolve(dst_loc, dst_name, d, to)) return
  if (s == d) then
    call files(d)%f%copy(from, to, e)
  else
    call files(d)%f%copy(from, to, e, from=files(s)%f)
  endif
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
#endif
  endfunction h5_object_copy

  function h5_group_names(loc_id, group, names) result(error)
  !< Return the names of the members (links) of the group `group` of `loc_id`, in their creation order when the group
  !< keeps it (the groups VTKFortran and VTK write), otherwise in the order of their names; each one followed by a NUL
  !< character (`achar(0)`); empty if the group has none.
  integer(hid_kind),             intent(in)  :: loc_id !< Parent (file or group).
  character(*),                  intent(in)  :: group  !< Group name (or path).
  character(len=:), allocatable, intent(out) :: names  !< Names, each followed by NUL.
  integer(I4P)                               :: error  !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                           :: e      !< Error of HDFor.
  character(len=:), allocatable              :: path   !< Path of the group.
  character(len=:), allocatable              :: list(:) !< The names.
  integer                                    :: s      !< Slot of the file.
  integer                                    :: m      !< Counter.

  names = ''
  error = 1_I4P
  if (.not.resolve(loc_id, group, s, path)) return
  if (.not.files(s)%f%has(path)) return
  call files(s)%f%names(path, list, e, order='creation')
  if (e%code == HDF5_ERROR_UNSUPPORTED) call files(s)%f%names(path, list, e) ! a group that does not keep the order
  if (e%failed()) return
  do m=1, size(list)
    names = names//trim(list(m))//achar(0)
  enddo
  error = 0_I4P
#else
  names = ''
  error = 1_I4P
#endif
  endfunction h5_group_names

  ! attributes

  function h5_attribute_exists(loc_id, name) result(exists)
  !< Return true if the attribute `name` of the object `loc_id` exists.
  integer(hid_kind), intent(in) :: loc_id !< Object (file, group or dataset).
  character(*),      intent(in) :: name   !< Attribute name.
  logical                       :: exists !< True if the attribute exists.
#ifdef VTKFORTRAN_USE_HDF5
  integer                       :: s      !< Slot of the file.

  exists = .false.
  s = file_of(loc_id)
  if (s == 0) return
  exists = files(s)%f%has(objects(loc_id)%path, attribute=trim(name))
#else
  exists = .false.
#endif
  endfunction h5_attribute_exists

  function h5_attribute_write_string(loc_id, name, value, variable_length) result(error)
  !< Write a string attribute: fixed length, the length of the value, as VTK writes `Type`; or, with `variable_length`, a
  !< variable-length string (as h5py writes a `str`). One that exists is replaced.
  integer(hid_kind), intent(in)           :: loc_id          !< Object (file, group or dataset).
  character(*),      intent(in)           :: name            !< Attribute name.
  character(*),      intent(in)           :: value           !< Attribute value.
  logical,           intent(in), optional :: variable_length !< A variable-length string (default false).
  integer(I4P)                            :: error           !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                        :: e               !< Error of HDFor.
  integer                                 :: s               !< Slot of the file.

  error = 1_I4P
  s = replaced_attribute(loc_id, name)
  if (s == 0) return
  if (len(value) == 0) then ! the library writes no string of no characters: one NUL
    call files(s)%f%write(objects(loc_id)%path, achar(0), e, attribute=trim(name), variable=is_true(variable_length))
  else
    call files(s)%f%write(objects(loc_id)%path, value, e, attribute=trim(name), variable=is_true(variable_length))
  endif
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
  if (present(variable_length)) error = 1_I4P
#endif
  endfunction h5_attribute_write_string

  function h5_attribute_write_I4P(loc_id, name, value) result(error)
  !< Write a rank-1 attribute of `I4P` values.
  integer(hid_kind), intent(in)         :: loc_id   !< Object (file, group or dataset).
  character(*),      intent(in)         :: name     !< Attribute name.
  integer(I4P),      intent(in), target :: value(:) !< Attribute values.
  integer(I4P)                          :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                      :: e        !< Error of HDFor.
  integer                               :: s        !< Slot of the file.

  error = 1_I4P
  s = replaced_attribute(loc_id, name)
  if (s == 0) return
  call files(s)%f%write(objects(loc_id)%path, value, e, attribute=trim(name))
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
#endif
  endfunction h5_attribute_write_I4P

  function h5_attribute_write_I8P(loc_id, name, value) result(error)
  !< Write a rank-1 attribute of `I8P` values.
  integer(hid_kind), intent(in)         :: loc_id   !< Object (file, group or dataset).
  character(*),      intent(in)         :: name     !< Attribute name.
  integer(I8P),      intent(in), target :: value(:) !< Attribute values.
  integer(I4P)                          :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                      :: e        !< Error of HDFor.
  integer                               :: s        !< Slot of the file.

  error = 1_I4P
  s = replaced_attribute(loc_id, name)
  if (s == 0) return
  call files(s)%f%write(objects(loc_id)%path, value, e, attribute=trim(name))
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
#endif
  endfunction h5_attribute_write_I8P

  function h5_attribute_write_R8P(loc_id, name, value) result(error)
  !< Write a rank-1 attribute of `R8P` values.
  integer(hid_kind), intent(in)         :: loc_id   !< Object (file, group or dataset).
  character(*),      intent(in)         :: name     !< Attribute name.
  real(R8P),         intent(in), target :: value(:) !< Attribute values.
  integer(I4P)                          :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                      :: e        !< Error of HDFor.
  integer                               :: s        !< Slot of the file.

  error = 1_I4P
  s = replaced_attribute(loc_id, name)
  if (s == 0) return
  call files(s)%f%write(objects(loc_id)%path, value, e, attribute=trim(name))
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
#endif
  endfunction h5_attribute_write_R8P

  function h5_attribute_read_string(loc_id, name, value) result(error)
  !< Read a string attribute: fixed length (trailing NULs dropped) or variable length (the first string of an array of them),
  !< ASCII or UTF-8.
  integer(hid_kind),             intent(in)  :: loc_id !< Object (file, group or dataset).
  character(*),                  intent(in)  :: name   !< Attribute name.
  character(len=:), allocatable, intent(out) :: value  !< Attribute value.
  integer(I4P)                               :: error  !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                           :: e      !< Error of HDFor.
  character(len=:), allocatable              :: list(:) !< Strings of an array.
  integer(I8P), allocatable                  :: dims(:) !< Its shape.
  integer                                    :: s      !< Slot of the file.

  error = 1_I4P
  value = ''
  s = file_of(loc_id)
  if (s == 0) return
  call files(s)%f%dims(objects(loc_id)%path, dims, e, attribute=trim(name))
  if (e%failed()) return
  if (size(dims) == 0) then
    call files(s)%f%read_allocatable(objects(loc_id)%path, value, e, attribute=trim(name))
  else
    call files(s)%f%read_allocatable(objects(loc_id)%path, list, e, attribute=trim(name))
    if (.not.e%failed() .and. size(list) > 0) value = list(1)
  endif
  if (e%failed()) then
    value = ''
    return
  endif
  value = without_nul(value)
  error = 0_I4P
#else
  error = 1_I4P
  value = ''
#endif
  endfunction h5_attribute_read_string

  function h5_attribute_read_I8P(loc_id, name, value) result(error)
  !< Read a numeric attribute as `I8P` values.
  integer(hid_kind),         intent(in)  :: loc_id   !< Object (file, group or dataset).
  character(*),              intent(in)  :: name     !< Attribute name.
  integer(I8P), allocatable, intent(out) :: value(:) !< Attribute values.
  integer(I4P)                           :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                       :: e        !< Error of HDFor.
  integer(I8P), allocatable              :: dims(:)  !< Its shape.
  integer(I8P)                           :: one      !< A scalar.
  integer                                :: s        !< Slot of the file.

  error = 1_I4P
  s = file_of(loc_id)
  if (s == 0) then
    allocate(value(0))
    return
  endif
  call files(s)%f%dims(objects(loc_id)%path, dims, e, attribute=trim(name))
  if (.not.e%failed()) then
    if (size(dims) == 0) then
      call files(s)%f%read(objects(loc_id)%path, one, e, attribute=trim(name), convert=.true.)
      value = [one]
    else
      call files(s)%f%read_allocatable(objects(loc_id)%path, value, e, attribute=trim(name), convert=.true.)
    endif
  endif
  if (.not.allocated(value)) allocate(value(0))
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
  allocate(value(0))
#endif
  endfunction h5_attribute_read_I8P

  function h5_attribute_read_R8P(loc_id, name, value) result(error)
  !< Read a numeric attribute as `R8P` values.
  integer(hid_kind),      intent(in)  :: loc_id   !< Object (file, group or dataset).
  character(*),           intent(in)  :: name     !< Attribute name.
  real(R8P), allocatable, intent(out) :: value(:) !< Attribute values.
  integer(I4P)                        :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                    :: e        !< Error of HDFor.
  integer(I8P), allocatable           :: dims(:)  !< Its shape.
  real(R8P)                           :: one      !< A scalar.
  integer                             :: s        !< Slot of the file.

  error = 1_I4P
  s = file_of(loc_id)
  if (s == 0) then
    allocate(value(0))
    return
  endif
  call files(s)%f%dims(objects(loc_id)%path, dims, e, attribute=trim(name))
  if (.not.e%failed()) then
    if (size(dims) == 0) then
      call files(s)%f%read(objects(loc_id)%path, one, e, attribute=trim(name), convert=.true.)
      value = [one]
    else
      call files(s)%f%read_allocatable(objects(loc_id)%path, value, e, attribute=trim(name), convert=.true.)
    endif
  endif
  if (.not.allocated(value)) allocate(value(0))
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
  allocate(value(0))
#endif
  endfunction h5_attribute_read_R8P

  ! what the library has

  function h5_deflate_available() result(available)
  !< Return true if deflated datasets can be written: HDFor compresses in Fortran, always.
  logical :: available !< True if the deflate filter is available.

  available = is_hdf5_enabled
  endfunction h5_deflate_available

  function h5_parallel_filters_available() result(available)
  !< Return true if the ranks of a communicator can write deflated datasets: not yet with HDFor (a shared dataset is not
  !< compressed).
  logical :: available !< True if deflated datasets can be written from the ranks.

  available = .false.
  endfunction h5_parallel_filters_available

  ! datasets

  function h5_dataset_open(loc_id, name, dset_id) result(error)
  !< Open a dataset (e.g. to write attributes on it).
  integer(hid_kind), intent(in)  :: loc_id  !< Parent (file or group).
  character(*),      intent(in)  :: name    !< Dataset name (or path).
  integer(hid_kind), intent(out) :: dset_id !< Dataset identifier.
  integer(I4P)                   :: error   !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  character(len=:), allocatable  :: path    !< Path of the dataset.
  integer                        :: s       !< Slot of the file.

  error = 1_I4P
  dset_id = -1_hid_kind
  if (.not.resolve(loc_id, name, s, path)) return
  if (.not.files(s)%f%has(path) .or. is_group(s, path)) return
  dset_id = new_object(KIND_DATASET, s, path)
  error = 0_I4P
#else
  error = 1_I4P
  dset_id = -1_hid_kind
#endif
  endfunction h5_dataset_open

  function h5_dataset_close(dset_id) result(error)
  !< Close a dataset.
  integer(hid_kind), intent(inout) :: dset_id !< Dataset identifier, -1 once closed.
  integer(I4P)                     :: error   !< Error status.

  error = 1_I4P
#ifdef VTKFORTRAN_USE_HDF5
  if (is_object(dset_id, KIND_DATASET)) then
    call free_object(dset_id)
    error = 0_I4P
  endif
#endif
  dset_id = -1_hid_kind
  endfunction h5_dataset_close

  function h5_dataset_dims(loc_id, name, dims) result(error)
  !< Return the shape of a dataset, in Fortran order (the first dimension varies fastest).
  integer(hid_kind),         intent(in)  :: loc_id  !< Parent (file or group).
  character(*),              intent(in)  :: name    !< Dataset name (or path).
  integer(I8P), allocatable, intent(out) :: dims(:) !< Shape, Fortran order.
  integer(I4P)                           :: error   !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                       :: e       !< Error of HDFor.
  character(len=:), allocatable          :: path    !< Path of the dataset.
  integer                                :: s       !< Slot of the file.

  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) then
    allocate(dims(0))
    return
  endif
  call files(s)%f%dims(path, dims, e)
  if (.not.allocated(dims)) allocate(dims(0))
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
  allocate(dims(0))
#endif
  endfunction h5_dataset_dims

  function h5_dataset_chunk(loc_id, name, chunk) result(error)
  !< Return the chunk shape of a dataset, in Fortran order; empty for a dataset that is not chunked.
  integer(hid_kind),         intent(in)  :: loc_id   !< Parent (file or group).
  character(*),              intent(in)  :: name     !< Dataset name (or path).
  integer(I8P), allocatable, intent(out) :: chunk(:) !< Chunk shape, Fortran order.
  integer(I4P)                           :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                       :: e        !< Error of HDFor.
  character(len=:), allocatable          :: path     !< Path of the dataset.
  integer                                :: s        !< Slot of the file.

  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) then
    allocate(chunk(0))
    return
  endif
  call files(s)%f%chunk_dims(path, chunk, e)
  if (.not.allocated(chunk)) allocate(chunk(0))
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
  allocate(chunk(0))
#endif
  endfunction h5_dataset_chunk

  function h5_dataset_info(loc_id, name, data_type, dims) result(error)
  !< Return the VTK type of a dataset (Float64, Float32, Int64, ..., UInt8; String for a string dataset, fixed or variable
  !< length) and its shape (Fortran order).
  integer(hid_kind),             intent(in)  :: loc_id    !< Parent (file or group).
  character(*),                  intent(in)  :: name      !< Dataset name (or path).
  character(len=:), allocatable, intent(out) :: data_type !< VTK type, empty if not a numeric type.
  integer(I8P),     allocatable, intent(out) :: dims(:)   !< Shape, Fortran order.
  integer(I4P)                               :: error     !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                           :: e         !< Error of HDFor.
  character(len=:), allocatable              :: path      !< Path of the dataset.
  integer                                    :: s         !< Slot of the file.

  data_type = ''
  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) then
    allocate(dims(0))
    return
  endif
  call files(s)%f%dims(path, dims, e)
  if (.not.allocated(dims)) allocate(dims(0))
  if (e%failed()) return
  data_type = vtk_type(files(s)%f%kind_of(path, e))
  if (.not.e%failed()) error = 0_I4P
#else
  data_type = ''
  allocate(dims(0))
  error = 1_I4P
#endif
  endfunction h5_dataset_info

  function h5_dataset_read_bytes(loc_id, name, first, count, bytes) result(error)
  !< Read the slice `first+1 ... first+count` of the last Fortran dimension of a numeric dataset, all of its other dimensions,
  !< as the bytes of its values in the kind of the file (see `h5_dataset_info`); of a string dataset (fixed or variable
  !< length), the bytes of its strings, each one followed by a NUL (VTK's String).
  integer(hid_kind),         intent(in)  :: loc_id   !< Parent (file or group).
  character(*),              intent(in)  :: name     !< Dataset name (or path).
  integer(I8P),              intent(in)  :: first    !< Values (rows) skipped along the last dimension.
  integer(I8P),              intent(in)  :: count    !< Values (rows) read along the last dimension.
  integer(I1P), allocatable, intent(out) :: bytes(:) !< Bytes of the values.
  integer(I4P)                           :: error    !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                       :: e        !< Error of HDFor.
  character(len=:), allocatable          :: path     !< Path of the dataset.
  character(len=:), allocatable          :: texts(:) !< Strings read.
  character(16)                          :: kind_    !< Its kind.
  integer(I8P), allocatable              :: dims(:)  !< Its shape.
  integer(I8P)                           :: n, k     !< Strings, counter.
  integer                                :: s        !< Slot of the file.

  allocate(bytes(0))
  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) return
  call files(s)%f%dims(path, dims, e)
  if (e%failed()) return
  if (size(dims) == 0) return
  if (first < 0_I8P .or. count < 0_I8P .or. first + count > dims(size(dims))) return
  kind_ = files(s)%f%kind_of(path, e)
  if (e%failed()) return
  dims(size(dims)) = count
  if (product(dims) == 0_I8P) then
    error = 0_I4P
    return
  endif
  select case(trim(kind_))
  case('R8P') ; error = bytes_R8P(files(s)%f, path, dims, first, bytes)
  case('R4P') ; error = bytes_R4P(files(s)%f, path, dims, first, bytes)
  case('I8P') ; error = bytes_I8P(files(s)%f, path, dims, first, bytes)
  case('I4P') ; error = bytes_I4P(files(s)%f, path, dims, first, bytes)
  case('I2P') ; error = bytes_I2P(files(s)%f, path, dims, first, bytes)
  case('I1P') ; error = bytes_I1P(files(s)%f, path, dims, first, bytes)
  ! unsigned integers (HDFor#4 D6): read into the next wider kind, then the bytes of their own width (little-endian)
  case('U1P') ; error = bytes_I2P(files(s)%f, path, dims, first, bytes) ; if (error == 0_I4P) bytes = narrowed(bytes, 2, 1)
  case('U2P') ; error = bytes_I4P(files(s)%f, path, dims, first, bytes) ; if (error == 0_I4P) bytes = narrowed(bytes, 4, 2)
  case('U4P') ; error = bytes_I8P(files(s)%f, path, dims, first, bytes) ; if (error == 0_I4P) bytes = narrowed(bytes, 8, 4)
  case('U8P') ; error = bytes_I8P(files(s)%f, path, dims, first, bytes) ! a value above huge(I8P) is an error
  case('text')
    call files(s)%f%read_allocatable(path, texts, e)
    if (e%failed()) return
    n = product(dims(1:size(dims)-1))
    do k=first * n + 1_I8P, (first + count) * n
      bytes = [bytes, transfer(without_nul(trim(texts(k))), [0_I1P]), 0_I1P]
    enddo
    error = 0_I4P
  case default ! a kind HDFor does not read
    return
  endselect
#else
  allocate(bytes(0))
  error = 1_I4P
#endif
  endfunction h5_dataset_read_bytes

  function h5_dataset_resize(loc_id, name, n) result(error)
  !< Resize a growing dataset along its last Fortran dimension to `n`: values past it are dropped, the other dimensions are
  !< kept.
  integer(hid_kind), intent(in) :: loc_id  !< Parent (file or group).
  character(*),      intent(in) :: name    !< Dataset name (or path).
  integer(I8P),      intent(in) :: n       !< New size of the last dimension.
  integer(I4P)                  :: error   !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)              :: e       !< Error of HDFor.
  type(hdf5_dataset)            :: d       !< The dataset.
  character(len=:), allocatable :: path    !< Path of the dataset.
  integer(I8P), allocatable     :: dims(:) !< Its shape.
  integer                       :: s       !< Slot of the file.

  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) return
  call files(s)%f%dims(path, dims, e)
  if (e%failed() .or. size(dims) == 0) return
  if (dims(size(dims)) == n) then
    error = 0_I4P
    return
  endif
  dims(size(dims)) = n
  d = files(s)%f%dataset(path, e)
  if (.not.e%failed()) call files(s)%f%extend(d, dims, e)
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
#endif
  endfunction h5_dataset_resize

  ! datasets of every kind: thin front ends of the workers of each kind

  function h5_dataset_write_R8P(loc_id, name, x, dims, appendable, deflate, comm, chunk_bytes) result(error)
  !< Create a dataset of `R8P` values, shape `dims` in Fortran order.
  integer(hid_kind), intent(in)           :: loc_id     !< Parent (file or group).
  character(*),      intent(in)           :: name       !< Dataset name.
  real(R8P),         intent(in), target   :: x(*)       !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:)    !< Shape, Fortran order.
  logical,           intent(in), optional :: appendable !< Chunked, unlimited along the last dimension.
  integer(I4P),      intent(in), optional :: deflate    !< Deflate level (1-9), implies chunking.
  integer(I4P),      intent(in), optional :: comm       !< MPI communicator: every rank writes its rows (appendable, collective).
  integer(I8P),      intent(in), optional :: chunk_bytes !< Bytes of a chunk at most (default 1 MiB), at least 1.
  integer(I4P)                            :: error      !< Error status.

#ifdef VTKFORTRAN_USE_HDF5
  error = write_R8P(loc_id, name, x, dims, appendable, deflate, .false., comm, chunk_bytes)
#else
  error = 1_I4P
#endif
  endfunction h5_dataset_write_R8P

  function h5_dataset_write_R4P(loc_id, name, x, dims, appendable, deflate, comm, chunk_bytes) result(error)
  !< Create a dataset of `R4P` values, shape `dims` in Fortran order.
  integer(hid_kind), intent(in)           :: loc_id     !< Parent (file or group).
  character(*),      intent(in)           :: name       !< Dataset name.
  real(R4P),         intent(in), target   :: x(*)       !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:)    !< Shape, Fortran order.
  logical,           intent(in), optional :: appendable !< Chunked, unlimited along the last dimension.
  integer(I4P),      intent(in), optional :: deflate    !< Deflate level (1-9), implies chunking.
  integer(I4P),      intent(in), optional :: comm       !< MPI communicator: every rank writes its rows (appendable, collective).
  integer(I8P),      intent(in), optional :: chunk_bytes !< Bytes of a chunk at most (default 1 MiB), at least 1.
  integer(I4P)                            :: error      !< Error status.

#ifdef VTKFORTRAN_USE_HDF5
  error = write_R4P(loc_id, name, x, dims, appendable, deflate, .false., comm, chunk_bytes)
#else
  error = 1_I4P
#endif
  endfunction h5_dataset_write_R4P

#define FRONT_WRITE h5_dataset_write_I8P
#define WORKER_WRITE write_I8P
#define VARTYPE integer(I8P)
#include "vtk_fortran_hdf5_hdfor_front.INC"
#define FRONT_WRITE h5_dataset_write_I4P
#define WORKER_WRITE write_I4P
#define VARTYPE integer(I4P)
#include "vtk_fortran_hdf5_hdfor_front.INC"
#define FRONT_WRITE h5_dataset_write_I2P
#define WORKER_WRITE write_I2P
#define VARTYPE integer(I2P)
#include "vtk_fortran_hdf5_hdfor_front.INC"
#define FRONT_WRITE h5_dataset_write_I1P
#define WORKER_WRITE write_I1P
#define VARTYPE integer(I1P)
#include "vtk_fortran_hdf5_hdfor_front.INC"

  function h5_dataset_write_strings(loc_id, name, x, appendable, chunk_bytes) result(error)
  !< Create a dataset of variable-length strings (trailing blanks dropped), as vtkHDFWriter writes a vtkStringArray; with
  !< `appendable`, one that grows (`h5_dataset_append_strings`).
  integer(hid_kind), intent(in)           :: loc_id      !< Parent (file or group).
  character(*),      intent(in)           :: name        !< Dataset name.
  character(*),      intent(in)           :: x(:)        !< Strings.
  logical,           intent(in), optional :: appendable  !< Chunked, unlimited.
  integer(I8P),      intent(in), optional :: chunk_bytes !< Bytes of a chunk at most (default 1 MiB), at least 1.
  integer(I4P)                            :: error       !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                        :: e           !< Error of HDFor.
  type(hdf5_dataset)                      :: d           !< The dataset.
  character(len=:), allocatable           :: path        !< Path of the dataset.
  integer(I8P)                            :: rows        !< Strings of a chunk.
  integer                                 :: s           !< Slot of the file.

  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) return
  if (is_true(appendable)) then
    rows = 1_I8P
    if (present(chunk_bytes)) rows = chunk_bytes
    if (.not.present(chunk_bytes)) rows = DEFAULT_CHUNK_BYTES
    rows = max(1_I8P, min(max(1_I8P, size(x, kind=I8P)), rows / 16_I8P)) ! a string is 16 bytes in the file
    call files(s)%f%declare(path, ' ', [0_I8P], e, max_dims=[HDF5_UNLIMITED], variable=.true., chunk_dims=[rows])
    d = files(s)%f%dataset(path, e)
    if (.not.e%failed() .and. size(x) > 0) call files(s)%f%append(d, x, e)
  else
    call files(s)%f%write(path, x, e, variable=.true.)
  endif
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
  if (present(appendable) .or. present(chunk_bytes)) error = 1_I4P
#endif
  endfunction h5_dataset_write_strings

  function h5_dataset_append_strings(loc_id, name, x) result(error)
  !< Append variable-length strings (trailing blanks dropped) to a growing string dataset of `h5_dataset_write_strings`.
  integer(hid_kind), intent(in) :: loc_id !< Parent (file or group).
  character(*),      intent(in) :: name   !< Dataset name.
  character(*),      intent(in) :: x(:)   !< Strings appended.
  integer(I4P)                  :: error  !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)              :: e      !< Error of HDFor.
  type(hdf5_dataset)            :: d      !< The dataset.
  character(len=:), allocatable :: path   !< Path of the dataset.
  integer                       :: s      !< Slot of the file.

  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) return
  d = files(s)%f%dataset(path, e)
  if (.not.e%failed() .and. size(x) > 0) call files(s)%f%append(d, x, e)
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
#endif
  endfunction h5_dataset_append_strings

#define FRONT_SLAB h5_dataset_slab_R8P
#define WORKER_SLAB slab_R8P
#define VARTYPE real(R8P)
#define IS_REAL
#include "vtk_fortran_hdf5_hdfor_slab.INC"
#define FRONT_SLAB h5_dataset_slab_R4P
#define WORKER_SLAB slab_R4P
#define VARTYPE real(R4P)
#define IS_REAL
#include "vtk_fortran_hdf5_hdfor_slab.INC"
#define FRONT_SLAB h5_dataset_slab_I8P
#define WORKER_SLAB slab_I8P
#define VARTYPE integer(I8P)
#include "vtk_fortran_hdf5_hdfor_slab.INC"
#define FRONT_SLAB h5_dataset_slab_I4P
#define WORKER_SLAB slab_I4P
#define VARTYPE integer(I4P)
#include "vtk_fortran_hdf5_hdfor_slab.INC"
#define FRONT_SLAB h5_dataset_slab_I2P
#define WORKER_SLAB slab_I2P
#define VARTYPE integer(I2P)
#include "vtk_fortran_hdf5_hdfor_slab.INC"
#define FRONT_SLAB h5_dataset_slab_I1P
#define WORKER_SLAB slab_I1P
#define VARTYPE integer(I1P)
#include "vtk_fortran_hdf5_hdfor_slab.INC"

  function h5_dataset_append_R8P(loc_id, name, x, dims, comm) result(error)
  !< Append `R8P` values to a growing dataset; `dims` is the shape of the values appended, Fortran order.
  integer(hid_kind), intent(in)           :: loc_id  !< Parent (file or group).
  character(*),      intent(in)           :: name    !< Dataset name.
  real(R8P),         intent(in), target   :: x(*)    !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:) !< Shape of the values appended, Fortran order.
  integer(I4P),      intent(in), optional :: comm    !< MPI communicator: the ranks append in rank order (collective).
  integer(I4P)                            :: error   !< Error status.

#ifdef VTKFORTRAN_USE_HDF5
  error = append_R8P(loc_id, name, x, dims, comm)
#else
  error = 1_I4P
#endif
  endfunction h5_dataset_append_R8P

  function h5_dataset_append_R4P(loc_id, name, x, dims, comm) result(error)
  !< Append `R4P` values to a growing dataset; `dims` is the shape of the values appended, Fortran order.
  integer(hid_kind), intent(in)           :: loc_id  !< Parent (file or group).
  character(*),      intent(in)           :: name    !< Dataset name.
  real(R4P),         intent(in), target   :: x(*)    !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:) !< Shape of the values appended, Fortran order.
  integer(I4P),      intent(in), optional :: comm    !< MPI communicator: the ranks append in rank order (collective).
  integer(I4P)                            :: error   !< Error status.

#ifdef VTKFORTRAN_USE_HDF5
  error = append_R4P(loc_id, name, x, dims, comm)
#else
  error = 1_I4P
#endif
  endfunction h5_dataset_append_R4P

#define FRONT_APPEND h5_dataset_append_I8P
#define WORKER_APPEND append_I8P
#define VARTYPE integer(I8P)
#include "vtk_fortran_hdf5_hdfor_append.INC"
#define FRONT_APPEND h5_dataset_append_I4P
#define WORKER_APPEND append_I4P
#define VARTYPE integer(I4P)
#include "vtk_fortran_hdf5_hdfor_append.INC"
#define FRONT_APPEND h5_dataset_append_I2P
#define WORKER_APPEND append_I2P
#define VARTYPE integer(I2P)
#include "vtk_fortran_hdf5_hdfor_append.INC"
#define FRONT_APPEND h5_dataset_append_I1P
#define WORKER_APPEND append_I1P
#define VARTYPE integer(I1P)
#include "vtk_fortran_hdf5_hdfor_append.INC"

  ! MPI

  function h5_mpi_sum(comm, n) result(total)
  !< The sum of `n` over the ranks of `comm` (a Fortran MPI communicator); `n` without MPI.
  integer(I4P), intent(in) :: comm  !< MPI communicator (Fortran handle).
  integer(I8P), intent(in) :: n     !< Value of the rank.
  integer(I8P)             :: total !< Sum over the ranks.
#ifdef VTKFORTRAN_USE_MPI
  type(MPI_Comm)           :: c     !< Communicator.

  c%MPI_VAL = comm
  call MPI_Allreduce(n, total, 1, MPI_INTEGER8, MPI_SUM, c)
#else
  total = n + 0_I8P * comm
#endif
  endfunction h5_mpi_sum

  function h5_mpi_max(comm, n) result(nmax)
  !< The maximum of `n` over the ranks of `comm` (a Fortran MPI communicator, collective); `n` without MPI.
  integer(I4P), intent(in) :: comm !< MPI communicator (Fortran handle).
  integer(I8P), intent(in) :: n    !< Value of this rank.
  integer(I8P)             :: nmax !< Maximum over the ranks.
#ifdef VTKFORTRAN_USE_MPI
  type(MPI_Comm)           :: c    !< Communicator.

  c%MPI_VAL = comm
  call MPI_Allreduce(n, nmax, 1, MPI_INTEGER8, MPI_MAX, c)
#else
  nmax = n + 0_I8P * comm
#endif
  endfunction h5_mpi_max

  function h5_mpi_rank(comm) result(rank)
  !< The rank of this process in `comm` (a Fortran MPI communicator); 0 without MPI.
  integer(I4P), intent(in) :: comm !< MPI communicator (Fortran handle).
  integer(I4P)             :: rank !< Rank.
#ifdef VTKFORTRAN_USE_MPI
  type(MPI_Comm)           :: c    !< Communicator.
  integer                  :: r    !< Rank.

  c%MPI_VAL = comm
  call MPI_Comm_rank(c, r)
  rank = int(r, I4P)
#else
  rank = 0_I4P * comm
#endif
  endfunction h5_mpi_rank

  function h5_mpi_allgather(comm, values, gathered) result(error)
  !< The values of every rank of `comm` (a Fortran MPI communicator), `gathered(:, r)` those of the rank `r - 1`; the
  !< values of this rank alone without MPI (and an error).
  integer(I4P),              intent(in)  :: comm          !< MPI communicator (Fortran handle).
  integer(I8P),              intent(in)  :: values(:)     !< Values of this rank.
  integer(I8P), allocatable, intent(out) :: gathered(:,:) !< Values of every rank.
  integer(I4P)                           :: error         !< Error status.
#ifdef VTKFORTRAN_USE_MPI
  type(MPI_Comm)                         :: c             !< Communicator.
  integer                                :: size_         !< Ranks.

  c%MPI_VAL = comm
  call MPI_Comm_size(c, size_)
  allocate(gathered(size(values), size_))
  call MPI_Allgather(values, size(values), MPI_INTEGER8, gathered, size(values), MPI_INTEGER8, c)
  error = 0_I4P
#else
  allocate(gathered(size(values), 1))
  gathered(:, 1) = values
  error = 1_I4P + 0_I4P * comm
#endif
  endfunction h5_mpi_allgather

  pure function h5_name_invalid(name) result(reason)
  !< Why `name` cannot be the name of a VTKHDF array or block, empty if it can: VTKHDF names cannot contain `/` (the
  !< separator of HDF5 paths) nor `.` (the VTKHDF specification, Limitations), and cannot be empty.
  character(*), intent(in)      :: name   !< Name.
  character(len=:), allocatable :: reason !< Why it is refused, empty if it is not.

  reason = ''
  if (len_trim(name) == 0) then
    reason = 'is empty'
  elseif (index(name, '/') > 0) then
    reason = "contains '/' (VTKHDF names contain neither '/' nor '.')"
  elseif (index(name, '.') > 0) then
    reason = "contains '.' (VTKHDF names contain neither '/' nor '.')"
  endif
  endfunction h5_name_invalid

  ! reads of every kind

#define FRONT_READ h5_dataset_read_R8P
#define VARTYPE real(R8P)
#define BYTES_READ bytes_R8P
#include "vtk_fortran_hdf5_hdfor_read.INC"
#define FRONT_READ h5_dataset_read_R4P
#define VARTYPE real(R4P)
#define BYTES_READ bytes_R4P
#include "vtk_fortran_hdf5_hdfor_read.INC"
#define FRONT_READ h5_dataset_read_I8P
#define VARTYPE integer(I8P)
#define BYTES_READ bytes_I8P
#include "vtk_fortran_hdf5_hdfor_read.INC"
#define FRONT_READ h5_dataset_read_I4P
#define VARTYPE integer(I4P)
#define BYTES_READ bytes_I4P
#include "vtk_fortran_hdf5_hdfor_read.INC"
#define FRONT_READ h5_dataset_read_I2P
#define VARTYPE integer(I2P)
#define BYTES_READ bytes_I2P
#include "vtk_fortran_hdf5_hdfor_read.INC"
#define FRONT_READ h5_dataset_read_I1P
#define VARTYPE integer(I1P)
#define BYTES_READ bytes_I1P
#include "vtk_fortran_hdf5_hdfor_read.INC"

#ifdef VTKFORTRAN_USE_HDF5
  ! the writers of every kind
#define WORKER_WRITE write_R8P
#define WORKER_APPEND append_R8P
#define KIND_NAME 'R8P'
#define VARTYPE real(R8P)
#define IS_REAL
#include "vtk_fortran_hdf5_hdfor_write.INC"
#define WORKER_WRITE write_R4P
#define WORKER_APPEND append_R4P
#define KIND_NAME 'R4P'
#define VARTYPE real(R4P)
#define IS_REAL
#include "vtk_fortran_hdf5_hdfor_write.INC"
#define WORKER_WRITE write_I8P
#define WORKER_APPEND append_I8P
#define KIND_NAME 'I8P'
#define VARTYPE integer(I8P)
#include "vtk_fortran_hdf5_hdfor_write.INC"
#define WORKER_WRITE write_I4P
#define WORKER_APPEND append_I4P
#define KIND_NAME 'I4P'
#define VARTYPE integer(I4P)
#include "vtk_fortran_hdf5_hdfor_write.INC"
#define WORKER_WRITE write_I2P
#define WORKER_APPEND append_I2P
#define KIND_NAME 'I2P'
#define VARTYPE integer(I2P)
#include "vtk_fortran_hdf5_hdfor_write.INC"
#define WORKER_WRITE write_I1P
#define WORKER_APPEND append_I1P
#define KIND_NAME 'I1P'
#define VARTYPE integer(I1P)
#include "vtk_fortran_hdf5_hdfor_write.INC"

  ! the table of the identifiers

  function free_file() result(s)
  !< Return a free slot for a file, 0 if there is none.
  integer :: s !< The slot.

  do s=1, MAX_FILES
    if (.not.files(s)%is_open) return
  enddo
  s = 0
  endfunction free_file

  function new_object(kind_, file, path) result(id)
  !< Give an identifier to an object.
  integer,      intent(in) :: kind_ !< What it is.
  integer,      intent(in) :: file  !< The slot of its file.
  character(*), intent(in) :: path  !< Its path.
  integer(hid_kind)        :: id    !< Its identifier.
  type(object), allocatable :: more(:) !< More room.
  integer                  :: i     !< Counter.

  if (.not.allocated(objects)) allocate(objects(64))
  do i=1, size(objects)
    if (objects(i)%kind == KIND_FREE) exit
  enddo
  if (i > size(objects)) then
    allocate(more(2 * size(objects)))
    more(1:size(objects)) = objects
    call move_alloc(from=more, to=objects)
  endif
  objects(i)%kind = kind_
  objects(i)%file = file
  objects(i)%path = path
  id = int(i, hid_kind)
  endfunction new_object

  subroutine free_object(id)
  !< Free an identifier.
  integer(hid_kind), intent(in) :: id !< The identifier.

  objects(id)%kind = KIND_FREE
  objects(id)%file = 0
  objects(id)%path = ''
  endsubroutine free_object

  function is_object(id, kind_) result(is)
  !< Return true if an identifier is given, to an object of that kind.
  integer(hid_kind), intent(in) :: id    !< The identifier.
  integer,           intent(in) :: kind_ !< What it must be.
  logical                       :: is    !< It is.

  is = .false.
  if (.not.allocated(objects)) return
  if (id < 1_hid_kind .or. id > size(objects, kind=hid_kind)) return
  is = objects(id)%kind == kind_
  endfunction is_object

  function file_of(id) result(s)
  !< Return the slot of the file of an identifier, 0 if it is not one given.
  integer(hid_kind), intent(in) :: id !< The identifier.
  integer                       :: s  !< The slot.

  s = 0
  if (.not.allocated(objects)) return
  if (id < 1_hid_kind .or. id > size(objects, kind=hid_kind)) return
  if (objects(id)%kind == KIND_FREE) return
  s = objects(id)%file
  endfunction file_of

  function resolve(loc_id, name, s, path) result(is_found)
  !< Find the file and the path of `name` from `loc_id`: a path from the root if it starts with `/`, from the object if not.
  integer(hid_kind),             intent(in)  :: loc_id   !< The object.
  character(*),                  intent(in)  :: name     !< The name, or a path.
  integer,                       intent(out) :: s        !< The slot of the file.
  character(len=:), allocatable, intent(out) :: path     !< The path.
  logical                                    :: is_found !< The object is given.

  path = ''
  s = file_of(loc_id)
  is_found = s > 0
  if (.not.is_found) return
  if (len_trim(name) == 0) then
    path = objects(loc_id)%path
  elseif (name(1:1) == '/') then
    path = trim(name)
  elseif (objects(loc_id)%path == '/') then
    path = '/'//trim(name)
  else
    path = objects(loc_id)%path//'/'//trim(name)
  endif
  endfunction resolve

  function is_group(s, path) result(is)
  !< Return true if the object at a path is a group.
  integer,      intent(in) :: s    !< The slot of the file.
  character(*), intent(in) :: path !< The path.
  logical                  :: is   !< It is.
  type(hdf5_error)         :: e    !< Error of HDFor.

  is = files(s)%f%kind_of(path, e) == 'group'
  endfunction is_group

  function replaced_attribute(loc_id, name) result(s)
  !< Delete the attribute `name` of an object if it has one, so that it is written again; return the slot of its file, 0 on
  !< error.
  integer(hid_kind), intent(in) :: loc_id !< The object.
  character(*),      intent(in) :: name   !< The attribute.
  integer                       :: s      !< The slot of its file.
  type(hdf5_error)              :: e      !< Error of HDFor.

  s = file_of(loc_id)
  if (s == 0) return
  if (files(s)%f%has(objects(loc_id)%path, attribute=trim(name))) then
    call files(s)%f%delete(objects(loc_id)%path, e, attribute=trim(name))
    if (e%failed()) s = 0
  endif
  endfunction replaced_attribute

  pure function vtk_type(kind_) result(data_type)
  !< The VTK type of a kind of HDFor; empty if there is none.
  character(*), intent(in)      :: kind_     !< The kind.
  character(len=:), allocatable :: data_type !< The VTK type.

  select case(trim(kind_))
  case('R8P') ; data_type = 'Float64'
  case('R4P') ; data_type = 'Float32'
  case('I8P') ; data_type = 'Int64'
  case('I4P') ; data_type = 'Int32'
  case('I2P') ; data_type = 'Int16'
  case('I1P') ; data_type = 'Int8'
  case('U8P') ; data_type = 'UInt64'
  case('U4P') ; data_type = 'UInt32'
  case('U2P') ; data_type = 'UInt16'
  case('U1P') ; data_type = 'UInt8'
  case('text') ; data_type = 'String'
  case default ; data_type = ''
  endselect
  endfunction vtk_type

  pure function narrowed(bytes, from, to) result(kept)
  !< The bytes of values of `from` bytes each, little-endian, kept to the `to` lower ones of each.
  integer(I1P), intent(in)  :: bytes(:) !< The values.
  integer,      intent(in)  :: from     !< Bytes of each.
  integer,      intent(in)  :: to       !< Bytes kept of each.
  integer(I1P), allocatable :: kept(:)  !< The bytes kept.
  integer                   :: k        !< Counter.

  allocate(kept(size(bytes) / from * to))
  do k = 1, size(bytes) / from
    kept((k-1)*to+1:k*to) = bytes((k-1)*from+1:(k-1)*from+to)
  enddo
  endfunction narrowed

  pure function without_nul(text) result(cut)
  !< A text up to its first NUL.
  character(*), intent(in)      :: text !< The text.
  character(len=:), allocatable :: cut  !< Up to its first NUL.
  integer                       :: k    !< Where the NUL is.

  k = index(text, achar(0))
  if (k == 0) then
    cut = text
  else
    cut = text(1:k-1)
  endif
  endfunction without_nul

  function chunk_rows(comm, dims, bytes, chunk_bytes) result(chunk)
  !< The chunks of a growing dataset: whole rows (its last dimension) as many as fit in `chunk_bytes` (at least one, at most
  !< the rows of all the ranks), the other dimensions whole; with `comm` the same on every rank.
  integer(I4P), intent(in), optional :: comm        !< MPI communicator.
  integer(I8P), intent(in)           :: dims(:)     !< Shape of the values of all the ranks.
  integer(I8P), intent(in)           :: bytes       !< Bytes of a value.
  integer(I8P), intent(in), optional :: chunk_bytes !< Bytes of a chunk at most.
  integer(I8P)                       :: chunk(size(dims)) !< The chunk shape.
  integer(I8P)                       :: cbytes      !< Bytes of a chunk at most.
  integer                            :: r           !< Rank.

  r = size(dims)
  cbytes = DEFAULT_CHUNK_BYTES
  if (present(chunk_bytes)) cbytes = chunk_bytes
  if (present(comm)) cbytes = h5_mpi_max(comm, cbytes)
  chunk = max(1_I8P, dims)
  chunk(r) = max(1_I8P, min(dims(r), cbytes / (bytes * product(chunk(1:r-1)))))
  endfunction chunk_rows

  function mpi_rows(comm, n, first, total) result(error)
  !< The rows of the ranks before this one, and of all the ranks.
  integer(I4P), intent(in)  :: comm   !< MPI communicator (Fortran handle).
  integer(I8P), intent(in)  :: n      !< Rows of this rank.
  integer(I8P), intent(out) :: first  !< Rows of the ranks before.
  integer(I8P), intent(out) :: total  !< Rows of all the ranks.
  integer(I4P)              :: error  !< Error status.
  integer(I8P), allocatable :: rows(:,:) !< Rows of each rank.
  integer                   :: rank   !< Rank.

  error = h5_mpi_allgather(comm, [n], rows)
  rank = int(h5_mpi_rank(comm))
  first = sum(rows(1, 1:rank))
  total = sum(rows(1, :))
  endfunction mpi_rows
#endif

  pure function is_true(flag) result(is)
  !< The value of an optional flag, false if absent.
  logical, intent(in), optional :: flag !< Optional flag.
  logical                       :: is   !< Its value.

  is = .false.
  if (present(flag)) is = flag
  endfunction is_true
endmodule vtk_fortran_hdf5
