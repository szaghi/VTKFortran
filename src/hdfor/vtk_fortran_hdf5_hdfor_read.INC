  ! VTKFortran, HDF5 by HDFor: the reads of one kind (VARTYPE)
  function FRONT_READ(loc_id, name, x) result(error)
  !< Read all the values of a dataset in this kind, flattened in the order of its elements
  !< (the shape: `h5_dataset_dims`); from
  !< any other kind of number, converted (a value that does not fit is an error).
  integer(hid_kind),    intent(in)  :: loc_id !< Parent (file or group).
  character(*),         intent(in)  :: name   !< Dataset name (or path).
  VARTYPE, allocatable, intent(out) :: x(:)   !< Values.
  integer(I4P)                      :: error  !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                  :: e      !< Error of HDFor.
  character(len=:), allocatable     :: path   !< Path of the dataset.
  integer(I8P), allocatable         :: dims(:) !< Its shape.
  VARTYPE                           :: a0     !< A single value.
  VARTYPE, allocatable              :: a2(:,:), a3(:,:,:), a4(:,:,:,:), a5(:,:,:,:,:) !< The values, in their shape.
  integer                           :: s      !< Slot of the file.

  error = 1_I4P
  if (.not.resolve(loc_id, name, s, path)) then
    allocate(x(0))
    return
  endif
  call files(s)%f%dims(path, dims, e)
  if (e%failed()) then
    allocate(x(0))
    return
  endif
  select case(size(dims))
  case(0)
    call files(s)%f%read(path, a0, e, convert=.true.)
    x = [a0]
  case(1)
    call files(s)%f%read_allocatable(path, x, e, convert=.true.)
  case(2)
    call files(s)%f%read_allocatable(path, a2, e, convert=.true.)
    if (.not.e%failed()) x = reshape(a2, [size(a2)])
  case(3)
    call files(s)%f%read_allocatable(path, a3, e, convert=.true.)
    if (.not.e%failed()) x = reshape(a3, [size(a3)])
  case(4)
    call files(s)%f%read_allocatable(path, a4, e, convert=.true.)
    if (.not.e%failed()) x = reshape(a4, [size(a4)])
  case(5)
    call files(s)%f%read_allocatable(path, a5, e, convert=.true.)
    if (.not.e%failed()) x = reshape(a5, [size(a5)])
  endselect
  if (.not.allocated(x)) allocate(x(0))
  if (.not.e%failed() .and. size(dims) <= 5) error = 0_I4P
#else
  error = 1_I4P
  allocate(x(0))
#endif
  endfunction FRONT_READ

#ifdef VTKFORTRAN_USE_HDF5
  function BYTES_READ(f, path, dims, first, bytes) result(error)
  !< Read the rows `first+1 ...` (shape `dims`: the other dimensions whole, the rows read
  !< last) of a dataset of this kind, as
  !< the bytes of its values.
  type(hdf5_file),           intent(inout) :: f        !< The file.
  character(*),              intent(in)    :: path     !< Path of the dataset.
  integer(I8P),              intent(in)    :: dims(:)  !< Shape read.
  integer(I8P),              intent(in)    :: first    !< Rows skipped.
  integer(I1P), allocatable, intent(out)   :: bytes(:) !< Bytes of the values.
  integer(I4P)                             :: error    !< Error status.
  type(hdf5_error)                         :: e        !< Error of HDFor.
  type(hdf5_dataset)                       :: d        !< The dataset.
  VARTYPE, allocatable                     :: a1(:), a2(:,:), a3(:,:,:), a4(:,:,:,:), a5(:,:,:,:,:) !< Values.
  integer(I8P)                             :: start(size(dims)) !< Start of the rows, from 1.

  error = 1_I4P
  allocate(bytes(0))
  d = f%dataset(path, e)
  if (e%failed()) return
  start = 1_I8P
  start(size(dims)) = first + 1_I8P
  select case(size(dims))
  case(1)
    allocate(a1(dims(1)))
    call f%read(d, a1, e, start=start)
    if (.not.e%failed()) bytes = transfer(a1, [0_I1P])
  case(2)
    allocate(a2(dims(1), dims(2)))
    call f%read(d, a2, e, start=start)
    if (.not.e%failed()) bytes = transfer(a2, [0_I1P])
  case(3)
    allocate(a3(dims(1), dims(2), dims(3)))
    call f%read(d, a3, e, start=start)
    if (.not.e%failed()) bytes = transfer(a3, [0_I1P])
  case(4)
    allocate(a4(dims(1), dims(2), dims(3), dims(4)))
    call f%read(d, a4, e, start=start)
    if (.not.e%failed()) bytes = transfer(a4, [0_I1P])
  case(5)
    allocate(a5(dims(1), dims(2), dims(3), dims(4), dims(5)))
    call f%read(d, a5, e, start=start)
    if (.not.e%failed()) bytes = transfer(a5, [0_I1P])
  case default
    return
  endselect
  if (.not.e%failed()) error = 0_I4P
  endfunction BYTES_READ
#endif
#undef FRONT_READ
#undef BYTES_READ
#undef VARTYPE
