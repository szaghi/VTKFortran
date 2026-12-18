  ! VTKFortran, HDF5 by HDFor: a block of values written into a dataset, of one kind (VARTYPE; IS_REAL for the reals)
#ifdef IS_REAL
  function FRONT_SLAB(loc_id, name, x, dims, mem_dims, &
    mem_start, file_start, count, create, append, chunk_bytes) result(error)
#else
  function FRONT_SLAB(loc_id, name, x, dims, mem_dims, mem_start, file_start, count, create, unsigned, append, &
    chunk_bytes) &
    result(error)
#endif
  !< Write the block `count` of the values `x` (shape `mem_dims`, the block at `mem_start`)
  !< into the dataset `name`, at
  !< `file_start` (Fortran order, from 0); with `create`, the dataset is created first,
  !< shape `dims` (in a parallel file by
  !< every rank, shared: then every rank writes its block, collectively, an empty one too);
  !< with `append` it grows along its
  !< last dimension: created empty of rows, then extended by `dims(last)` rows at each
  !< call, the block written in them.
  integer(hid_kind), intent(in)           :: loc_id        !< Parent (file or group).
  character(*),      intent(in)           :: name          !< Dataset name.
  VARTYPE,           intent(in), target   :: x(*)          !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:) !< Shape of the dataset (with append, of the rows added).
  integer(I8P),      intent(in)           :: mem_dims(:)   !< Shape of the values, Fortran order.
  integer(I8P),      intent(in)           :: mem_start(:)  !< Start of the block in the values, from 0.
  integer(I8P),      intent(in)           :: file_start(:) !< Start of the block in the dataset, from 0.
  integer(I8P),      intent(in)           :: count(:)      !< Shape of the block.
  logical,           intent(in)           :: create        !< Create the dataset first.
#ifndef IS_REAL
  logical,           intent(in), optional :: unsigned      !< Store the bits as the unsigned type of their width.
#endif
  logical,           intent(in), optional :: append        !< Grow along the last dimension.
  integer(I8P),      intent(in), optional :: chunk_bytes   !< Bytes of a chunk at most, with append (default 1 MiB).
  integer(I4P)                            :: error         !< Error status.
#ifdef VTKFORTRAN_USE_HDF5
  type(hdf5_error)                        :: e             !< Error of HDFor.
  type(hdf5_dataset)                      :: d             !< The dataset.
  character(len=:), allocatable           :: path          !< Path of the dataset.
  VARTYPE                                 :: mold          !< A value of the kind.
  VARTYPE, pointer                        :: p1(:), p2(:,:), p3(:,:,:), p4(:,:,:,:), p5(:,:,:,:,:) !< Values.
  VARTYPE, allocatable                    :: b1(:), b2(:,:), b3(:,:,:), b4(:,:,:,:), b5(:,:,:,:,:) !< The block.
  integer(I8P), allocatable               :: old(:)        !< Shape before the extension.
  integer(I8P)                            :: start(size(dims)) !< Start of the block in the dataset, from 1.
  integer(I8P)                            :: lo(size(dims)), hi(size(dims)) !< The block in the values.
  logical                                 :: is_unsigned   !< Integers stored unsigned.
  logical                                 :: is_parallel   !< A parallel file: the dataset is shared.
  integer                                 :: s             !< Slot of the file.
  integer                                 :: r             !< Rank.

  error = 1_I4P
  r = size(dims)
  if (r < 1 .or. r > 5 .or. size(mem_dims) /= r .or. size(mem_start) /= r .or. size(file_start) /= r .or. &
      size(count) /= r) return
  if (.not.resolve(loc_id, name, s, path)) return
  is_parallel = files(s)%is_parallel
  is_unsigned = .false.
#ifndef IS_REAL
  is_unsigned = is_true(unsigned)
#endif
  mold = 0
  if (present(chunk_bytes)) then ! a chunk of no byte is refused, before the dataset is made
    if (chunk_bytes < 1_I8P .and. create .and. is_true(append)) return
  endif
  start = file_start + 1_I8P
  if (create .and. is_true(append)) then ! empty of rows: each call adds its own
    old = dims
    old(r) = 0_I8P
    if (is_parallel) then
      call files(s)%f%declare(path, mold, old, e, max_dims=[dims(1:r-1), HDF5_UNLIMITED], unsigned=is_unsigned, &
                              shared=.true., &
                              chunk_dims=chunk_rows(files(s)%comm, dims, int(storage_size(mold) / 8, I8P), &
                                                                   chunk_bytes))
    else
      call files(s)%f%declare(path, mold, old, e, max_dims=[dims(1:r-1), HDF5_UNLIMITED], unsigned=is_unsigned, &
                              chunk_dims=chunk_rows(dims=dims, bytes=int(storage_size(mold) / 8, I8P), &
                                                    chunk_bytes=chunk_bytes))
    endif
    if (e%failed()) return
  elseif (create) then
    if (is_parallel) then
      call files(s)%f%declare(path, mold, dims, e, unsigned=is_unsigned, shared=.true.)
    else
      call files(s)%f%declare(path, mold, dims, e, unsigned=is_unsigned)
    endif
    if (e%failed()) return
  endif
  d = files(s)%f%dataset(path, e)
  if (e%failed()) return
  if (is_true(append)) then ! extended by dims(last) rows, the block in them
    call files(s)%f%dims(path, old, e)
    if (e%failed() .or. size(old) /= r) return
    start(r) = start(r) + old(r)
    old(r) = old(r) + dims(r)
    call files(s)%f%extend(d, old, e)
    if (e%failed()) return
  endif
  if (product(count) == 0_I8P .and. .not.is_parallel) then ! an empty block: nothing to write
    error = 0_I4P
    return
  endif
  lo = mem_start + 1_I8P
  hi = mem_start + count
  select case(r)
  case(1)
    if (product(count) > 0_I8P) then
      call c_f_pointer(c_loc(x), p1, mem_dims)
      b1 = p1(lo(1):hi(1))
    else
      allocate(b1(0))
    endif
    call files(s)%f%write(d, b1, e, start=start)
  case(2)
    if (product(count) > 0_I8P) then
      call c_f_pointer(c_loc(x), p2, mem_dims)
      b2 = p2(lo(1):hi(1), lo(2):hi(2))
    else
      allocate(b2(count(1), count(2)))
    endif
    call files(s)%f%write(d, b2, e, start=start)
  case(3)
    if (product(count) > 0_I8P) then
      call c_f_pointer(c_loc(x), p3, mem_dims)
      b3 = p3(lo(1):hi(1), lo(2):hi(2), lo(3):hi(3))
    else
      allocate(b3(count(1), count(2), count(3)))
    endif
    call files(s)%f%write(d, b3, e, start=start)
  case(4)
    if (product(count) > 0_I8P) then
      call c_f_pointer(c_loc(x), p4, mem_dims)
      b4 = p4(lo(1):hi(1), lo(2):hi(2), lo(3):hi(3), lo(4):hi(4))
    else
      allocate(b4(count(1), count(2), count(3), count(4)))
    endif
    call files(s)%f%write(d, b4, e, start=start)
  case(5)
    if (product(count) > 0_I8P) then
      call c_f_pointer(c_loc(x), p5, mem_dims)
      b5 = p5(lo(1):hi(1), lo(2):hi(2), lo(3):hi(3), lo(4):hi(4), lo(5):hi(5))
    else
      allocate(b5(count(1), count(2), count(3), count(4), count(5)))
    endif
    call files(s)%f%write(d, b5, e, start=start)
  endselect
  if (.not.e%failed()) error = 0_I4P
#else
  error = 1_I4P
  if (present(append) .or. present(chunk_bytes)) error = 1_I4P
#endif
  endfunction FRONT_SLAB
#undef FRONT_SLAB
#undef WORKER_SLAB
#undef VARTYPE
#undef IS_REAL
