  ! VTKFortran, HDF5 by HDFor: the writers of one kind (VARTYPE, KIND_NAME; IS_REAL for the reals)
  recursive function WORKER_WRITE(loc_id, name, x, dims, appendable, deflate, unsigned, comm, chunk_bytes, widened) &
    result(error)
  !< Create a dataset of this kind, shape `dims` in Fortran order, written whole: in one
  !< piece; compressed (`deflate`) or
  !< growing (`appendable`, no limit to its last dimension) in chunks of whole rows
  !< (`chunk_bytes`). With `comm` (appendable)
  !< every rank gives its rows, written after those of the ranks before, in a dataset
  !< shared by the ranks of the widest kind
  !< they give.
  integer(hid_kind), intent(in)           :: loc_id      !< Parent (file or group).
  character(*),      intent(in)           :: name        !< Dataset name.
  VARTYPE,           intent(in), target   :: x(*)        !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:)     !< Shape, Fortran order.
  logical,           intent(in), optional :: appendable  !< Chunked, unlimited along the last dimension.
  integer(I4P),      intent(in), optional :: deflate     !< Deflate level (1-9), implies chunking.
  logical,           intent(in)           :: unsigned    !< Integers stored unsigned.
  integer(I4P),      intent(in), optional :: comm        !< MPI communicator: every rank writes its rows.
  integer(I8P),      intent(in), optional :: chunk_bytes !< Bytes of a chunk at most (default 1 MiB), at least 1.
  logical,           intent(in), optional :: widened     !< With comm: the kind is the widest of the ranks already.
  integer(I4P)                            :: error       !< Error status.
  type(hdf5_error)                        :: e           !< Error of HDFor.
  type(hdf5_dataset)                      :: d           !< The dataset.
  character(len=:), allocatable           :: path        !< Path of the dataset.
  VARTYPE                                 :: mold        !< A value of the kind.
  VARTYPE, pointer                        :: p1(:)       !< The values, flat.
  integer(I8P)                            :: bytes       !< Bytes of a value.
  integer(I8P)                            :: n           !< Values.
  integer(I8P)                            :: first, total !< Rows of the ranks before this one, of all.
  integer(I8P)                            :: widest      !< Bytes of the widest kind of the ranks.
  integer(I8P)                            :: fdims(size(dims)) !< Shape of the dataset.
  integer(I8P)                            :: start(size(dims)) !< Where the values of this rank go, from 1.
  integer(I4P)                            :: level       !< Level of compression.
  integer                                 :: s           !< Slot of the file.
  integer                                 :: r           !< Rank.

  error = 1_I4P
  r = size(dims)
  if (r < 1 .or. r > 5) return
  if (.not.resolve(loc_id, name, s, path)) return
  mold = 0
  bytes = int(storage_size(mold) / 8, I8P)
  n = product(dims)
  level = 0_I4P
  if (present(deflate)) level = max(0_I4P, min(9_I4P, deflate))
  if (present(chunk_bytes)) then ! a chunk of no byte is refused, before the dataset is made (with comm, by every rank)
    if (chunk_bytes < 1_I8P) return
  endif
  if (present(comm)) then ! shared, growing; created empty of rows, extended by the rows of all
    ! no compression of shared datasets (h5_parallel_filters_available)
    if (.not.is_true(appendable) .or. level > 0_I4P) return
    widest = bytes
    if (.not.is_true(widened)) widest = h5_mpi_max(comm, bytes) ! once on every rank: a collective
    if (widest > bytes) then ! every rank the widest kind of them all
      p1 => flat(n)
      error = widen_write(widest)
      return
    endif
    if (mpi_rows(comm, dims(r), first, total) /= 0_I4P) return
    fdims = dims
    fdims(r) = total
    start = 1_I8P
    start(r) = first + 1_I8P
    call files(s)%f%declare(path, mold, fdims, e, max_dims=[fdims(1:r-1), HDF5_UNLIMITED], unsigned=unsigned, &
                            shared=.true., &
                            chunk_dims=chunk_rows(comm, fdims, bytes, chunk_bytes))
    if (e%failed()) return
    d = files(s)%f%dataset(path, e)
    if (e%failed()) return
    call put_box(d, start)
  elseif (is_true(appendable) .or. (level > 0_I4P .and. n > 0_I8P)) then ! in chunks of whole rows
    if (is_true(appendable)) then
      call files(s)%f%declare(path, mold, dims, e, compression=level, max_dims=[dims(1:r-1), HDF5_UNLIMITED], &
                              unsigned=unsigned, &
                              chunk_dims=chunk_rows(dims=dims, bytes=bytes, chunk_bytes=chunk_bytes))
    else
      call files(s)%f%declare(path, mold, dims, e, compression=level, unsigned=unsigned, &
                              chunk_dims=chunk_rows(dims=dims, bytes=bytes, chunk_bytes=chunk_bytes))
    endif
    if (e%failed()) return
    if (n > 0_I8P) then
      d = files(s)%f%dataset(path, e)
      if (e%failed()) return
      start = 1_I8P
      call put_box(d, start)
    endif
  elseif (files(s)%is_parallel) then ! every rank declares it, the same; rank 0 writes it (every rank gives the same values)
    if (level > 0_I4P .and. n > 0_I8P) then
      call files(s)%f%declare(path, mold, dims, e, compression=level, unsigned=unsigned)
    else
      call files(s)%f%declare(path, mold, dims, e, unsigned=unsigned)
    endif
    if (e%failed()) return
    if (h5_mpi_rank(files(s)%comm) == 0_I4P .and. n > 0_I8P) call put_whole
  else
    call put_whole
  endif
  if (.not.e%failed()) error = 0_I4P
  contains
    function flat(m) result(p)
    !< The values, flat.
    integer(I8P), intent(in) :: m    !< How many.
    VARTYPE, pointer         :: p(:) !< They.

    if (m > 0_I8P) then
      call c_f_pointer(c_loc(x), p, [m])
    else
      allocate(p(0))
    endif
    endfunction flat

    subroutine put_box(handle, at)
    !< Write the values, in their shape, through the handle of the dataset at `at`
    !< (every rank of a shared dataset, together).
    type(hdf5_dataset), intent(in) :: handle !< The dataset.
    integer(I8P),       intent(in) :: at(:)  !< Where they go, from 1.
    VARTYPE, pointer               :: v1(:), v2(:,:), v3(:,:,:), v4(:,:,:,:), v5(:,:,:,:,:) !< Values.
    VARTYPE, allocatable           :: z1(:), z2(:,:), z3(:,:,:), z4(:,:,:,:), z5(:,:,:,:,:) !< No values.

    select case(r)
    case(1)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v1, dims)
        call files(s)%f%write(handle, v1, e, start=at)
      else
        allocate(z1(dims(1)))
        call files(s)%f%write(handle, z1, e, start=at)
      endif
    case(2)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v2, dims)
        call files(s)%f%write(handle, v2, e, start=at)
      else
        allocate(z2(dims(1), dims(2)))
        call files(s)%f%write(handle, z2, e, start=at)
      endif
    case(3)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v3, dims)
        call files(s)%f%write(handle, v3, e, start=at)
      else
        allocate(z3(dims(1), dims(2), dims(3)))
        call files(s)%f%write(handle, z3, e, start=at)
      endif
    case(4)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v4, dims)
        call files(s)%f%write(handle, v4, e, start=at)
      else
        allocate(z4(dims(1), dims(2), dims(3), dims(4)))
        call files(s)%f%write(handle, z4, e, start=at)
      endif
    case(5)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v5, dims)
        call files(s)%f%write(handle, v5, e, start=at)
      else
        allocate(z5(dims(1), dims(2), dims(3), dims(4), dims(5)))
        call files(s)%f%write(handle, z5, e, start=at)
      endif
    endselect
    endsubroutine put_box

    subroutine put_whole
    !< Write the values, in their shape, as a dataset in one piece.
    VARTYPE, pointer     :: v1(:), v2(:,:), v3(:,:,:), v4(:,:,:,:), v5(:,:,:,:,:) !< The values, in their shape.
    VARTYPE, allocatable :: z1(:), z2(:,:), z3(:,:,:), z4(:,:,:,:), z5(:,:,:,:,:) !< No values.

    select case(r)
    case(1)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v1, dims)
        call files(s)%f%write(path, v1, e, unsigned=unsigned)
      else
        allocate(z1(dims(1)))
        call files(s)%f%write(path, z1, e, unsigned=unsigned)
      endif
    case(2)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v2, dims)
        call files(s)%f%write(path, v2, e, unsigned=unsigned)
      else
        allocate(z2(dims(1), dims(2)))
        call files(s)%f%write(path, z2, e, unsigned=unsigned)
      endif
    case(3)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v3, dims)
        call files(s)%f%write(path, v3, e, unsigned=unsigned)
      else
        allocate(z3(dims(1), dims(2), dims(3)))
        call files(s)%f%write(path, z3, e, unsigned=unsigned)
      endif
    case(4)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v4, dims)
        call files(s)%f%write(path, v4, e, unsigned=unsigned)
      else
        allocate(z4(dims(1), dims(2), dims(3), dims(4)))
        call files(s)%f%write(path, z4, e, unsigned=unsigned)
      endif
    case(5)
      if (n > 0_I8P) then
        call c_f_pointer(c_loc(x), v5, dims)
        call files(s)%f%write(path, v5, e, unsigned=unsigned)
      else
        allocate(z5(dims(1), dims(2), dims(3), dims(4), dims(5)))
        call files(s)%f%write(path, z5, e, unsigned=unsigned)
      endif
    endselect
    endsubroutine put_whole

    function widen_write(w) result(err)
    !< Write the values in the kind of `w` bytes of the same family.
    integer(I8P), intent(in) :: w   !< Bytes of the kind.
    integer(I4P)             :: err !< Error status.

#ifdef IS_REAL
    err = write_R8P(loc_id, name, real(p1, R8P), dims, appendable, deflate, unsigned, comm, chunk_bytes, .true.)
    if (w /= 8_I8P) err = 1_I4P
#else
    select case(w)
    case(8_I8P) ; err = write_I8P(loc_id, name, int(p1, I8P), dims, appendable, deflate, unsigned, comm, chunk_bytes, .true.)
    case(4_I8P) ; err = write_I4P(loc_id, name, int(p1, I4P), dims, appendable, deflate, unsigned, comm, chunk_bytes, .true.)
    case(2_I8P) ; err = write_I2P(loc_id, name, int(p1, I2P), dims, appendable, deflate, unsigned, comm, chunk_bytes, .true.)
    case default ; err = 1_I4P
    endselect
#endif
    endfunction widen_write
  endfunction WORKER_WRITE

  recursive function WORKER_APPEND(loc_id, name, x, dims, comm) result(error)
  !< Append values to a growing dataset, `dims` their shape (Fortran order; the
  !< dataset's but for the last dimension): converted
  !< to the kind of the dataset if it is another. With `comm` every rank appends its
  !< rows, after those of the ranks before.
  integer(hid_kind), intent(in)           :: loc_id  !< Parent (file or group).
  character(*),      intent(in)           :: name    !< Dataset name.
  VARTYPE,           intent(in), target   :: x(*)    !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:) !< Shape of the values appended, Fortran order.
  integer(I4P),      intent(in), optional :: comm    !< MPI communicator: every rank appends its rows (collective).
  integer(I4P)                            :: error   !< Error status.
  type(hdf5_error)                        :: e       !< Error of HDFor.
  type(hdf5_dataset)                      :: d       !< The dataset.
  character(len=:), allocatable           :: path    !< Path of the dataset.
  character(16)                           :: kind_   !< Kind of the dataset.
  VARTYPE, pointer                        :: p1(:)   !< The values, flat.
  VARTYPE, pointer                        :: v1(:), v2(:,:), v3(:,:,:), v4(:,:,:,:), v5(:,:,:,:,:) !< Values.
  VARTYPE, allocatable                    :: z1(:), z2(:,:), z3(:,:,:), z4(:,:,:,:), z5(:,:,:,:,:) !< No values.
  integer(I8P), allocatable               :: old(:)  !< Shape of the dataset before.
  integer(I8P)                            :: start(size(dims)) !< Where the values go, from 1.
  integer(I8P)                            :: n       !< Values.
  integer(I8P)                            :: first, total !< Rows of the ranks before this one, of all.
  integer                                 :: s       !< Slot of the file.
  integer                                 :: r       !< Rank.

  error = 1_I4P
  r = size(dims)
  if (r < 1 .or. r > 5) return
  if (.not.resolve(loc_id, name, s, path)) return
  n = product(dims)
  kind_ = files(s)%f%kind_of(path, e)
  if (e%failed()) return
  ! converted to the kind of the dataset; unsigned integers (HDFor reads them not, #4 D6) are appended as they were written
  if (trim(kind_) /= KIND_NAME .and. trim(kind_) /= 'unsigned') then
    if (n > 0_I8P) then
      call c_f_pointer(c_loc(x), p1, [n])
    else
      allocate(p1(0))
    endif
#ifdef IS_REAL
    select case(trim(kind_))
    case('R8P') ; error = append_R8P(loc_id, name, real(p1, R8P), dims, comm)
    case('R4P') ; error = append_R4P(loc_id, name, real(p1, R4P), dims, comm)
    endselect
#else
    select case(trim(kind_))
    case('I8P') ; error = append_I8P(loc_id, name, int(p1, I8P), dims, comm)
    case('I4P') ; error = append_I4P(loc_id, name, int(p1, I4P), dims, comm)
    case('I2P') ; error = append_I2P(loc_id, name, int(p1, I2P), dims, comm)
    case('I1P') ; error = append_I1P(loc_id, name, int(p1, I1P), dims, comm)
    endselect
#endif
    return
  endif
  first = 0_I8P
  total = dims(r)
  if (present(comm)) then
    if (mpi_rows(comm, dims(r), first, total) /= 0_I4P) return
  elseif (n == 0_I8P) then
    error = 0_I4P
    return
  endif
  d = files(s)%f%dataset(path, e)
  if (e%failed()) return
  call files(s)%f%dims(path, old, e)
  if (e%failed() .or. size(old) /= r) return
  if (any(old(1:r-1) /= dims(1:r-1))) return
  start = 1_I8P
  start(r) = old(r) + first + 1_I8P
  old(r) = old(r) + total
  call files(s)%f%extend(d, old, e)
  if (e%failed()) return
  if (n == 0_I8P .and. .not.present(comm)) then
    error = 0_I4P
    return
  endif
  select case(r)
  case(1)
    if (n > 0_I8P) then
      call c_f_pointer(c_loc(x), v1, dims)
      call files(s)%f%write(d, v1, e, start=start)
    else
      allocate(z1(dims(1)))
      call files(s)%f%write(d, z1, e, start=start)
    endif
  case(2)
    if (n > 0_I8P) then
      call c_f_pointer(c_loc(x), v2, dims)
      call files(s)%f%write(d, v2, e, start=start)
    else
      allocate(z2(dims(1), dims(2)))
      call files(s)%f%write(d, z2, e, start=start)
    endif
  case(3)
    if (n > 0_I8P) then
      call c_f_pointer(c_loc(x), v3, dims)
      call files(s)%f%write(d, v3, e, start=start)
    else
      allocate(z3(dims(1), dims(2), dims(3)))
      call files(s)%f%write(d, z3, e, start=start)
    endif
  case(4)
    if (n > 0_I8P) then
      call c_f_pointer(c_loc(x), v4, dims)
      call files(s)%f%write(d, v4, e, start=start)
    else
      allocate(z4(dims(1), dims(2), dims(3), dims(4)))
      call files(s)%f%write(d, z4, e, start=start)
    endif
  case(5)
    if (n > 0_I8P) then
      call c_f_pointer(c_loc(x), v5, dims)
      call files(s)%f%write(d, v5, e, start=start)
    else
      allocate(z5(dims(1), dims(2), dims(3), dims(4), dims(5)))
      call files(s)%f%write(d, z5, e, start=start)
    endif
  endselect
  if (.not.e%failed()) error = 0_I4P
  endfunction WORKER_APPEND
#undef WORKER_WRITE
#undef WORKER_APPEND
#undef VARTYPE
#undef KIND_NAME
#undef IS_REAL
