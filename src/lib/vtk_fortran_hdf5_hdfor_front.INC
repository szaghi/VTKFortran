  ! VTKFortran, HDF5 by HDFor: the front end of the writes of an integer kind (VARTYPE)
  function FRONT_WRITE(loc_id, name, x, dims, appendable, deflate, unsigned, comm, chunk_bytes) result(error)
  !< Create a dataset of integers, shape `dims` in Fortran order; with `unsigned`, their
  !< bits stored as the unsigned integers of
  !< the same width.
  integer(hid_kind), intent(in)           :: loc_id      !< Parent (file or group).
  character(*),      intent(in)           :: name        !< Dataset name.
  VARTYPE,           intent(in), target   :: x(*)        !< Values, any rank (sequence association).
  integer(I8P),      intent(in)           :: dims(:)     !< Shape, Fortran order.
  logical,           intent(in), optional :: appendable  !< Chunked, unlimited along the last dimension.
  integer(I4P),      intent(in), optional :: deflate     !< Deflate level (1-9), implies chunking.
  logical,           intent(in), optional :: unsigned    !< Store the bits as the unsigned type of the same width.
  integer(I4P),      intent(in), optional :: comm !< MPI communicator: every rank writes its rows (appendable.
  integer(I8P),      intent(in), optional :: chunk_bytes !< Bytes of a chunk at most (default 1 MiB), at least 1.
  integer(I4P)                            :: error       !< Error status.

#ifdef VTKFORTRAN_USE_HDF5
  error = WORKER_WRITE(loc_id, name, x, dims, appendable, deflate, is_true(unsigned), comm, chunk_bytes)
#else
  error = 1_I4P
  if (present(appendable) .or. present(deflate) .or. present(unsigned)) error = 1_I4P
  if (present(comm) .or. present(chunk_bytes)) error = 1_I4P
#endif
  endfunction FRONT_WRITE
#undef FRONT_WRITE
#undef WORKER_WRITE
#undef VARTYPE
