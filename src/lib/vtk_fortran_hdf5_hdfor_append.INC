  ! VTKFortran, HDF5 by HDFor: the front end of the appends of an integer kind (VARTYPE)
  function FRONT_APPEND(loc_id, name, x, dims, unsigned, comm) result(error)
  !< Append integers to a growing dataset; `dims` is the shape of the values appended, Fortran order.
  !< They are converted to the kind of the dataset (`unsigned` is the dataset's own,
  !< kind of the dataset (`unsigned` is the dataset's own, given when it was created).
  integer(hid_kind), intent(in)           :: loc_id   !< Parent (file or group).
  character(*),      intent(in)           :: name     !< Dataset name.
  VARTYPE,           intent(in), target   :: x(*)     !< Values appended, any rank.
  integer(I8P),      intent(in)           :: dims(:)  !< Shape of the values appended, Fortran order.
  logical,           intent(in), optional :: unsigned !< The values are the bits of the unsigned type of the same.
  integer(I4P),      intent(in), optional :: comm !< MPI communicator: every rank appends its values, in rank order.
  integer(I4P)                            :: error    !< Error status.

#ifdef VTKFORTRAN_USE_HDF5
  error = WORKER_APPEND(loc_id, name, x, dims, comm)
  if (present(unsigned)) error = error + 0_I4P
#else
  error = 1_I4P
  if (present(unsigned) .or. present(comm)) error = 1_I4P
#endif
  endfunction FRONT_APPEND
#undef FRONT_APPEND
#undef WORKER_APPEND
#undef VARTYPE
