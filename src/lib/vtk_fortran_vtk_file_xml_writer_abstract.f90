!< VTK file abstract XML writer.
module vtk_fortran_vtk_file_xml_writer_abstract
!< VTK file abstract XML writer.
use foxy
use penf
use stringifor
use vtk_fortran_parameters
use vtk_fortran_vtk_writer_abstract

implicit none
private
public :: xml_writer_abstract
public :: attr_text
public :: real_values

character(len=1), parameter :: QUOTE_MARK = achar(1) !< A `"` of a user value inside an attribute string (`attr_text`).

type, abstract, extends(vtk_writer_abstract) :: xml_writer_abstract
  !< VTK file abstract XML writer.
  type(string)  :: format_ch                       !< Output format, string code.
  type(string)  :: topology                        !< Mesh topology.
  integer(I4P)  :: ghost_level=0_I4P               !< Ghost level of parallel (P*) topologies.
  type(string)  :: data_type_override              !< If set, type of the next DataArray tag (then unset).
  type(string)  :: tag_name_override               !< If set, element name of the next DataArray tag (then unset).
  integer(I8P)  :: tuples_override=-1_I8P          !< If >= 0, number of tuples of the next DataArray tag (then unset).
  character(len=:), allocatable :: component_names !< Names of the components of the next DataArray, NUL ended (then unset).
  integer(I8P)  :: ioffset=0_I8P                   !< Offset count.
  integer(I4P)  :: xml=0_I4P                       !< XML Logical unit.
  integer(I4P), allocatable :: vtm_index(:)       !< Next child index of each open level of a multi-block file.
  logical,      allocatable :: vtm_piece(:)       !< Each open level is a Piece (a vtkMultiPieceDataSet), not a Block.
  integer(I4P)  :: error=0_I4P                     !< IO Error status.
  type(xml_writer) :: writer                       !< FoXy streaming writer (on the file unit, or on memory if volatile).
  logical       :: is_volatile=.false.             !< Flag to check volatile writer.
  ! a Table (`.vtt`): its columns are buffered in memory, its Piece tag (counts of rows and columns) written at the close
  type(xml_writer) :: table_writer                 !< The file writer, kept while the columns go to memory.
  integer(I8P)  :: n_tuples=-1_I8P                 !< Tuples of the DataArray being written (set by each write_dataarray).
  integer(I8P)  :: table_rows=-1_I8P               !< Rows of the columns of a Table, -1 before the first column.
  integer(I4P)  :: table_columns=0_I4P             !< Columns of a Table written.
  logical       :: is_row_open=.false.             !< The columns of a Table are being written (location row open).
  logical       :: is_rows_written=.false.         !< The columns of the Table are written (one RowData).
  ! a HyperTreeGrid (`.htg`): its element opened by write_piece, its trees kept until its cell data (or the piece end)
  logical       :: is_htg_open=.false.             !< The HyperTreeGrid element is written.
  logical       :: is_htg_trees=.false.            !< Its Trees element is written.
  integer(I4P)  :: htg_dims(3)=1_I4P               !< Points of the root grid along each axis.
  character(len=:), allocatable :: htg_normals     !< Cell array of the interface normals (empty: none).
  character(len=:), allocatable :: htg_intercepts  !< Cell array of the interface intercepts.
  integer(I8P), allocatable :: htg_ids(:)          !< Ids of the trees written (their root cells).
  integer(I8P), allocatable :: htg_depths(:)       !< Depth of each tree.
  integer(I8P), allocatable :: htg_counts(:)       !< Cells of each depth of each tree.
  logical,      allocatable :: htg_bits(:)         !< Descriptors of the trees, one after the other.
  logical,      allocatable :: htg_mask(:)         !< Mask of the cells of the trees.
  logical       :: htg_has_mask=.false.            !< A tree has a mask.
  contains
    ! public methods (some deferred)
    procedure,                                 pass(self) :: close_xml_file               !< Close xml file.
    procedure,                                 pass(self) :: open_xml_file                !< Open xml file.
    procedure,                                 pass(self) :: free                         !< Free allocated memory.
    procedure,                                 pass(self) :: get_xml_volatile             !< Return the XML volatile string file.
    procedure,                                 pass(self) :: write_polydata_cells         !< Write cell blocks of polydata.
    procedure,                                 pass(self) :: write_step                   !< Start a time step (VTKHDF only).
    procedure,                                 pass(self) :: write_level                  !< Start an AMR level (VTKHDF only).
    procedure,                                 pass(self) :: write_tree                   !< Write a hyper tree.
    procedure,                                 pass(self) :: set_interface                !< HyperTreeGrid interface.
    procedure,                                 pass(self) :: htg_finish                   !< Close a HyperTreeGrid at finalize.
    procedure, private,                        pass(self) :: htg_trees                    !< Write the Trees of a HyperTreeGrid.
    procedure, private,                        pass(self) :: htg_bit_array                !< Write a Bit DataArray.
    procedure, private,                        pass(self) :: htg_attributes               !< Attributes of a HyperTreeGrid.
    procedure,                                 pass(self) :: write_dataarray_location_tag !< Write dataarray location tag.
    procedure,                                 pass(self) :: write_dataarray_tag          !< Write dataarray tag.
    procedure,                                 pass(self) :: write_dataarray_tag_appended !< Write dataarray appended tag.
    procedure,                                 pass(self) :: write_end_tag                !< Write `</tag_name>` end tag.
    procedure,                                 pass(self) :: write_header_tag             !< Write header tag.
    procedure,                                 pass(self) :: write_parallel_open_block    !< Write parallel open block.
    procedure,                                 pass(self) :: write_parallel_close_block   !< Write parallel close block.
    procedure,                                 pass(self) :: write_parallel_dataarray     !< Write parallel dataarray.
    procedure,                                 pass(self) :: write_parallel_geo           !< Write parallel geo.
    procedure,                                 pass(self) :: write_self_closing_tag       !< Write self closing tag.
    procedure,                                 pass(self) :: write_start_tag              !< Write start tag.
    procedure,                                 pass(self) :: write_tag                    !< Write tag.
    procedure,                                 pass(self) :: write_attributes             !< Write the attributes of a tag.
    procedure,                                 pass(self) :: is_table_column              !< Check a column of a Table.
    procedure,                                 pass(self) :: write_table_rows             !< Open or close the rows of a Table.
    procedure,                                 pass(self) :: write_topology_tag           !< Write topology tag.
    procedure,                                 pass(self) :: image_attributes             !< Return ImageData attributes.
    generic :: write_parallel_block_files =>     &
               write_parallel_block_file,        &
               write_parallel_block_files_array, &
               write_parallel_block_files_string !< Write block list of files.
    ! deferred methods
    procedure(write_dataarray_appended_interface),   deferred, pass(self) :: write_dataarray_appended   !< Write appended.
    ! private methods
    procedure, pass(self) :: write_dataarray_unsigned_I1P      !< Write data (array) as UInt8.
    procedure, pass(self) :: write_dataarray_unsigned_I2P      !< Write data (array) as UInt16.
    procedure, pass(self) :: write_dataarray_unsigned_I4P      !< Write data (array) as UInt32.
    procedure, pass(self) :: write_dataarray_unsigned_I8P      !< Write data (array) as UInt64.
    procedure, pass(self) :: write_fielddata1_rank0            !< Write FieldData tag (data 1, rank 0).
    procedure, pass(self) :: write_fielddata1_rank1            !< Write FieldData tag (data 1, rank 1).
    procedure, pass(self), private :: write_fielddata_strings           !< Write FieldData tag (strings).
    procedure, pass(self) :: write_dataarray_strings           !< Write a string array (point, cell data, Table column).
    procedure, pass(self) :: set_component_names               !< Name the components of the next DataArray.
    procedure, pass(self), private :: component_names_attributes !< The ComponentName<i> attributes of the next DataArray.
    procedure, pass(self) :: write_fielddata1_rank2            !< Write FieldData tag (several components).
    procedure, pass(self), private :: dataarray_tag_overrides           !< Apply the one-shot overrides of DataArray tag.
    procedure, pass(self), private :: next_vtm_index                    !< Return (and count) the next multi-block child index.
    procedure, pass(self) :: write_fielddata_tag               !< Write FieldData tag.
    procedure, pass(self) :: write_geo_strg_data1_rank2_R8P    !< Write **StructuredGrid** mesh (data 1, rank 2, R8P).
    procedure, pass(self) :: write_geo_strg_data1_rank2_R4P    !< Write **StructuredGrid** mesh (data 1, rank 2, R4P).
    procedure, pass(self) :: write_geo_strg_data1_rank4_R8P    !< Write **StructuredGrid** mesh (data 1, rank 4, R8P).
    procedure, pass(self) :: write_geo_strg_data1_rank4_R4P    !< Write **StructuredGrid** mesh (data 1, rank 4, R4P).
    procedure, pass(self) :: write_geo_strg_data3_rank1_R8P    !< Write **StructuredGrid** mesh (data 3, rank 1, R8P).
    procedure, pass(self) :: write_geo_strg_data3_rank1_R4P    !< Write **StructuredGrid** mesh (data 3, rank 1, R4P).
    procedure, pass(self) :: write_geo_strg_data3_rank3_R8P    !< Write **StructuredGrid** mesh (data 3, rank 3, R8P).
    procedure, pass(self) :: write_geo_strg_data3_rank3_R4P    !< Write **StructuredGrid** mesh (data 3, rank 3, R4P).
    procedure, pass(self) :: write_geo_rect_data3_rank1_R8P    !< Write **RectilinearGrid** mesh (data 3, rank 1, R8P).
    procedure, pass(self) :: write_geo_rect_data3_rank1_R4P    !< Write **RectilinearGrid** mesh (data 3, rank 1, R4P).
    procedure, pass(self) :: write_geo_unst_data1_rank2_R8P    !< Write **UnstructuredGrid** mesh (data 1, rank 2, R8P).
    procedure, pass(self) :: write_geo_unst_data1_rank2_R4P    !< Write **UnstructuredGrid** mesh (data 1, rank 2, R4P).
    procedure, pass(self) :: write_geo_unst_data3_rank1_R8P    !< Write **UnstructuredGrid** mesh (data 3, rank 1, R8P).
    procedure, pass(self) :: write_geo_unst_data3_rank1_R4P    !< Write **UnstructuredGrid** mesh (data 3, rank 1, R4P).
    procedure, pass(self) :: write_geo_unst_data1_rank2_R8P_I8P !< Write **UnstructuredGrid** mesh, I8P counts.
    procedure, pass(self) :: write_geo_unst_data1_rank2_R4P_I8P !< Write **UnstructuredGrid** mesh, I8P counts.
    procedure, pass(self) :: write_geo_unst_data3_rank1_R8P_I8P !< Write **UnstructuredGrid** mesh, I8P counts.
    procedure, pass(self) :: write_geo_unst_data3_rank1_R4P_I8P !< Write **UnstructuredGrid** mesh, I8P counts.
    procedure, pass(self) :: write_connectivity_I4P            !< Write connectivity (I4P ids).
    procedure, pass(self) :: write_connectivity_I8P            !< Write connectivity (I8P ids).
    procedure, pass(self) :: write_piece_start_tag             !< Write `<Piece ...>` start tag.
    procedure, pass(self) :: write_piece_start_tag_unst        !< Write `<Piece ...>` start tag for unstructured topology.
    procedure, pass(self) :: write_piece_start_tag_poly        !< Write `<Piece ...>` start tag for polydata topology.
    procedure, pass(self) :: write_piece_start_tag_unst_I8P    !< Write `<Piece ...>` start tag, unstructured, I8P counts.
    procedure, pass(self) :: write_piece_start_tag_poly_I8P    !< Write `<Piece ...>` start tag, polydata, I8P counts.
    procedure, pass(self) :: write_piece_end_tag               !< Write `</Piece>` end tag.
    procedure, pass(self), private :: write_parallel_block_file         !< Write single file that belong to the current block.
    procedure, pass(self), private :: write_parallel_block_files_array  !< Write block list of files (array input).
    procedure, pass(self), private :: write_parallel_block_files_string !< Write block list of files (string input).
endtype xml_writer_abstract

abstract interface
  subroutine write_dataarray_appended_interface(self)
  !< Write `<AppendedData...>...</AppendedData>` tag.
  import :: xml_writer_abstract
  class(xml_writer_abstract), intent(inout) :: self !< Writer.
  endsubroutine write_dataarray_appended_interface
endinterface

contains
   ! files methods
   subroutine close_xml_file(self)
   !< Close XML file.
   class(xml_writer_abstract), intent(inout) :: self !< Writer.

   call self%writer%close(iostat=self%error)
   if (.not.self%is_volatile) then
      if (self%error==0) then
         close(unit=self%xml, iostat=self%error)
      else
         close(unit=self%xml) ! the first error is kept
      endif
   endif
   endsubroutine close_xml_file

   subroutine open_xml_file(self, filename)
   !< Open XML file.
   class(xml_writer_abstract), intent(inout) :: self     !< Writer.
   character(*),               intent(in)    :: filename !< File name.

   if (.not.self%is_volatile) then
      open(newunit=self%xml,             &
           file=trim(adjustl(filename)), &
           form='UNFORMATTED',           &
           access='STREAM',              &
           action='WRITE',               &
           status='REPLACE',             &
           iostat=self%error)
      if (self%error==0) call self%writer%open(unit=self%xml, iostat=self%error)
   else
      call self%writer%open(iostat=self%error)
   endif
   endsubroutine open_xml_file

   elemental subroutine free(self, error)
   !< Free allocated memory.
   class(xml_writer_abstract), intent(inout)         :: self  !< Writer.
   integer(I4P),               intent(out), optional :: error !< Error status.

   call self%format_ch%free
   call self%topology%free
   self%ioffset=0_I8P
   self%xml=0_I4P
   if (allocated(self%vtm_index)) deallocate(self%vtm_index)
   if (allocated(self%vtm_piece)) deallocate(self%vtm_piece)
   self%error=0_I4P
   self%is_volatile=.false.
   self%n_tuples=-1_I8P
   self%table_rows=-1_I8P
   self%table_columns=0_I4P
   self%is_row_open=.false.
   self%is_rows_written=.false.
   endsubroutine free

   pure subroutine get_xml_volatile(self, xml_volatile, error)
   !< Return the eventual XML volatile string file.
   class(xml_writer_abstract), intent(in)               :: self         !< Writer.
   character(len=:),           intent(out), allocatable :: xml_volatile !< XML volatile file.
   integer(I4P),               intent(out), optional    :: error        !< Error status.

   if (self%is_volatile) then
      xml_volatile = self%writer%string()
   endif
   endsubroutine get_xml_volatile

   ! tag methods
   subroutine write_end_tag(self, name)
   !< Write `</tag_name>` end tag.
   class(xml_writer_abstract), intent(inout) :: self !< Writer.
   character(*),               intent(in)    :: name !< Tag name.

   call self%writer%end(name=name, iostat=self%error)
   endsubroutine write_end_tag

   subroutine write_header_tag(self)
   !< Write header tag.
   !<
   !< The header_type (bytes count width) is always declared; when the binary data are compressed, the compressor is declared
   !< too: compressor="vtkZLibDataCompressor" header_type="UInt32".
   class(xml_writer_abstract), intent(inout) :: self !< Writer.

   call self%writer%declaration(iostat=self%error)
   call self%writer%start(name='VTKFile', iostat=self%error)
   call self%writer%attribute(name='type', value=self%topology%chars(), iostat=self%error)
   ! version 1.1 for an OverlappingAMR: amr_box in cells (VTK reads 1.0 as the former vtkHierarchicalBoxDataSet layout);
   ! 2.0 for a HyperTreeGrid: the layout VTK 9.7.2 writes (Trees with DepthPerTree, NumberOfVerticesPerDepth, ...)
   if (self%topology == 'vtkOverlappingAMR') then
      call self%writer%attribute(name='version', value='1.1', iostat=self%error)
   elseif (self%topology == 'HyperTreeGrid') then
      call self%writer%attribute(name='version', value='2.0', iostat=self%error)
   else
      call self%writer%attribute(name='version', value='1.0', iostat=self%error)
   endif
   if (endian==endianL) then
      call self%writer%attribute(name='byte_order', value='LittleEndian', iostat=self%error)
   else
      call self%writer%attribute(name='byte_order', value='BigEndian', iostat=self%error)
   endif
   if (self%is_compressed) call self%writer%attribute(name='compressor', value='vtkZLibDataCompressor', iostat=self%error)
   call self%writer%attribute(name='header_type', value=trim(merge('UInt64', 'UInt32', self%is_uint64)), iostat=self%error)
   endsubroutine write_header_tag

   subroutine write_self_closing_tag(self, name, attributes)
   !< Write `<tag_name.../>` self closing tag.
   class(xml_writer_abstract), intent(inout)        :: self       !< Writer.
   character(*),               intent(in)           :: name       !< Tag name.
   character(*),               intent(in), optional :: attributes !< Tag attributes.

   call self%writer%start(name=name, iostat=self%error)
   if (present(attributes)) call self%write_attributes(attributes=attributes)
   call self%writer%end(name=name, iostat=self%error)
   endsubroutine write_self_closing_tag

   subroutine write_start_tag(self, name, attributes)
   !< Write `<tag_name...>` start tag.
   class(xml_writer_abstract), intent(inout)        :: self       !< Writer.
   character(*),               intent(in)           :: name       !< Tag name.
   character(*),               intent(in), optional :: attributes !< Tag attributes.

   call self%writer%start(name=name, iostat=self%error)
   if (present(attributes)) call self%write_attributes(attributes=attributes)
   call self%writer%flush(iostat=self%error) ! an explicit start tag: written now, its end tag on its own line
   endsubroutine write_start_tag

   subroutine write_tag(self, name, attributes, content)
   !< Write `<tag_name...>...</tag_name>` tag.
   class(xml_writer_abstract), intent(inout)        :: self       !< Writer.
   character(*),               intent(in)           :: name       !< Tag name.
   character(*),               intent(in), optional :: attributes !< Tag attributes.
   character(*),               intent(in), optional :: content    !< Tag content.

   call self%writer%start(name=name, iostat=self%error)
   if (present(attributes)) call self%write_attributes(attributes=attributes)
   if (present(content)) call self%writer%raw(content, is_block=.true., iostat=self%error)
   call self%writer%end(name=name, iostat=self%error)
   endsubroutine write_tag

   pure function attr_text(value) result(text)
   !< A user value (a name, a file) for an attribute string of `write_attributes`: trimmed and adjusted, every `"` given
   !< as `QUOTE_MARK` (a control character, never in an XML 1.0 document), turned back into `"` by `write_attributes`.
   character(*), intent(in)      :: value !< User value.
   character(len=:), allocatable :: text  !< Value for an attribute string.
   integer                       :: c     !< Counter.

   text = trim(adjustl(value))
   do c=1, len(text)
      if (text(c:c) == '"') text(c:c) = QUOTE_MARK
   enddo
   endfunction attr_text

   pure function quotes_back(value) result(text)
   !< An attribute value of `write_attributes` with each `QUOTE_MARK` turned back into `"`.
   character(*), intent(in)      :: value !< Attribute value.
   character(len=:), allocatable :: text  !< Value.
   integer                       :: c     !< Counter.

   text = value
   do c=1, len(text)
      if (text(c:c) == QUOTE_MARK) text(c:c) = '"'
   enddo
   endfunction quotes_back

   subroutine write_attributes(self, attributes)
   !< Write the attributes of the pending start tag, given as a `name="value" ...` string.
   !<
   !< A `"` of a user value (a name, a file) is given as `QUOTE_MARK` (`attr_text`), so that it does not end the value:
   !< it is turned back into `"` here, and FoXy writes it as `&quot;`.
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   character(*),               intent(in)    :: attributes !< Tag attributes, `name="value"` pairs.
   integer(I4P)                              :: c          !< Current position.
   integer(I4P)                              :: e          !< Position of `=` or of the closing quote.
   character(len=:), allocatable             :: name       !< Attribute name.

   c = 1
   do
      do while (c <= len(attributes))
         if (attributes(c:c) /= ' ') exit
         c = c + 1
      enddo
      if (c > len(attributes)) exit
      e = index(attributes(c:), '=')
      if (e == 0) exit
      name = trim(attributes(c:c+e-2))
      c = c + e ! the quote
      if (c > len(attributes)) exit
      e = index(attributes(c+1:), attributes(c:c))
      if (e == 0) exit
      call self%writer%attribute(name=name, value=quotes_back(trim(adjustl(attributes(c+1:c+e-1)))), iostat=self%error)
      c = c + e + 1
   enddo
   endsubroutine write_attributes

   subroutine write_topology_tag(self, nx1, nx2, ny1, ny2, nz1, nz2, mesh_kind)
   !< Write XML topology tag.
   class(xml_writer_abstract), intent(inout)        :: self      !< Writer.
   integer(I4P),               intent(in), optional :: nx1       !< Initial node of x axis.
   integer(I4P),               intent(in), optional :: nx2       !< Final node of x axis.
   integer(I4P),               intent(in), optional :: ny1       !< Initial node of y axis.
   integer(I4P),               intent(in), optional :: ny2       !< Final node of y axis.
   integer(I4P),               intent(in), optional :: nz1       !< Initial node of z axis.
   integer(I4P),               intent(in), optional :: nz2       !< Final node of z axis.
   character(*),               intent(in), optional :: mesh_kind !< Kind of mesh data: Float64, Float32, ecc.
   type(string)                                     :: buffer    !< Buffer string.

   buffer = ''
   if (self%topology == 'HyperTreeGrid') then ! its element is written by write_piece (set_interface may come before)
      self%htg_dims = 1_I4P
      self%is_htg_open = .false. ; self%is_htg_trees = .false. ; self%htg_has_mask = .false.
      self%htg_normals = '' ; self%htg_intercepts = ''
      self%htg_ids = [integer(I8P) ::] ; self%htg_depths = [integer(I8P) ::] ; self%htg_counts = [integer(I8P) ::]
      self%htg_bits = [logical ::] ; self%htg_mask = [logical ::]
      if (.not.(present(nx1) .and. present(nx2) .and. present(ny1) .and. present(ny2) .and. present(nz1) .and. &
                present(nz2))) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: a HyperTreeGrid needs the extent of its root grid'
         self%error = 1_I4P
         return
      endif
      self%htg_dims = [nx2 - nx1 + 1, ny2 - ny1 + 1, nz2 - nz1 + 1]
      return
   endif
   select case(self%topology%chars())
   case('RectilinearGrid', 'StructuredGrid')
      buffer = 'WholeExtent="'//                             &
               trim(str(n=nx1))//' '//trim(str(n=nx2))//' '//&
               trim(str(n=ny1))//' '//trim(str(n=ny2))//' '//&
               trim(str(n=nz1))//' '//trim(str(n=nz2))//'"'
   case('PRectilinearGrid', 'PStructuredGrid')
      buffer = 'WholeExtent="'//                             &
               trim(str(n=nx1))//' '//trim(str(n=nx2))//' '//&
               trim(str(n=ny1))//' '//trim(str(n=ny2))//' '//&
               trim(str(n=nz1))//' '//trim(str(n=nz2))//'" GhostLevel="'//trim(str(self%ghost_level, .true.))//'"'
   case('PUnstructuredGrid', 'PPolyData')
      buffer = 'GhostLevel="'//trim(str(self%ghost_level, .true.))//'"'
   case('vtkOverlappingAMR') ! a .vthb (vtm_file): the origin, and the grid description (XYZ, XY, ...) as mesh_kind
      buffer = 'origin="'//real_values(self%origin)//'"'
      if (present(mesh_kind)) buffer = buffer%chars()//' grid_description="'//trim(mesh_kind)//'"'
   case('ImageData')
      buffer = 'WholeExtent="'//                             &
               trim(str(n=nx1))//' '//trim(str(n=nx2))//' '//&
               trim(str(n=ny1))//' '//trim(str(n=ny2))//' '//&
               trim(str(n=nz1))//' '//trim(str(n=nz2))//'"'//self%image_attributes()
   case('PImageData')
      buffer = 'WholeExtent="'//                             &
               trim(str(n=nx1))//' '//trim(str(n=nx2))//' '//&
               trim(str(n=ny1))//' '//trim(str(n=ny2))//' '//&
               trim(str(n=nz1))//' '//trim(str(n=nz2))//'" GhostLevel="'//trim(str(self%ghost_level, .true.))//'"'// &
               self%image_attributes()
   endselect
   call self%write_start_tag(name=self%topology%chars(), attributes=buffer%chars())
   ! parallel topologies peculiars
   select case(self%topology%chars())
   case('PRectilinearGrid')
      if (.not.present(mesh_kind)) then
         self%error = 1
         return
      endif
      call self%write_start_tag(name='PCoordinates')
      call self%write_self_closing_tag(name='PDataArray', attributes='type="'//trim(mesh_kind)//'"')
      call self%write_self_closing_tag(name='PDataArray', attributes='type="'//trim(mesh_kind)//'"')
      call self%write_self_closing_tag(name='PDataArray', attributes='type="'//trim(mesh_kind)//'"')
      call self%write_end_tag(name='PCoordinates')
   case('PStructuredGrid', 'PUnstructuredGrid', 'PPolyData')
      if (.not.present(mesh_kind)) then
         self%error = 1
         return
      endif
      call self%write_start_tag(name='PPoints')
      call self%write_self_closing_tag(name='PDataArray', &
                                       attributes='type="'//trim(mesh_kind)//'" NumberOfComponents="3" Name="Points"')
      call self%write_end_tag(name='PPoints')
   endselect
   endsubroutine write_topology_tag

   function image_attributes(self) result(attributes)
   !< Return the ` Origin="..." Spacing="..." [Direction="..."]` attributes of ImageData topologies.
   !<
   !< Values are written in the shortest form that reads back exactly.
   class(xml_writer_abstract), intent(in) :: self       !< Writer.
   character(len=:), allocatable          :: attributes !< Attributes, with a leading blank.

   attributes = ' Origin="'//real_values(self%origin)//'" Spacing="'//real_values(self%spacing)//'"'
   if (self%is_direction_set) attributes = attributes//' Direction="'//real_values(self%direction)//'"'
   endfunction image_attributes

   function real_values(x) result(values)
   !< Return space separated values, in the shortest form that reads back exactly, without the `+` of positive values
   !< (PENF `no_sign` would drop `-` too).
   real(R8P), intent(in)         :: x(:)   !< Values.
   character(len=:), allocatable :: values !< Space separated values.
   character(len=:), allocatable :: value  !< One value.
   integer                       :: i      !< Counter.

   values = ''
   do i=1, size(x)
      value = trim(str(n=x(i), compact=.true.))
      if (value(1:1) == '+') value = value(2:)
      values = values//' '//value
   enddo
   if (len(values) > 0) values = values(2:)
   endfunction real_values

   ! write_dataarray
   subroutine write_dataarray_tag(self, data_type, number_of_components, data_name, data_content, is_tuples)
   !< Write `<DataArray...>...</DataArray>` tag.
   class(xml_writer_abstract), intent(inout)        :: self                 !< Writer.
   character(*),               intent(in)           :: data_type            !< Type of dataarray.
   integer(I4P),               intent(in)           :: number_of_components !< Number of dataarray components.
   character(*),               intent(in)           :: data_name            !< Data name.
   character(*),               intent(in), optional :: data_content         !< Data content.
   logical,                    intent(in), optional :: is_tuples            !< Use "NumberOfTuples".
   type(string)                                     :: tag_attributes       !< Tag attributes.
   logical                                          :: is_tuples_           !< Use "NumberOfTuples".
   character(len=:), allocatable                    :: data_type_           !< Type of dataarray, actually written.
   character(len=:), allocatable                    :: tag_name             !< Element name, actually written.
   character(len=:), allocatable                    :: count                !< Components (or tuples) count, actually written.
   character(len=:), allocatable                    :: names_attributes     !< ComponentName<i> attributes, if any.

   if (.not.self%is_table_column(data_name)) return
   call self%dataarray_tag_overrides(data_type=data_type, number_of_components=number_of_components, &
                                     tag_name=tag_name, data_type_=data_type_, count=count)
   ! taken before the tag text: the function forgets the names (it undefines part of self), and self%format_ch is in
   ! that statement (F2023 10.1.4)
   names_attributes = self%component_names_attributes()
   is_tuples_ = .false.
   if (present(is_tuples)) is_tuples_ = is_tuples
   if (is_tuples_) then
      tag_attributes = 'type="'//data_type_//             &
        components_of(number_of_components)//'" NumberOfTuples="'//count// &
        '" Name="'//attr_text(data_name)//                          &
        names_attributes//'" format="'//self%format_ch//'"'
   else
      tag_attributes = 'type="'//data_type_//                 &
        '" NumberOfComponents="'//count// &
        '" Name="'//attr_text(data_name)//                              &
        names_attributes//'" format="'//self%format_ch//'"'
   endif
   ! content streamed as is between start and end tags: no copy of it (issue #70)
   call self%write_tag(name=tag_name, attributes=tag_attributes%chars(), content=data_content)
   endsubroutine write_dataarray_tag

   subroutine write_dataarray_tag_appended(self, data_type, number_of_components, data_name, is_tuples)
   !< Write `<DataArray.../>` tag.
   class(xml_writer_abstract), intent(inout)        :: self                 !< Writer.
   character(*),               intent(in)           :: data_type            !< Type of dataarray.
   integer(I4P),               intent(in)           :: number_of_components !< Number of dataarray components.
   character(*),               intent(in)           :: data_name            !< Data name.
   logical,                    intent(in), optional :: is_tuples            !< Use "NumberOfTuples".
   type(string)                                     :: tag_attributes       !< Tag attributes.
   logical                                          :: is_tuples_           !< Use "NumberOfTuples".
   character(len=:), allocatable                    :: data_type_           !< Type of dataarray, actually written.
   character(len=:), allocatable                    :: tag_name             !< Element name, actually written.
   character(len=:), allocatable                    :: count                !< Components (or tuples) count, actually written.
   character(len=:), allocatable                    :: names_attributes     !< ComponentName<i> attributes, if any.

   if (.not.self%is_table_column(data_name)) return
   call self%dataarray_tag_overrides(data_type=data_type, number_of_components=number_of_components, &
                                     tag_name=tag_name, data_type_=data_type_, count=count)
   ! taken before the tag text: the function forgets the names (it undefines part of self), and self%format_ch is in
   ! that statement (F2023 10.1.4)
   names_attributes = self%component_names_attributes()
   is_tuples_ = .false.
   if (present(is_tuples)) is_tuples_ = is_tuples
   if (is_tuples_) then
      tag_attributes =  'type="'//data_type_//            &
        components_of(number_of_components)//'" NumberOfTuples="'//count// &
        '" Name="'//attr_text(data_name)//                          &
        names_attributes//'" format="'//self%format_ch// &
        '" offset="'//trim(str(self%ioffset, .true.))//'"'
   else
      tag_attributes = 'type="'//data_type_//                 &
        '" NumberOfComponents="'//count// &
        '" Name="'//attr_text(data_name)//                              &
        names_attributes//'" format="'//self%format_ch// &
        '" offset="'//trim(str(self%ioffset, .true.))//'"'
   endif
   call self%write_self_closing_tag(name=tag_name, attributes=tag_attributes%chars())
   endsubroutine write_dataarray_tag_appended

   pure function components_of(number_of_components) result(attribute)
   !< `" NumberOfComponents="n` for a tuples-counted DataArray (field data) of more than one component, empty otherwise (the
   !< bytes of the one-component tags unchanged).
   integer(I4P), intent(in)      :: number_of_components !< Number of components.
   character(len=:), allocatable :: attribute            !< Attribute text, to put after the type value.

   attribute = ''
   if (number_of_components > 1) attribute = '" NumberOfComponents="'//trim(str(number_of_components, .true.))
   endfunction components_of

   function component_names_attributes(self) result(attributes)
   !< The `ComponentName<i>` attributes of the names set by `set_component_names` (then unset), as VTK writes them, to put
   !< after the value of Name; empty if none.
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   character(len=:), allocatable             :: attributes !< Attributes text.
   integer(I4P)                              :: first, c, i !< Positions, counter.

   attributes = ''
   if (.not.allocated(self%component_names)) return
   first = 1 ; i = 0
   do c=1, len(self%component_names)
      if (self%component_names(c:c) /= achar(0)) cycle
      attributes = attributes//'" ComponentName'//trim(str(i, .true.))//'="'//attr_text(self%component_names(first:c-1))
      i = i + 1 ; first = c + 1
   enddo
   deallocate(self%component_names)
   endfunction component_names_attributes

   subroutine dataarray_tag_overrides(self, data_type, number_of_components, tag_name, data_type_, count)
   !< Return element name, type and count of the next DataArray tag, applying (then unsetting) the one-shot overrides.
   !<
   !< The overrides let a caller tag specially one array written through the generic DataArray writers: cell types as UInt8,
   !< strings as `<Array type="String" NumberOfTuples="n">` (bytes written as Int8), field data arrays with their tuples count.
   class(xml_writer_abstract),    intent(inout) :: self                 !< Writer.
   character(*),                  intent(in)    :: data_type            !< Type of dataarray.
   integer(I4P),                  intent(in)    :: number_of_components !< Number of dataarray components.
   character(len=:), allocatable, intent(out)   :: tag_name             !< Element name.
   character(len=:), allocatable, intent(out)   :: data_type_           !< Type of dataarray.
   character(len=:), allocatable, intent(out)   :: count                !< Components (or tuples) count.

   tag_name = 'DataArray'
   if (self%tag_name_override%is_allocated()) then
      tag_name = self%tag_name_override%chars()
      call self%tag_name_override%free
   endif
   data_type_ = trim(adjustl(data_type))
   if (self%data_type_override%is_allocated()) then
      data_type_ = self%data_type_override%chars()
      call self%data_type_override%free
   endif
   count = trim(str(number_of_components, .true.))
   if (self%tuples_override >= 0_I8P) then
      count = trim(str(self%tuples_override, .true.))
      self%tuples_override = -1_I8P
   endif
   endsubroutine dataarray_tag_overrides

   function is_table_column(self, data_name) result(is_ok)
   !< Inside the rows of a Table (`write_dataarray(location='row', action='open')`), count the column being written and
   !< check its rows against those of the first column (refused, with a message, otherwise: no DataArray written); true
   !< outside a Table too.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Name of the column.
   logical                                   :: is_ok     !< The DataArray is written.

   integer(I8P)                              :: rows      !< Rows of the column.

   is_ok = .true.
   if (self%topology == 'HyperTreeGrid' .and. self%is_htg_trees .and. self%tuples_override < 0_I8P) then
      ! a cell array of a HyperTreeGrid: one value per cell of its trees
      if (self%n_tuples /= sum(self%htg_counts)) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the cell array '//trim(adjustl(data_name))//' has '// &
                              trim(str(n=self%n_tuples, no_sign=.true.))//' values, the trees '// &
                              trim(str(n=sum(self%htg_counts), no_sign=.true.))//' cells'
         self%error = 1_I4P
         is_ok = .false.
         if (allocated(self%component_names)) deallocate(self%component_names) ! one-shot: not for the next array
      endif
      return
   endif
   if (.not.self%is_row_open) return
   rows = self%n_tuples
   if (self%tuples_override >= 0_I8P) rows = self%tuples_override ! a column of strings: one per row, not per byte
   if (self%table_rows >= 0_I8P .and. rows /= self%table_rows) then
      write(stderr, '(A)') 'error: VTKFortran XML writer: the column '//trim(adjustl(data_name))//' has '// &
                           trim(str(n=rows, no_sign=.true.))//' rows, the other columns '// &
                           trim(str(n=self%table_rows, no_sign=.true.))
      self%error = 1_I4P
      is_ok = .false.
      if (allocated(self%component_names)) deallocate(self%component_names) ! one-shot: not for the next array
      return
   endif
   self%table_rows = rows
   self%table_columns = self%table_columns + 1_I4P
   endfunction is_table_column

   function write_table_rows(self, action) result(error)
   !< Open (`action` OPEN) or close (CLOSE) the rows of a Table: one `<Piece NumberOfCols NumberOfRows><RowData>`, the
   !< columns (DataArray, every kind and number of components, the same rows) written in between. They are buffered in
   !< memory (a FoXy writer on memory) while the file writer is kept: at the close their counts are known, the Piece
   !< tag is written and the columns after it.
   class(xml_writer_abstract), intent(inout) :: self    !< Writer.
   character(*),               intent(in)    :: action  !< OPEN or CLOSE.
   integer(I4P)                              :: error   !< Error status.
   character(len=:), allocatable             :: columns  !< The RowData element, written in memory.
   character(len=:), allocatable             :: indented !< The same, indented as a child of Piece.
   integer(I8P)                              :: first    !< First character of a line.
   integer(I8P)                              :: c        !< Length of a line, its new line included.

   error = 1_I4P
   if (self%topology /= 'Table') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: location row is for a Table'
      return
   endif
   select case(action)
   case('OPEN')
      if (self%is_row_open .or. self%is_rows_written) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: a Table has one RowData (location row opened once)'
         return
      endif
      self%table_writer = self%writer
      call self%writer%open(iostat=self%error)
      if (self%error == 0) call self%writer%start(name='RowData', iostat=self%error)
      self%table_rows = -1_I8P
      self%table_columns = 0_I4P
      self%is_row_open = .true.
   case('CLOSE')
      if (.not.self%is_row_open) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: location row closed but not open'
         return
      endif
      call self%writer%close(iostat=self%error)
      columns = self%writer%string()
      self%writer = self%table_writer
      self%is_row_open = .false.
      self%is_rows_written = .true.
      if (self%error /= 0) return
      call self%write_start_tag(name='Piece', attributes='NumberOfCols="'//trim(str(n=self%table_columns, no_sign=.true.))// &
                                '" NumberOfRows="'//trim(str(n=max(self%table_rows, 0_I8P), no_sign=.true.))//'"')
      ! the RowData element as written in memory (from depth 0), indented as a child of Piece
      do while (len(columns) > 0)
         if (columns(len(columns):) /= new_line('a')) exit
         columns = columns(:len(columns) - 1)
      enddo
      indented = ''
      first = 1_I8P
      do
         c = index(columns(first:), new_line('a'), kind=I8P)
         if (c == 0_I8P) then
            indented = indented//columns(first:)
            exit
         endif
         indented = indented//columns(first:first + c - 1_I8P)//'      ' ! the lines after the first: 3 levels deeper
         first = first + c
      enddo
      if (self%error == 0) call self%writer%raw(indented, is_block=.true., iostat=self%error)
      if (self%error == 0) call self%write_end_tag(name='Piece')
   case default
      write(stderr, '(A)') 'error: VTKFortran XML writer: location row: action '//action//' is not open or close'
      return
   endselect
   error = self%error
   endfunction write_table_rows

   function write_dataarray_location_tag(self, location, action, scalars, vectors, normals, tensors, tcoords, &
                                         global_ids, pedigree_ids, edge_flags, tangents, rational_weights, &
                                         higher_order_degrees, process_ids) &
                                         result(error)
   !< Write `<[/]PointData>` or `<[/]CellData>` open/close tag (`<[/]PPointData>` or `<[/]PCellData>` for parallel files).
   !<
   !< @note **must** be called before saving the data related to geometric mesh, this function initializes the
   !< saving of data variables indicating the *location* (node or cell centered) of variables that will be saved.
   !<
   !< @note A single file can contain both cell and node centered variables. In this case this function must be
   !< called two times, before saving cell-centered variables and before saving node-centered variables.
   !<
   !< @note When opening, the optional `scalars`, `vectors`, `normals`, `tensors`, `tcoords`, `global_ids`,
   !< `pedigree_ids`, `edge_flags`, `tangents`, `rational_weights`, `higher_order_degrees` and `process_ids` arguments
   !< designate the *active* array of each role of VTK, written as the `Scalars`, `Vectors`, `Normals`, `Tensors`,
   !< `TCoords`, `GlobalIds`, `PedigreeIds`, `EdgeFlag`, `Tangents`, `RationalWeights`, `HigherOrderDegrees` and
   !< `ProcessIds` attributes of the tag (the names VTK writes): readers use it as the array of that role (ParaView the
   !< default array to show; VTK the global ids that match the points and cells of partitions, ...).
   !< Each argument is the `data_name` of an array written (or, for parallel files, declared) inside this tag; the name is
   !< not checked. They are ignored when closing.
   !<
   !<### Examples of usage
   !<
   !<#### Opening node piece
   !<```fortran
   !< error = vtk%write_dataarray('node','OPeN')
   !<```
   !<
   !<#### Closing node piece
   !<```fortran
   !< error = vtk%write_dataarray('node','Close')
   !<```
   !<
   !<#### Opening cell piece
   !<```fortran
   !< error = vtk%write_dataarray('cell','OPEN')
   !<```
   !<
   !<#### Closing cell piece
   !<```fortran
   !< error = vtk%write_dataarray('cell','close')
   !<```
   !<
   !<#### Opening node piece designating the active scalars and vectors
   !<```fortran
   !< error = vtk%write_dataarray(location='node', action='open', scalars='pressure', vectors='velocity')
   !<```
   class(xml_writer_abstract), intent(inout)        :: self       !< Writer.
   character(*),               intent(in)           :: location   !< Location of variables: **cell** or **node** centered.
   character(*),               intent(in)           :: action     !< Action: **open** or **close** tag.
   character(*),               intent(in), optional :: scalars    !< Name of the active scalars array.
   character(*),               intent(in), optional :: vectors    !< Name of the active vectors array.
   character(*),               intent(in), optional :: normals    !< Name of the active normals array.
   character(*),               intent(in), optional :: tensors    !< Name of the active tensors array.
   character(*),               intent(in), optional :: tcoords    !< Name of the active texture coordinates array.
   character(*),               intent(in), optional :: global_ids !< Name of the active global ids (one integer component) array.
   character(*),               intent(in), optional :: pedigree_ids !< Name of the active pedigree ids array.
   character(*),               intent(in), optional :: edge_flags !< Name of the active edge flags array.
   character(*),               intent(in), optional :: tangents   !< Name of the active tangents (3 components) array.
   character(*),               intent(in), optional :: rational_weights !< Name of the active rational weights array.
   character(*),               intent(in), optional :: higher_order_degrees !< Name of the active higher order degrees array.
   character(*),               intent(in), optional :: process_ids !< Name of the active process ids array.
   integer(I4P)                                     :: error      !< Error status.
   type(string)                                     :: location_  !< Location string.
   type(string)                                     :: action_    !< Action string.
   character(len=:), allocatable                    :: attributes !< Active arrays attributes.

   location_ = trim(adjustl(location)) ; location_ = location_%upper()
   action_ = trim(adjustl(action)) ; action_ = action_%upper()
   select case(location_%chars())
   case('CELL')
      location_ = 'CellData'
   case('NODE')
      location_ = 'PointData'
   case('ROW') ! the columns of a Table (the PRowData declarations of a PTable header)
      if (self%topology == 'PTable') then
         location_ = 'RowData'
      else
         error = self%write_table_rows(action=action_%chars())
         return
      endif
   endselect
   if (self%topology == 'Table') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: a Table has only columns, written with '// &
                           'write_dataarray(location=row, ...)'
      error = 1_I4P
      return
   endif
   if (self%topology == 'HyperTreeGrid') then ! cell data only, after the trees (written now)
      error = 1_I4P
      if (location_ /= 'CellData') then
         write(stderr, '(A)') 'error: VTKFortran XML writer: a HyperTreeGrid has cell data only'
         return
      elseif (.not.self%is_htg_open) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the cell data of a HyperTreeGrid come in its piece'
         return
      endif
      if (action_ == 'OPEN' .and. .not.self%is_htg_trees) error = self%htg_trees()
   endif
   select case(self%topology%chars())
   case('PRectilinearGrid', 'PStructuredGrid', 'PUnstructuredGrid', 'PImageData', 'PPolyData', 'PTable')
      location_ = 'P'//location_
   endselect
   select case(action_%chars())
   case('OPEN')
      attributes = ''
      if (present(scalars)) attributes = attributes//' Scalars="'//attr_text(scalars)//'"'
      if (present(vectors)) attributes = attributes//' Vectors="'//attr_text(vectors)//'"'
      if (present(normals)) attributes = attributes//' Normals="'//attr_text(normals)//'"'
      if (present(tensors)) attributes = attributes//' Tensors="'//attr_text(tensors)//'"'
      if (present(tcoords)) attributes = attributes//' TCoords="'//attr_text(tcoords)//'"'
      if (present(global_ids)) attributes = attributes//' GlobalIds="'//attr_text(global_ids)//'"'
      if (present(pedigree_ids)) attributes = attributes//' PedigreeIds="'//attr_text(pedigree_ids)//'"'
      if (present(edge_flags)) attributes = attributes//' EdgeFlag="'//attr_text(edge_flags)//'"'
      if (present(tangents)) attributes = attributes//' Tangents="'//attr_text(tangents)//'"'
      if (present(rational_weights)) attributes = attributes//' RationalWeights="'//attr_text(rational_weights)//'"'
      if (present(higher_order_degrees)) attributes = attributes//' HigherOrderDegrees="'//attr_text(higher_order_degrees)//'"'
      if (present(process_ids)) attributes = attributes//' ProcessIds="'//attr_text(process_ids)//'"'
      if (len(attributes) > 0) then
         call self%write_start_tag(name=location_%chars(), attributes=attributes(2:))
      else
         call self%write_start_tag(name=location_%chars())
      endif
   case('CLOSE')
      call self%write_end_tag(name=location_%chars())
   endselect
   error = self%error
   endfunction write_dataarray_location_tag

   ! write_fielddata methods
   function write_fielddata1_rank0(self, data_name, x) result(error)
   !< Write one FieldData value: a number (any kind) or a string.
   !<
   !< A number is written as `<DataArray ... NumberOfTuples="1">`, a string as `<Array type="String" NumberOfTuples="1">`
   !< (its characters followed by a NUL, as VTK writes strings; trailing blanks are trimmed).
   !<
   !<### Example of usage
   !<
   !<```fortran
   !< error = vtk%xml_writer%write_fielddata(action='open')
   !< error = vtk%xml_writer%write_fielddata(data_name='TIME', x=0.1_R8P)
   !< error = vtk%xml_writer%write_fielddata(data_name='solver', x='my solver v1.2')
   !< error = vtk%xml_writer%write_fielddata(action='close')
   !<```
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   class(*),                   intent(in)    :: x         !< Data variable.
   integer(I4P)                              :: error     !< Error status.

   select type(x)
   type is(real(R8P))
      self%error = self%write_dataarray(data_name=data_name, x=[x], is_tuples=.true.)
   type is(real(R4P))
      self%error = self%write_dataarray(data_name=data_name, x=[x], is_tuples=.true.)
   type is(integer(I8P))
      self%error = self%write_dataarray(data_name=data_name, x=[x], is_tuples=.true.)
   type is(integer(I4P))
      self%error = self%write_dataarray(data_name=data_name, x=[x], is_tuples=.true.)
   type is(integer(I2P))
      self%error = self%write_dataarray(data_name=data_name, x=[x], is_tuples=.true.)
   type is(integer(I1P))
      self%error = self%write_dataarray(data_name=data_name, x=[x], is_tuples=.true.)
   type is(character(*))
      self%error = self%write_fielddata_strings(data_name=data_name, x=[x])
   endselect
   error = self%error
   endfunction write_fielddata1_rank0

   function write_fielddata1_rank1(self, data_name, x) result(error)
   !< Write a FieldData array: numbers (any kind) or strings, one tuple per element.
   !<
   !< Numbers are written as `<DataArray ... NumberOfTuples="size(x)">` (one component per tuple), strings as
   !< `<Array type="String" NumberOfTuples="size(x)">` (each string followed by a NUL, as VTK writes strings; trailing blanks
   !< of each element are trimmed).
   !<
   !<### Example of usage
   !<
   !<```fortran
   !< error = vtk%xml_writer%write_fielddata(data_name='residuals', x=[1.e-3_R8P, 1.e-4_R8P, 1.e-5_R8P])
   !< error = vtk%xml_writer%write_fielddata(data_name='species', x=['N2', 'O2'])
   !<```
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   class(*),                   intent(in)    :: x(1:)     !< Data variable.
   integer(I4P)                              :: error     !< Error status.

   select type(x)
   type is(character(*))
      self%error = self%write_fielddata_strings(data_name=data_name, x=x)
   class default
      self%tuples_override = size(x, kind=I8P)
      select type(x)
      type is(real(R8P))
         self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
      type is(real(R4P))
         self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
      type is(integer(I8P))
         self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
      type is(integer(I4P))
         self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
      type is(integer(I2P))
         self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
      type is(integer(I1P))
         self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
      class default
         self%tuples_override = -1_I8P
         self%error = 1
      endselect
   endselect
   error = self%error
   endfunction write_fielddata1_rank1

   function write_fielddata_strings(self, data_name, x) result(error)
   !< Write FieldData strings as VTK does: `<Array type="String" NumberOfTuples="size(x)">`, the bytes of each string (trailing
   !< blanks trimmed) followed by a NUL, encoded as any Int8 data in the selected format.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   character(*),               intent(in)    :: x(1:)     !< Strings.
   integer(I4P)                              :: error     !< Error status.
   integer(I1P), allocatable                 :: bytes(:)  !< Strings bytes, NUL terminated.
   integer(I4P)                              :: i         !< Counter.
   integer(I4P)                              :: c         !< Counter.
   integer(I4P)                              :: b         !< Counter.

   allocate(bytes(1:sum(len_trim(x)) + size(x)))
   b = 0
   do i=1, size(x)
      do c=1, len_trim(x(i))
         b = b + 1
         bytes(b) = transfer(x(i)(c:c), 0_I1P)
      enddo
      b = b + 1
      bytes(b) = 0_I1P
   enddo
   self%tag_name_override = 'Array'
   self%data_type_override = 'String'
   self%tuples_override = size(x, kind=I8P)
   error = self%write_dataarray(data_name=data_name, x=bytes, is_tuples=.true.)
   endfunction write_fielddata_strings

   function set_component_names(self, names) result(error)
   !< Name the components of the next DataArray written: `ComponentName0="..." ComponentName1="..."`, as VTK writes them
   !< (ParaView shows them in its component lists); one name per component (trailing blanks trimmed).
   !<
   !<```fortran
   !< error = vtk%xml_writer%set_component_names(['u', 'v', 'w'])
   !< error = vtk%xml_writer%write_dataarray(data_name='velocity', x=vx, y=vy, z=vz)
   !<```
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: names(1:) !< Names of the components.
   integer(I4P)                              :: error     !< Error status.
   integer(I4P)                              :: i         !< Counter.

   self%component_names = ''
   do i=1, size(names)
      self%component_names = self%component_names//trim(names(i))//achar(0)
   enddo
   error = 0
   endfunction set_component_names

   function write_fielddata1_rank2(self, data_name, x) result(error)
   !< Write a FieldData array of several components, `x(components, tuples)`: `<DataArray NumberOfComponents="n"
   !< NumberOfTuples="m">` (numbers of any kind).
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   class(*),                   intent(in)    :: x(1:,1:)  !< Data variable, components then tuples.
   integer(I4P)                              :: error     !< Error status.

   self%tuples_override = size(x, dim=2, kind=I8P)
   select type(x)
   type is(real(R8P))
      self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
   type is(real(R4P))
      self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
   type is(integer(I8P))
      self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
   type is(integer(I4P))
      self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
   type is(integer(I2P))
      self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
   type is(integer(I1P))
      self%error = self%write_dataarray(data_name=data_name, x=x, is_tuples=.true.)
   class default
      self%tuples_override = -1_I8P
      self%error = 1
   endselect
   error = self%error
   endfunction write_fielddata1_rank2

   function write_dataarray_strings(self, data_name, x) result(error)
   !< Write a string array of the open location (point data, cell data, a Table column) as VTK does: `<Array type="String"
   !< NumberOfTuples="size(x)">`, the bytes of each string (trailing blanks trimmed) followed by a NUL, encoded as Int8
   !< data in the selected format. One string per tuple (a Table: one per row).
   !<
   !<### Example of usage
   !<
   !<```fortran
   !< error = vtk%xml_writer%write_dataarray(location='node', action='open')
   !< error = vtk%xml_writer%write_dataarray(data_name='label', x=['inlet ', 'wall  ', 'outlet'])
   !< error = vtk%xml_writer%write_dataarray(location='node', action='close')
   !<```
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   character(*),               intent(in)    :: x(1:)     !< Strings.
   integer(I4P)                              :: error     !< Error status.

   error = self%write_fielddata_strings(data_name=data_name, x=x)
   ! the one-shot overrides are consumed by the tag; a refused column (a Table of other rows) leaves them set: unset
   if (self%tag_name_override%is_allocated()) call self%tag_name_override%free
   if (self%data_type_override%is_allocated()) call self%data_type_override%free
   self%tuples_override = -1_I8P
   endfunction write_dataarray_strings

   function write_fielddata_tag(self, action) result(error)
   !< Write `<FieldData>`/`</FieldData>` start/end tag.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: action    !< Action: **open** or **close** tag.
   integer(I4P)                              :: error     !< Error status.
   type(string)                              :: action_   !< Action string.

   action_ = trim(adjustl(action)) ; action_ = action_%upper()
   if (self%topology == 'HyperTreeGrid') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: field data of a HyperTreeGrid are not supported'
      error = 1_I4P
      return
   endif
   select case(action_%chars())
   case('OPEN')
      call self%write_start_tag(name='FieldData')
   case('CLOSE')
      call self%write_end_tag(name='FieldData')
   endselect
   error = self%error
   endfunction write_fielddata_tag

   ! write_piece methods
   function write_piece_start_tag(self, nx1, nx2, ny1, ny2, nz1, nz2) result(error)
   !< Write `<Piece ...>` start tag.
   class(xml_writer_abstract), intent(inout) :: self           !< Writer.
   integer(I4P),               intent(in)    :: nx1            !< Initial node of x axis.
   integer(I4P),               intent(in)    :: nx2            !< Final node of x axis.
   integer(I4P),               intent(in)    :: ny1            !< Initial node of y axis.
   integer(I4P),               intent(in)    :: ny2            !< Final node of y axis.
   integer(I4P),               intent(in)    :: nz1            !< Initial node of z axis.
   integer(I4P),               intent(in)    :: nz2            !< Final node of z axis.
   integer(I4P)                              :: error          !< Error status.
   type(string)                              :: tag_attributes !< Tag attributes.

   if (self%topology == 'Table') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: a Table has no pieces: its columns are written with '// &
                           'write_dataarray(location=row, ...)'
      error = 1_I4P
      return
   endif
   if (self%topology == 'HyperTreeGrid') then ! one piece: the HyperTreeGrid element, the whole root grid
      error = 1_I4P
      if (self%is_htg_open) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: a HyperTreeGrid has one piece'
      elseif (any([nx2 - nx1 + 1, ny2 - ny1 + 1, nz2 - nz1 + 1] /= self%htg_dims)) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the piece of a HyperTreeGrid is its whole root grid'
      elseif (self%branch_factor /= 2_I4P .and. self%branch_factor /= 3_I4P) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the branch factor of a HyperTreeGrid is 2 or 3'
      else
         call self%write_start_tag(name='HyperTreeGrid', attributes=self%htg_attributes())
         self%is_htg_open = .true.
         error = self%error
      endif
      return
   endif
   tag_attributes = 'Extent="'//trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
                                trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
                                trim(str(n=nz1))//' '//trim(str(n=nz2))//'"'
   call self%write_start_tag(name='Piece', attributes=tag_attributes%chars())
   error = self%error
   endfunction write_piece_start_tag

   function write_piece_start_tag_unst(self, np, nc) result(error)
   !< Write `<Piece ...>` start tag for unstructured topology.
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P),               intent(in)    :: np    !< Number of points.
   integer(I4P),               intent(in)    :: nc    !< Number of cells.
   integer(I4P)                              :: error !< Error status.

   if (self%topology == 'Table') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: a Table has no pieces: its columns are written with '// &
                           'write_dataarray(location=row, ...)'
      error = 1_I4P
      return
   endif
   error = self%write_piece_start_tag_unst_I8P(np=int(np, I8P), nc=int(nc, I8P))
   endfunction write_piece_start_tag_unst

   function write_piece_start_tag_unst_I8P(self, np, nc) result(error)
   !< Write `<Piece ...>` start tag for unstructured topology, 64-bit counts (more than 2^31-1 points or cells).
   class(xml_writer_abstract), intent(inout) :: self           !< Writer.
   integer(I8P),               intent(in)    :: np             !< Number of points.
   integer(I8P),               intent(in)    :: nc             !< Number of cells.
   integer(I4P)                              :: error          !< Error status.
   type(string)                              :: tag_attributes !< Tag attributes.

   if (self%topology == 'Table') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: a Table has no pieces: its columns are written with '// &
                           'write_dataarray(location=row, ...)'
      error = 1_I4P
      return
   endif
   tag_attributes = 'NumberOfPoints="'//trim(str(n=np))//'" NumberOfCells="'//trim(str(n=nc))//'"'
   call self%write_start_tag(name='Piece', attributes=tag_attributes%chars())
   error = self%error
   endfunction write_piece_start_tag_unst_I8P

   function write_piece_start_tag_poly(self, np, nverts, nlines, nstrips, npolys) result(error)
   !< Write `<Piece ...>` start tag for polydata topology: the number of points and of cells of each block.
   class(xml_writer_abstract), intent(inout) :: self    !< Writer.
   integer(I4P),               intent(in)    :: np      !< Number of points.
   integer(I4P),               intent(in)    :: nverts  !< Number of vertex cells (block Verts).
   integer(I4P),               intent(in)    :: nlines  !< Number of line/polyline cells (block Lines).
   integer(I4P),               intent(in)    :: nstrips !< Number of triangle strip cells (block Strips).
   integer(I4P),               intent(in)    :: npolys  !< Number of polygon cells (block Polys).
   integer(I4P)                              :: error   !< Error status.

   if (self%topology == 'Table') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: a Table has no pieces: its columns are written with '// &
                           'write_dataarray(location=row, ...)'
      error = 1_I4P
      return
   endif
   error = self%write_piece_start_tag_poly_I8P(np=int(np, I8P), nverts=int(nverts, I8P), nlines=int(nlines, I8P), &
                                               nstrips=int(nstrips, I8P), npolys=int(npolys, I8P))
   endfunction write_piece_start_tag_poly

   function write_piece_start_tag_poly_I8P(self, np, nverts, nlines, nstrips, npolys) result(error)
   !< Write `<Piece ...>` start tag for polydata topology, 64-bit counts (more than 2^31-1 points or cells).
   class(xml_writer_abstract), intent(inout) :: self           !< Writer.
   integer(I8P),               intent(in)    :: np             !< Number of points.
   integer(I8P),               intent(in)    :: nverts         !< Number of vertex cells (block Verts).
   integer(I8P),               intent(in)    :: nlines         !< Number of line/polyline cells (block Lines).
   integer(I8P),               intent(in)    :: nstrips        !< Number of triangle strip cells (block Strips).
   integer(I8P),               intent(in)    :: npolys         !< Number of polygon cells (block Polys).
   integer(I4P)                              :: error          !< Error status.
   type(string)                              :: tag_attributes !< Tag attributes.

   if (self%topology == 'Table') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: a Table has no pieces: its columns are written with '// &
                           'write_dataarray(location=row, ...)'
      error = 1_I4P
      return
   endif
   tag_attributes = 'NumberOfPoints="'//trim(str(n=np, no_sign=.true.))//     &
                    '" NumberOfVerts="'//trim(str(n=nverts, no_sign=.true.))//  &
                    '" NumberOfLines="'//trim(str(n=nlines, no_sign=.true.))//  &
                    '" NumberOfStrips="'//trim(str(n=nstrips, no_sign=.true.))//&
                    '" NumberOfPolys="'//trim(str(n=npolys, no_sign=.true.))//'"'
   call self%write_start_tag(name='Piece', attributes=tag_attributes%chars())
   error = self%error
   endfunction write_piece_start_tag_poly_I8P

   function write_piece_end_tag(self) result(error)
   !< Write `</Piece>` end tag (a HyperTreeGrid: its trees, if no cell data wrote them; no Piece element).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P)                              :: error !< Error status.

   if (self%topology == 'HyperTreeGrid') then
      error = 1_I4P
      if (.not.self%is_htg_open) return
      if (.not.self%is_htg_trees) error = self%htg_trees()
      error = self%error
      return
   endif
   call self%write_end_tag(name='Piece')
   error = self%error
   endfunction write_piece_end_tag

   ! write_geo_rect methods
   function write_geo_rect_data3_rank1_R8P(self, x, y, z) result(error)
   !< Write mesh with **RectilinearGrid** topology (data 3, rank 1, R8P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   real(R8P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R8P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R8P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   if (self%topology == 'HyperTreeGrid') then ! its Grid: the coordinates of the root grid, before the trees
      error = 1_I4P
      if (.not.self%is_htg_open .or. self%is_htg_trees .or. size(self%htg_ids) > 0) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the coordinates of a HyperTreeGrid come in its piece, '// &
                              'before its trees'
         return
      elseif (any([size(x), size(y), size(z)] /= self%htg_dims)) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the coordinates of a HyperTreeGrid are those of its root grid'
         return
      endif
      call self%write_start_tag(name='Grid')
      self%tuples_override = size(x, kind=I8P)
      error = self%write_dataarray(data_name='XCoordinates', x=x, is_tuples=.true.)
      self%tuples_override = size(y, kind=I8P)
      error = self%write_dataarray(data_name='YCoordinates', x=y, is_tuples=.true.)
      self%tuples_override = size(z, kind=I8P)
      error = self%write_dataarray(data_name='ZCoordinates', x=z, is_tuples=.true.)
      call self%write_end_tag(name='Grid')
      error = self%error
      return
   endif
   call self%write_start_tag(name='Coordinates')
   error = self%write_dataarray(data_name='X', x=x)
   error = self%write_dataarray(data_name='Y', x=y)
   error = self%write_dataarray(data_name='Z', x=z)
   call self%write_end_tag(name='Coordinates')
   error = self%error
   endfunction write_geo_rect_data3_rank1_R8P

   function write_geo_rect_data3_rank1_R4P(self, x, y, z) result(error)
   !< Write mesh with **RectilinearGrid** topology (data 3, rank 1, R4P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   real(R4P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R4P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R4P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   if (self%topology == 'HyperTreeGrid') then ! its Grid: the coordinates of the root grid, before the trees
      error = 1_I4P
      if (.not.self%is_htg_open .or. self%is_htg_trees .or. size(self%htg_ids) > 0) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the coordinates of a HyperTreeGrid come in its piece, '// &
                              'before its trees'
         return
      elseif (any([size(x), size(y), size(z)] /= self%htg_dims)) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: the coordinates of a HyperTreeGrid are those of its root grid'
         return
      endif
      call self%write_start_tag(name='Grid')
      self%tuples_override = size(x, kind=I8P)
      error = self%write_dataarray(data_name='XCoordinates', x=x, is_tuples=.true.)
      self%tuples_override = size(y, kind=I8P)
      error = self%write_dataarray(data_name='YCoordinates', x=y, is_tuples=.true.)
      self%tuples_override = size(z, kind=I8P)
      error = self%write_dataarray(data_name='ZCoordinates', x=z, is_tuples=.true.)
      call self%write_end_tag(name='Grid')
      error = self%error
      return
   endif
   call self%write_start_tag(name='Coordinates')
   error = self%write_dataarray(data_name='X', x=x)
   error = self%write_dataarray(data_name='Y', x=y)
   error = self%write_dataarray(data_name='Z', x=z)
   call self%write_end_tag(name='Coordinates')
   error = self%error
   endfunction write_geo_rect_data3_rank1_R4P

   ! write_geo_strg methods
   function write_geo_strg_data1_rank2_R8P(self, xyz) result(error)
   !< Write mesh with **StructuredGrid** topology (data 1, rank 2, R8P).
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   real(R8P),                  intent(in)    :: xyz(1:,1:) !< X, y, z coordinates [1:3,1:n].
   integer(I4P)                              :: error      !< Error status.

   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=xyz)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data1_rank2_R8P

   function write_geo_strg_data1_rank2_R4P(self, xyz) result(error)
   !< Write mesh with **StructuredGrid** topology (data 1, rank 2, R4P).
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   real(R4P),                  intent(in)    :: xyz(1:,1:) !< X, y, z coordinates [1:3,:].
   integer(I4P)                              :: error      !< Error status.

   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=xyz)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data1_rank2_R4P

   function write_geo_strg_data1_rank4_R8P(self, xyz) result(error)
   !< Write mesh with **StructuredGrid** topology (data 1, rank 4, R8P).
   class(xml_writer_abstract), intent(inout) :: self             !< Writer.
   real(R8P),                  intent(in)    :: xyz(1:,1:,1:,1:) !< X, y, z coordinates [1:3,:,:,:].
   integer(I4P)                              :: error            !< Error status.

   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=xyz)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data1_rank4_R8P

   function write_geo_strg_data1_rank4_R4P(self, xyz) result(error)
   !< Write mesh with **StructuredGrid** topology (data 1, rank 4, R4P).
   class(xml_writer_abstract), intent(inout) :: self             !< Writer.
   real(R4P),                  intent(in)    :: xyz(1:,1:,1:,1:) !< X, y, z coordinates [1:3,:,:,:].
   integer(I4P)                              :: error            !< Error status.

   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=xyz)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data1_rank4_R4P

   function write_geo_strg_data3_rank1_R8P(self, n, x, y, z) result(error)
   !< Write mesh with **StructuredGrid** topology (data 3, rank 1, R8P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P),               intent(in)    :: n     !< Number of nodes.
   real(R8P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R8P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R8P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   if ((n/=size(x, dim=1)).or.(n/=size(y, dim=1)).or.(n/=size(z, dim=1))) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=x, y=y, z=z)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data3_rank1_R8P

   function write_geo_strg_data3_rank1_R4P(self, n, x, y, z) result(error)
   !< Write mesh with **StructuredGrid** topology (data 3, rank 1, R4P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P),               intent(in)    :: n     !< Number of nodes.
   real(R4P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R4P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R4P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   if ((n/=size(x, dim=1)).or.(n/=size(y, dim=1)).or.(n/=size(z, dim=1))) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=x, y=y, z=z)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data3_rank1_R4P

   function write_geo_strg_data3_rank3_R8P(self, n, x, y, z) result(error)
   !< Write mesh with **StructuredGrid** topology (data 3, rank 3, R8P).
   class(xml_writer_abstract), intent(inout) :: self        !< Writer.
   integer(I4P),               intent(in)    :: n           !< Number of nodes.
   real(R8P),                  intent(in)    :: x(1:,1:,1:) !< X coordinates.
   real(R8P),                  intent(in)    :: y(1:,1:,1:) !< Y coordinates.
   real(R8P),                  intent(in)    :: z(1:,1:,1:) !< Z coordinates.
   integer(I4P)                              :: error       !< Error status.

   if ((n/=size(x, kind=I8P)).or.&
       (n/=size(y, kind=I8P)).or.&
       (n/=size(z, kind=I8P))) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=x, y=y, z=z)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data3_rank3_R8P

   function write_geo_strg_data3_rank3_R4P(self, n, x, y, z) result(error)
   !< Write mesh with **StructuredGrid** topology (data 3, rank 3, R4P).
   class(xml_writer_abstract), intent(inout) :: self        !< Writer.
   integer(I4P),               intent(in)    :: n           !< Number of nodes.
   real(R4P),                  intent(in)    :: x(1:,1:,1:) !< X coordinates.
   real(R4P),                  intent(in)    :: y(1:,1:,1:) !< Y coordinates.
   real(R4P),                  intent(in)    :: z(1:,1:,1:) !< Z coordinates.
   integer(I4P)                              :: error       !< Error status.

   if ((n/=size(x, kind=I8P)).or.&
       (n/=size(y, kind=I8P)).or.&
       (n/=size(z, kind=I8P))) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=x, y=y, z=z)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_strg_data3_rank3_R4P

   ! write_geo_unst methods
   function write_geo_unst_data1_rank2_R8P(self, np, nc, xyz) result(error)
   !< Write mesh with **UnstructuredGrid** topology (data 1, rank 2, R8P).
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   integer(I4P),               intent(in)    :: np         !< Number of points.
   integer(I4P),               intent(in)    :: nc         !< Number of cells.
   real(R8P),                  intent(in)    :: xyz(1:,1:) !< X, y, z coordinates [1:3,:].
   integer(I4P)                              :: error      !< Error status.

   error = self%write_geo_unst_data1_rank2_R8P_I8P(np=int(np, I8P), nc=int(nc, I8P), xyz=xyz)
   endfunction write_geo_unst_data1_rank2_R8P

   function write_geo_unst_data1_rank2_R8P_I8P(self, np, nc, xyz) result(error)
   !< Write mesh with **UnstructuredGrid** topology, 64-bit counts (data 1, rank 2, R8P).
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   integer(I8P),               intent(in)    :: np         !< Number of points.
   integer(I8P),               intent(in)    :: nc         !< Number of cells.
   real(R8P),                  intent(in)    :: xyz(1:,1:) !< X, y, z coordinates [1:3,:].
   integer(I4P)                              :: error      !< Error status.

   if (np/=size(xyz, dim=2, kind=I8P)) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=xyz)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_unst_data1_rank2_R8P_I8P

   function write_geo_unst_data1_rank2_R4P(self, np, nc, xyz) result(error)
   !< Write mesh with **UnstructuredGrid** topology (data 1, rank 2, R4P).
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   integer(I4P),               intent(in)    :: np         !< Number of points.
   integer(I4P),               intent(in)    :: nc         !< Number of cells.
   real(R4P),                  intent(in)    :: xyz(1:,1:) !< X, y, z coordinates [1:3,:].
   integer(I4P)                              :: error      !< Error status.

   error = self%write_geo_unst_data1_rank2_R4P_I8P(np=int(np, I8P), nc=int(nc, I8P), xyz=xyz)
   endfunction write_geo_unst_data1_rank2_R4P

   function write_geo_unst_data1_rank2_R4P_I8P(self, np, nc, xyz) result(error)
   !< Write mesh with **UnstructuredGrid** topology, 64-bit counts (data 1, rank 2, R4P).
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   integer(I8P),               intent(in)    :: np         !< Number of points.
   integer(I8P),               intent(in)    :: nc         !< Number of cells.
   real(R4P),                  intent(in)    :: xyz(1:,1:) !< X, y, z coordinates [1:3,:].
   integer(I4P)                              :: error      !< Error status.

   if (np/=size(xyz, dim=2, kind=I8P)) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=xyz)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_unst_data1_rank2_R4P_I8P

   function write_geo_unst_data3_rank1_R8P(self, np, nc, x, y, z) result(error)
   !< Write mesh with **UnstructuredGrid** topology (data 3, rank 1, R8P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P),               intent(in)    :: np    !< Number of points.
   integer(I4P),               intent(in)    :: nc    !< Number of cells.
   real(R8P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R8P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R8P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   error = self%write_geo_unst_data3_rank1_R8P_I8P(np=int(np, I8P), nc=int(nc, I8P), x=x, y=y, z=z)
   endfunction write_geo_unst_data3_rank1_R8P

   function write_geo_unst_data3_rank1_R8P_I8P(self, np, nc, x, y, z) result(error)
   !< Write mesh with **UnstructuredGrid** topology, 64-bit counts (data 3, rank 1, R8P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I8P),               intent(in)    :: np    !< Number of points.
   integer(I8P),               intent(in)    :: nc    !< Number of cells.
   real(R8P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R8P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R8P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   if ((np/=size(x, dim=1, kind=I8P)).or.(np/=size(y, dim=1, kind=I8P)).or.(np/=size(z, dim=1, kind=I8P))) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=x, y=y, z=z)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_unst_data3_rank1_R8P_I8P

   function write_geo_unst_data3_rank1_R4P(self, np, nc, x, y, z) result(error)
   !< Write mesh with **UnstructuredGrid** topology (data 3, rank 1, R4P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P),               intent(in)    :: np    !< Number of points.
   integer(I4P),               intent(in)    :: nc    !< Number of cells.
   real(R4P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R4P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R4P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   error = self%write_geo_unst_data3_rank1_R4P_I8P(np=int(np, I8P), nc=int(nc, I8P), x=x, y=y, z=z)
   endfunction write_geo_unst_data3_rank1_R4P

   function write_geo_unst_data3_rank1_R4P_I8P(self, np, nc, x, y, z) result(error)
   !< Write mesh with **UnstructuredGrid** topology, 64-bit counts (data 3, rank 1, R4P).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I8P),               intent(in)    :: np    !< Number of points.
   integer(I8P),               intent(in)    :: nc    !< Number of cells.
   real(R4P),                  intent(in)    :: x(1:) !< X coordinates.
   real(R4P),                  intent(in)    :: y(1:) !< Y coordinates.
   real(R4P),                  intent(in)    :: z(1:) !< Z coordinates.
   integer(I4P)                              :: error !< Error status.

   if ((np/=size(x, dim=1, kind=I8P)).or.(np/=size(y, dim=1, kind=I8P)).or.(np/=size(z, dim=1, kind=I8P))) then
      error = 1 ; self%error = error
      return
   endif
   call self%write_start_tag(name='Points')
   error = self%write_dataarray(data_name='Points', x=x, y=y, z=z)
   call self%write_end_tag(name='Points')
   error = self%error
   endfunction write_geo_unst_data3_rank1_R4P_I8P

   function write_connectivity_I4P(self, nc, connectivity, offset, cell_type, face, faceoffset) result(error)
   !< Write mesh connectivity.
   !<
   !< Connectivity, offsets and faces are given as I4P (written as Int32) or, with the 64-bit version, as I8P (written as
   !< Int64, as VTK does), for pieces with more than 2^31-1 points or connectivity entries; cell types are always I1P.
   !<
   !< **Must** be used when unstructured grid is used, it saves the connectivity of the unstructured gird.
   !< @note The vector **connect** must follow the VTK-XML standard. It is passed as *assumed-shape array*
   !< because its dimensions is related to the mesh dimensions in a complex way. Its dimensions can be calculated by the following
   !< equation: \(dc = \sum\limits_{i = 1}^{NC} {nvertex_i }\).
   !< Note that this equation is different from the legacy one. The XML connectivity convention is quite different from the
   !< legacy standard.
   !< As an example suppose we have a mesh composed by 2 cells, one hexahedron (8 vertices) and one pyramid with
   !< square basis (5 vertices) and suppose that the basis of pyramid is constitute by a face of the hexahedron and so the two cells
   !< share 4 vertices. The above equation gives \(dc=8+5=13\). The connectivity vector for this mesh can be:
   !<
   !<##### first cell
   !<+ connect(1)  = 0 identification flag of \(1^\circ\) vertex of first cell
   !<+ connect(2)  = 1 identification flag of \(2^\circ\) vertex of first cell
   !<+ connect(3)  = 2 identification flag of \(3^\circ\) vertex of first cell
   !<+ connect(4)  = 3 identification flag of \(4^\circ\) vertex of first cell
   !<+ connect(5)  = 4 identification flag of \(5^\circ\) vertex of first cell
   !<+ connect(6)  = 5 identification flag of \(6^\circ\) vertex of first cell
   !<+ connect(7)  = 6 identification flag of \(7^\circ\) vertex of first cell
   !<+ connect(8)  = 7 identification flag of \(8^\circ\) vertex of first cell
   !<
   !<##### second cell
   !<+ connect(9 ) = 0 identification flag of \(1^\circ\) vertex of second cell
   !<+ connect(10) = 1 identification flag of \(2^\circ\) vertex of second cell
   !<+ connect(11) = 2 identification flag of \(3^\circ\) vertex of second cell
   !<+ connect(12) = 3 identification flag of \(4^\circ\) vertex of second cell
   !<+ connect(13) = 8 identification flag of \(5^\circ\) vertex of second cell
   !<
   !< Therefore this connectivity vector convention is more simple than the legacy convention, now we must create also the
   !< *offset* vector that contains the data now missing in the *connect* vector. The offset
   !< vector for this mesh can be:
   !<
   !<##### first cell
   !<+ offset(1) = 8  => summ of nodes of \(1^\circ\) cell
   !<
   !<##### second cell
   !<+ offset(2) = 13 => summ of nodes of \(1^\circ\) and \(2^\circ\) cells
   !<
   !< The value of every cell-offset can be calculated by the following equation: \(offset_c=\sum\limits_{i=1}^{c}{nvertex_i}\)
   !< where \(offset_c\) is the value of \(c^{th}\) cell and \(nvertex_i\) is the number of vertices of \(i^{th}\) cell.
   !< The function VTK_CON_XML does not calculate the connectivity and offset vectors: it writes the connectivity and offset
   !< vectors conforming the VTK-XML standard, but does not calculate them.
   !< The vector variable *cell\_type* must conform the VTK-XML standard (see the file VTK-Standard at the
   !< Kitware homepage) that is the same of the legacy standard. It contains the
   !< *type* of each cells. For the above example this vector is:
   !<
   !<##### first cell
   !<+ cell\_type(1) = 12 hexahedron type of first cell
   !<
   !<##### second cell
   !<+ cell\_type(2) = 14 pyramid type of second cell
   class(xml_writer_abstract), intent(inout) :: self             !< Writer.
   integer(I4P),               intent(in)    :: nc               !< Number of cells.
   integer(I4P),               intent(in)    :: connectivity(1:) !< Mesh connectivity.
   integer(I4P),               intent(in)    :: offset(1:)       !< Cell offset.
   integer(I4P),   optional,   intent(in)    :: face(1:)         !< face composing the polyhedra.
   integer(I4P),   optional,   intent(in)    :: faceoffset(1:)   !< face offset.
   integer(I1P),               intent(in)    :: cell_type(1:)    !< VTK cell type.
   integer(I4P)                              :: error            !< Error status.

   call self%write_start_tag(name='Cells')
   error = self%write_dataarray(data_name='connectivity', x=connectivity)
   error = self%write_dataarray(data_name='offsets', x=offset)
   ! cell types are written as UInt8, as the VTK XML format specifies (same bytes of Int8, cell type codes are < 128)
   self%data_type_override = 'UInt8'
   error = self%write_dataarray(data_name='types', x=cell_type)
   !< Add faces and faceoffsets to the cell block for polyhedra. If the cell is not a polyhedron, its offset must be set to -1.
   !< They must be children of the Cells element, otherwise readers ignore them (issue #31).
   if(present(face).and. present(faceoffset)) then
        error = self%write_dataarray(data_name='faces', x=face)
        error = self%write_dataarray(data_name='faceoffsets', x=faceoffset)
   endif
   call self%write_end_tag(name='Cells')
   endfunction write_connectivity_I4P

   function write_connectivity_I8P(self, nc, connectivity, offset, cell_type, face, faceoffset) result(error)
   !< Write mesh connectivity, 64-bit ids and offsets (written as Int64): see the I4P version.
   class(xml_writer_abstract), intent(inout) :: self             !< Writer.
   integer(I8P),               intent(in)    :: nc               !< Number of cells.
   integer(I8P),               intent(in)    :: connectivity(1:) !< Mesh connectivity.
   integer(I8P),               intent(in)    :: offset(1:)       !< Cell offset.
   integer(I8P),   optional,   intent(in)    :: face(1:)         !< face composing the polyhedra.
   integer(I8P),   optional,   intent(in)    :: faceoffset(1:)   !< face offset.
   integer(I1P),               intent(in)    :: cell_type(1:)    !< VTK cell type.
   integer(I4P)                              :: error            !< Error status.

   call self%write_start_tag(name='Cells')
   error = self%write_dataarray(data_name='connectivity', x=connectivity)
   error = self%write_dataarray(data_name='offsets', x=offset)
   ! cell types are written as UInt8, as the VTK XML format specifies (same bytes of Int8, cell type codes are < 128)
   self%data_type_override = 'UInt8'
   error = self%write_dataarray(data_name='types', x=cell_type)
   ! faces and faceoffsets of polyhedra are children of the Cells element (issue #31)
   if (present(face).and.present(faceoffset)) then
      error = self%write_dataarray(data_name='faces', x=face)
      error = self%write_dataarray(data_name='faceoffsets', x=faceoffset)
   endif
   call self%write_end_tag(name='Cells')
   endfunction write_connectivity_I8P

   ! write_dataarray_unsigned methods
   !
   ! Fortran has no unsigned integers: the bits of a signed integer are written as the unsigned type of the same width
   ! (I1P as UInt8, I2P as UInt16, I4P as UInt32, I8P as UInt64), e.g. 200 stored as -56_I1P is written (and read) as 200.
   ! The binary formats write the same bytes; the ASCII format prints the unsigned values, widened to the next integer kind
   ! (copied into a local buffer: an expression passed as actual argument can be a stack temporary, see issue #70).
   function write_dataarray_unsigned_I1P(self, data_name, x) result(error)
   !< Write `<DataArray type="UInt8" ...>`: the bits of `x` as unsigned integers of the same width.
   !<
   !<### Example of usage
   !<
   !<```fortran
   !< error = vtk%xml_writer%write_dataarray(location='cell', action='open')
   !< error = vtk%xml_writer%write_dataarray_unsigned(data_name='vtkGhostType', x=ghost) ! ghost: integer(I1P), 0 or 1
   !< error = vtk%xml_writer%write_dataarray(location='cell', action='close')
   !<```
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   integer(I1P),               intent(in)    :: x(1:)     !< Data variable (bits of unsigned integers).
   integer(I4P)                              :: error     !< Error status.
   integer(I2P), allocatable                 :: xa(:)     !< Unsigned values, for the ASCII format.

   self%data_type_override = 'UInt8'
   if (self%format_ch == 'ascii') then
      allocate(xa(1:size(x, kind=I8P)))
      xa = iand(int(x, I2P), 255_I2P)
      error = self%write_dataarray(data_name=data_name, x=xa)
   else
      error = self%write_dataarray(data_name=data_name, x=x)
   endif
   endfunction write_dataarray_unsigned_I1P

   function write_dataarray_unsigned_I2P(self, data_name, x) result(error)
   !< Write `<DataArray type="UInt16" ...>`: the bits of `x` as unsigned integers of the same width.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   integer(I2P),               intent(in)    :: x(1:)     !< Data variable (bits of unsigned integers).
   integer(I4P)                              :: error     !< Error status.
   integer(I4P), allocatable                 :: xa(:)     !< Unsigned values, for the ASCII format.

   self%data_type_override = 'UInt16'
   if (self%format_ch == 'ascii') then
      allocate(xa(1:size(x, kind=I8P)))
      xa = iand(int(x, I4P), 65535_I4P)
      error = self%write_dataarray(data_name=data_name, x=xa)
   else
      error = self%write_dataarray(data_name=data_name, x=x)
   endif
   endfunction write_dataarray_unsigned_I2P

   function write_dataarray_unsigned_I4P(self, data_name, x) result(error)
   !< Write `<DataArray type="UInt32" ...>`: the bits of `x` as unsigned integers of the same width.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   integer(I4P),               intent(in)    :: x(1:)     !< Data variable (bits of unsigned integers).
   integer(I4P)                              :: error     !< Error status.
   integer(I8P), allocatable                 :: xa(:)     !< Unsigned values, for the ASCII format.

   self%data_type_override = 'UInt32'
   if (self%format_ch == 'ascii') then
      allocate(xa(1:size(x, kind=I8P)))
      xa = iand(int(x, I8P), 4294967295_I8P)
      error = self%write_dataarray(data_name=data_name, x=xa)
   else
      error = self%write_dataarray(data_name=data_name, x=x)
   endif
   endfunction write_dataarray_unsigned_I4P

   function write_dataarray_unsigned_I8P(self, data_name, x) result(error)
   !< Write `<DataArray type="UInt64" ...>`: the bits of `x` as unsigned integers of the same width.
   !<
   !< @note With the ASCII format, values of 2^63 or more (negative `x`) cannot be printed (there is no wider integer kind):
   !< nothing is written and the error status is 1.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   character(*),               intent(in)    :: data_name !< Data name.
   integer(I8P),               intent(in)    :: x(1:)     !< Data variable (bits of unsigned integers).
   integer(I4P)                              :: error     !< Error status.

   if (self%format_ch == 'ascii' .and. any(x < 0_I8P)) then
      error = 1 ; self%error = error
      return
   endif
   self%data_type_override = 'UInt64'
   error = self%write_dataarray(data_name=data_name, x=x)
   endfunction write_dataarray_unsigned_I8P

   function write_polydata_cells(self, verts_connectivity, verts_offset, lines_connectivity, lines_offset, &
                                 strips_connectivity, strips_offset, polys_connectivity, polys_offset) result(error)
   !< Write the cell blocks of polydata topology: `<Verts>`, `<Lines>`, `<Strips>` and `<Polys>`.
   !<
   !< Each block is given by a pair of arrays, as in `write_connectivity`: the point ids (0-based) of its cells, one cell after
   !< the other, and the cumulative offset of the end of each cell. Only the blocks passed are written (VTK readers treat an
   !< absent block as empty); a block with only one of its two arrays is an error. The number of cells of each block must
   !< match the counts passed to `write_piece(np, nverts, nlines, nstrips, npolys)`.
   !<
   !< The arrays are I4P (written as Int32) or I8P (written as Int64, for more than 2^31-1 points or entries); any other type
   !< is an error. They are declared `class(*)`: a generic could not tell an I4P version from an I8P one, all arguments being
   !< optional.
   !<
   !< @note Cell data of polydata are ordered by block: verts, lines, strips, polys.
   !<
   !<### Example of usage
   !<
   !<```fortran
   !< ! a square made of two triangles and a polyline of 3 points
   !< error = vtk%xml_writer%write_polydata_cells(lines_connectivity=[4,5,6], lines_offset=[3], &
   !<                                            polys_connectivity=[0,1,2, 0,2,3], polys_offset=[3,6])
   !<```
   class(xml_writer_abstract), intent(inout)        :: self                    !< Writer.
   class(*),                   intent(in), optional :: verts_connectivity(1:)  !< Vertices connectivity.
   class(*),                   intent(in), optional :: verts_offset(1:)        !< Vertices offsets.
   class(*),                   intent(in), optional :: lines_connectivity(1:)  !< Lines connectivity.
   class(*),                   intent(in), optional :: lines_offset(1:)        !< Lines offsets.
   class(*),                   intent(in), optional :: strips_connectivity(1:) !< Triangle strips connectivity.
   class(*),                   intent(in), optional :: strips_offset(1:)       !< Triangle strips offsets.
   class(*),                   intent(in), optional :: polys_connectivity(1:)  !< Polygons connectivity.
   class(*),                   intent(in), optional :: polys_offset(1:)        !< Polygons offsets.
   integer(I4P)                                     :: error                   !< Error status.

   error = 0
   if ((present(verts_connectivity) .neqv. present(verts_offset)) .or. &
       (present(lines_connectivity) .neqv. present(lines_offset)) .or. &
       (present(strips_connectivity) .neqv. present(strips_offset)) .or. &
       (present(polys_connectivity) .neqv. present(polys_offset))) then
      self%error = 1
      error = self%error
      return
   endif
   ! check the types before writing anything
   if (present(verts_connectivity)) then ; if (.not.(is_ids(verts_connectivity).and.is_ids(verts_offset))) error = 1 ; endif
   if (present(lines_connectivity)) then ; if (.not.(is_ids(lines_connectivity).and.is_ids(lines_offset))) error = 1 ; endif
   if (present(strips_connectivity)) then
      if (.not.(is_ids(strips_connectivity).and.is_ids(strips_offset))) error = 1
   endif
   if (present(polys_connectivity)) then ; if (.not.(is_ids(polys_connectivity).and.is_ids(polys_offset))) error = 1 ; endif
   if (error /= 0) then
      self%error = error
      return
   endif
   if (present(verts_connectivity)) call write_block(name='Verts', connectivity=verts_connectivity, offset=verts_offset)
   if (present(lines_connectivity)) call write_block(name='Lines', connectivity=lines_connectivity, offset=lines_offset)
   if (present(strips_connectivity)) call write_block(name='Strips', connectivity=strips_connectivity, offset=strips_offset)
   if (present(polys_connectivity)) call write_block(name='Polys', connectivity=polys_connectivity, offset=polys_offset)
   error = self%error
   contains
      subroutine write_block(name, connectivity, offset)
      !< Write one cell block.
      character(*), intent(in) :: name             !< Block name.
      class(*),     intent(in) :: connectivity(1:) !< Block connectivity.
      class(*),     intent(in) :: offset(1:)       !< Block offsets.

      call self%write_start_tag(name=name)
      call write_ids(data_name='connectivity', ids=connectivity)
      call write_ids(data_name='offsets', ids=offset)
      call self%write_end_tag(name=name)
      endsubroutine write_block

      subroutine write_ids(data_name, ids)
      !< Write an array of ids (or offsets), I4P or I8P.
      character(*), intent(in) :: data_name !< Data name.
      class(*),     intent(in) :: ids(1:)   !< Ids.

      select type(ids)
      type is(integer(I4P))
         error = self%write_dataarray(data_name=data_name, x=ids)
      type is(integer(I8P))
         error = self%write_dataarray(data_name=data_name, x=ids)
      endselect
      endsubroutine write_ids

      pure function is_ids(ids) result(is_valid)
      !< Return true if the array holds ids of a supported kind (I4P or I8P).
      class(*), intent(in) :: ids(1:)  !< Ids.
      logical              :: is_valid !< Check result.

      select type(ids)
      type is(integer(I4P))
         is_valid = .true.
      type is(integer(I8P))
         is_valid = .true.
      class default
         is_valid = .false.
      endselect
      endfunction is_ids
   endfunction write_polydata_cells

   function write_step(self, time) result(error)
   !< Start a time step: a VTKHDF feature (`format='vtkhdf'`), an error in the XML formats, whose time series are `.pvd`
   !< collections of files (`pvd_file`).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   real(R8P),                  intent(in)    :: time  !< Time of the step.
   integer(I4P)                              :: error !< Error status.

   error = 1_I4P
   endfunction write_step

   function write_level(self, level, spacing) result(error)
   !< Start a level of an OverlappingAMR: a VTKHDF feature (`format='vtkhdf'`), an error in the XML formats.
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   integer(I4P),               intent(in)    :: level      !< Level, from 0.
   real(R8P),                  intent(in)    :: spacing(3) !< Spacing of the level.
   integer(I4P)                              :: error      !< Error status.

   error = 1_I4P
   endfunction write_level

   function write_tree(self, tree_id, descriptor, mask) result(error)
   !< Write the tree `tree_id` (its root cell, from 0: i + (nx-1)(j + (ny-1)k) of the root grid) of a HyperTreeGrid, in its
   !< piece, after its coordinates and before its cell data: `descriptor` the refinement (true) of its cells breadth
   !< first, the children of a cell x fastest, every depth but the deepest (an empty descriptor is a tree of one leaf);
   !< `mask` (optional) one value per cell, breadth first, a refined cell not masked. The trees are kept and written as
   !< the `Trees` element (`Descriptors`, `NumberOfVerticesPerDepth`, `TreeIds`, `DepthPerTree`, `Mask`, as VTK 9.7.2
   !< writes a `.htg`) when the cell data open, or at the end of the piece.
   class(xml_writer_abstract), intent(inout)        :: self          !< Writer.
   integer(I4P),               intent(in)           :: tree_id       !< Tree (root cell), from 0.
   logical,                    intent(in)           :: descriptor(:) !< Refinement of the cells, breadth first.
   logical,                    intent(in), optional :: mask(:)       !< Masked cells, breadth first.
   integer(I4P)                                     :: error         !< Error status.
   integer(I8P), allocatable                        :: counts(:)     !< Cells of each depth.
   integer(I8P)                                     :: children      !< Children of a refined cell.
   integer(I8P)                                     :: n_trees       !< Trees of the root grid.
   integer(I8P)                                     :: first         !< Bits of the descriptor used.
   integer(I8P)                                     :: n             !< Cells of a depth.
   integer(I8P)                                     :: refined       !< Cells refined at a depth.
   integer(I8P)                                     :: cells         !< Cells of the tree.

   error = 1_I4P
   if (self%topology /= 'HyperTreeGrid') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree is for a HyperTreeGrid'
      return
   elseif (.not.self%is_htg_open .or. self%is_htg_trees) then
      write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree: in the piece of the HyperTreeGrid, before its cell data'
      return
   endif
   children = int(self%branch_factor, I8P)**count(self%htg_dims > 1)
   n_trees = product(int(max(self%htg_dims - 1, 1), I8P))
   if (tree_id < 0_I4P .or. int(tree_id, I8P) >= n_trees) then
      write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree: the tree '//trim(str(n=tree_id, no_sign=.true.))// &
                           ' is not a root cell (0 to '//trim(str(n=n_trees - 1_I8P, no_sign=.true.))//')'
      return
   elseif (any(self%htg_ids == int(tree_id, I8P))) then
      write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree: the tree '//trim(str(n=tree_id, no_sign=.true.))// &
                           ' is already written'
      return
   endif
   ! the cells of each depth: one root, then the children of the cells refined at the depth before
   counts = [1_I8P]
   first = 0_I8P
   do while (first < size(descriptor, kind=I8P))
      n = counts(size(counts))
      if (first + n > size(descriptor, kind=I8P)) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree: the descriptor ends inside a depth (the cells of '// &
                              'a depth are all given)'
         return
      endif
      refined = count(descriptor(first + 1_I8P:first + n), kind=I8P)
      if (refined == 0_I8P) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree: the descriptor gives the deepest depth, whose '// &
                              'cells are all leaves: leave it out'
         return
      endif
      first = first + n
      counts = [counts, refined * children]
   enddo
   cells = sum(counts)
   if (present(mask)) then
      if (size(mask, kind=I8P) /= cells) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree: the mask needs one value per cell of the tree, '// &
                              trim(str(n=cells, no_sign=.true.))
         return
      elseif (any(mask(1:size(descriptor)) .and. descriptor)) then
         write(stderr, '(A)') 'error: VTKFortran XML writer: write_tree: a refined cell cannot be masked'
         return
      endif
   endif
   self%htg_ids = [self%htg_ids, int(tree_id, I8P)]
   self%htg_depths = [self%htg_depths, size(counts, kind=I8P)]
   self%htg_counts = [self%htg_counts, counts]
   self%htg_bits = [self%htg_bits, descriptor]
   if (present(mask)) then
      self%htg_mask = [self%htg_mask, mask]
      self%htg_has_mask = .true.
   else
      self%htg_mask = [self%htg_mask, spread(.false., 1, int(cells))]
   endif
   error = 0_I4P
   endfunction write_tree

   function htg_trees(self) result(error)
   !< Write the `Trees` element of a HyperTreeGrid, as VTK 9.7.2 writes it: `Descriptors` (Bit), `NumberOfVerticesPerDepth`
   !< (Int64), `TreeIds` (Int64), `DepthPerTree` (UInt32: VTK 9.7.2 crashes on another type), `Mask` (Bit, if a tree has
   !< one), each with its `NumberOfTuples` (VTK reads no tree without them).
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P)                              :: error !< Error status.

   self%is_htg_trees = .true.
   call self%write_start_tag(name='Trees')
   error = self%htg_bit_array('Descriptors', self%htg_bits)
   self%tuples_override = size(self%htg_counts, kind=I8P)
   error = self%write_dataarray(data_name='NumberOfVerticesPerDepth', x=self%htg_counts, is_tuples=.true.)
   self%tuples_override = size(self%htg_ids, kind=I8P)
   error = self%write_dataarray(data_name='TreeIds', x=self%htg_ids, is_tuples=.true.)
   self%tuples_override = size(self%htg_depths, kind=I8P)
   self%data_type_override = 'UInt32'
   error = self%write_dataarray(data_name='DepthPerTree', x=int(self%htg_depths, I4P), is_tuples=.true.)
   if (self%htg_has_mask) error = self%htg_bit_array('Mask', self%htg_mask)
   call self%write_end_tag(name='Trees')
   error = self%error
   endfunction htg_trees

   function htg_bit_array(self, name, bits) result(error)
   !< Write a `type="Bit"` DataArray: one value (0, 1) per bit in ASCII, the bits packed MSB first in bytes otherwise, as
   !< vtkBitArray is written; `NumberOfTuples` the bits.
   class(xml_writer_abstract), intent(inout) :: self    !< Writer.
   character(*),               intent(in)    :: name    !< Name of the array.
   logical,                    intent(in)    :: bits(:) !< The bits.
   integer(I4P)                              :: error   !< Error status.
   integer(I1P), allocatable                 :: bytes(:) !< The bits, as written.
   integer(I4P)                              :: b, k, v !< Counters, a byte value.

   if (self%format_ch == 'ascii') then
      bytes = merge(1_I1P, 0_I1P, bits)
   else
      allocate(bytes((size(bits) + 7) / 8))
      do b=1, size(bytes)
         v = 0
         do k=1, 8
            v = 2 * v
            if ((b - 1) * 8 + k <= size(bits)) then
               if (bits((b - 1) * 8 + k)) v = v + 1
            endif
         enddo
         if (v > 127) v = v - 256
         bytes(b) = int(v, I1P)
      enddo
   endif
   self%data_type_override = 'Bit'
   self%tuples_override = size(bits, kind=I8P)
   error = self%write_dataarray(data_name=name, x=bytes, is_tuples=.true.)
   endfunction htg_bit_array

   function htg_attributes(self) result(attributes)
   !< The attributes of the HyperTreeGrid element: `BranchFactor`, `TransposedRootIndexing` (0: the trees x fastest),
   !< `Dimensions` (points of the root grid), and the interface arrays if named.
   class(xml_writer_abstract), intent(in) :: self       !< Writer.
   character(len=:), allocatable          :: attributes !< The attributes.

   attributes = 'BranchFactor="'//trim(str(n=self%branch_factor, no_sign=.true.))//'" TransposedRootIndexing="0" '// &
                'Dimensions="'//trim(str(n=self%htg_dims(1), no_sign=.true.))//' '// &
                trim(str(n=self%htg_dims(2), no_sign=.true.))//' '//trim(str(n=self%htg_dims(3), no_sign=.true.))//'"'
   if (len(self%htg_normals) > 0) attributes = attributes//' InterfaceNormalsName="'//attr_text(self%htg_normals)// &
                                               '" InterfaceInterceptsName="'//attr_text(self%htg_intercepts)//'"'
   endfunction htg_attributes

   function htg_finish(self) result(error)
   !< At finalize, close a HyperTreeGrid: its element if no piece wrote it (a grid without trees), its trees if not
   !< written; nothing for another topology.
   class(xml_writer_abstract), intent(inout) :: self  !< Writer.
   integer(I4P)                              :: error !< Error status.

   error = 0_I4P
   if (self%topology /= 'HyperTreeGrid') return
   if (.not.self%is_htg_open) then
      call self%write_start_tag(name='HyperTreeGrid', attributes=self%htg_attributes())
      self%is_htg_open = .true.
   endif
   if (.not.self%is_htg_trees) error = self%htg_trees()
   error = self%error
   endfunction htg_finish

   function set_interface(self, normals, intercepts) result(error)
   !< Name the interface arrays of a HyperTreeGrid (`InterfaceNormalsName`, `InterfaceInterceptsName` of its element, as
   !< VTK writes them): cell arrays of 3 components. Before its piece (`write_piece`), which writes the element.
   class(xml_writer_abstract), intent(inout) :: self       !< Writer.
   character(*),               intent(in)    :: normals    !< Cell array of the interface normals.
   character(*),               intent(in)    :: intercepts !< Cell array of the interface intercepts.
   integer(I4P)                              :: error      !< Error status.

   error = 1_I4P
   if (self%topology /= 'HyperTreeGrid') then
      write(stderr, '(A)') 'error: VTKFortran XML writer: set_interface is for a HyperTreeGrid'
   elseif (self%is_htg_open) then
      write(stderr, '(A)') 'error: VTKFortran XML writer: set_interface comes before the piece of the HyperTreeGrid'
   elseif (len_trim(normals) == 0 .or. len_trim(intercepts) == 0) then
      write(stderr, '(A)') 'error: VTKFortran XML writer: set_interface needs the names of the two arrays'
   else
      self%htg_normals = trim(normals)
      self%htg_intercepts = trim(intercepts)
      error = 0_I4P
   endif
   endfunction set_interface

   ! write_parallel methods
   function write_parallel_open_block(self, name, pieces) result(error)
   !< Write a block (open) container, or with `pieces` a `Piece` (a vtkMultiPieceDataSet: its datasets are its pieces, as
   !< VTK writes a multi-piece block of a `.vtm`).
   !<
   !< Blocks can be nested: each open block is a new level. The children of a level (blocks and datasets) are indexed from 0
   !< in the order they are written, as VTK numbers the children of a multi-block dataset.
   class(xml_writer_abstract), intent(inout)        :: self   !< Writer.
   character(*),               intent(in), optional :: name   !< Block name.
   logical,                    intent(in), optional :: pieces !< A Piece (multi-piece dataset), not a Block.
   integer(I4P)                                     :: error  !< Error status.
   type(string)                                     :: buffer !< Buffer string.
   integer(I4P)                                     :: child  !< Index of the block in its level.
   logical                                          :: is_piece !< A Piece.

   is_piece = .false.
   if (present(pieces)) is_piece = pieces
   child = self%next_vtm_index()
   buffer = 'index="'//trim(str(child, .true.))//'"'
   if (present(name)) buffer = buffer//' name="'//attr_text(name)//'"'
   self%vtm_index = [self%vtm_index, 0_I4P] ! a new level, its children start from 0
   if (.not.allocated(self%vtm_piece)) allocate(self%vtm_piece(0))
   self%vtm_piece = [self%vtm_piece, is_piece]
   call self%write_start_tag(name=trim(merge('Piece', 'Block', is_piece)), attributes=buffer%chars())
   error = self%error
   endfunction write_parallel_open_block

   function write_parallel_close_block(self) result(error)
   !< Close a block container.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   integer(I4P)                              :: error     !< Error status.
   integer(I4P), allocatable                 :: levels(:) !< Open levels, the closed one dropped.
   logical,      allocatable                 :: kinds(:)  !< Open levels kinds, the closed one dropped.
   logical                                   :: is_piece  !< The closed level is a Piece.

   if (allocated(self%vtm_index)) then
      if (size(self%vtm_index) > 1) then
         ! through a copy: nvfortran 26.9 does not shrink a component assigned a section of itself
         levels = self%vtm_index(1:size(self%vtm_index)-1)
         self%vtm_index = levels
      endif
   endif
   is_piece = .false.
   if (allocated(self%vtm_piece)) then
      if (size(self%vtm_piece) > 0) then
         is_piece = self%vtm_piece(size(self%vtm_piece))
         kinds = self%vtm_piece(1:size(self%vtm_piece)-1)
         self%vtm_piece = kinds
      endif
   endif
   call self%write_end_tag(name=trim(merge('Piece', 'Block', is_piece)))
   error = self%error
   endfunction write_parallel_close_block

   function next_vtm_index(self) result(vtm_index)
   !< Return the index of the next child (block or dataset) of the current level of a multi-block file, and count it.
   class(xml_writer_abstract), intent(inout) :: self      !< Writer.
   integer(I4P)                              :: vtm_index !< Index of the next child.

   if (.not.allocated(self%vtm_index)) self%vtm_index = [0_I4P] ! root level
   vtm_index = self%vtm_index(size(self%vtm_index))
   self%vtm_index(size(self%vtm_index)) = vtm_index + 1_I4P
   endfunction next_vtm_index

   function write_parallel_dataarray(self, data_name, data_type, number_of_components) result(error)
   !< Write parallel (partitioned) VTK-XML dataarray info: `PDataArray`, or `PArray` for the type `String` (as VTK declares
   !< a string array).
   class(xml_writer_abstract), intent(inout)        :: self                 !< Writer.
   character(*),               intent(in)           :: data_name            !< Data name.
   character(*),               intent(in)           :: data_type            !< Type of dataarray.
   integer(I4P),               intent(in), optional :: number_of_components !< Number of dataarray components.
   integer(I4P)                                     :: error                !< Error status.
   type(string)                                     :: buffer               !< Buffer string.

   if (present(number_of_components)) then
      buffer = 'type="'//attr_text(data_type)//'" Name="'//attr_text(data_name)//&
               '" NumberOfComponents="'//trim(str(number_of_components, .true.))//'"'
   else
      buffer = 'type="'//attr_text(data_type)//'" Name="'//attr_text(data_name)//'"'
   endif
   if (trim(adjustl(data_type)) == 'String') then
      call self%write_self_closing_tag(name='PArray', attributes=buffer%chars())
   else
      call self%write_self_closing_tag(name='PDataArray', attributes=buffer%chars())
   endif
   error = self%error
   endfunction write_parallel_dataarray

   function write_parallel_geo(self, source, nx1, nx2, ny1, ny2, nz1, nz2) result(error)
   !< Write parallel (partitioned) VTK-XML geo source file.
   class(xml_writer_abstract), intent(inout)        :: self   !< Writer.
   character(*),               intent(in)           :: source !< Source file name containing the piece data.
   integer(I4P),               intent(in), optional :: nx1    !< Initial node of x axis.
   integer(I4P),               intent(in), optional :: nx2    !< Final node of x axis.
   integer(I4P),               intent(in), optional :: ny1    !< Initial node of y axis.
   integer(I4P),               intent(in), optional :: ny2    !< Final node of y axis.
   integer(I4P),               intent(in), optional :: nz1    !< Initial node of z axis.
   integer(I4P),               intent(in), optional :: nz2    !< Final node of z axis.
   integer(I4P)                                     :: error  !< Error status.
   type(string)                                     :: buffer !< Buffer string.

   select case (self%topology%chars())
   case('PRectilinearGrid', 'PStructuredGrid', 'PImageData')
      buffer = 'Extent="'// &
               trim(str(n=nx1))//' '//trim(str(n=nx2))//' '// &
               trim(str(n=ny1))//' '//trim(str(n=ny2))//' '// &
               trim(str(n=nz1))//' '//trim(str(n=nz2))//'" Source="'//attr_text(source)//'"'
   case('PUnstructuredGrid', 'PPolyData', 'PTable')
      buffer = 'Source="'//attr_text(source)//'"'
   endselect
   call self%write_self_closing_tag(name='Piece', attributes=buffer%chars())
   error = self%error
   endfunction write_parallel_geo

   function write_parallel_block_file(self, file_index, filename, name) result(error)
   !< Write single file that belong to the current block.
   class(xml_writer_abstract), intent(inout)        :: self       !< Writer.
   integer(I4P),               intent(in)           :: file_index !< Index of file in the list.
   character(*),               intent(in)           :: filename   !< Wrapped file names.
   character(*),               intent(in), optional :: name       !< Names attributed to wrapped file.
   integer(I4P)                                     :: error      !< Error status.

   ! the explicit index is used, and the next child of the current level follows it
   if (.not.allocated(self%vtm_index)) self%vtm_index = [0_I4P]
   self%vtm_index(size(self%vtm_index)) = file_index + 1_I4P
   if (present(name)) then
      call self%write_self_closing_tag(name='DataSet',                                      &
                                       attributes='index="'//trim(str(file_index, .true.))//&
                                                 '" file="'//attr_text(filename)//      &
                                                 '" name="'//attr_text(name)//'"')
   else
      call self%write_self_closing_tag(name='DataSet',                                       &
                                       attributes='index="'//trim(str(file_index, .true.))// &
                                                 '" file="'//attr_text(filename)//'"')
   endif
   error = self%error
   endfunction write_parallel_block_file

   function write_parallel_block_files_array(self, filenames, names) result(error)
   !< Write list of files that belong to the current block (list passed as rank 1 array).
   !<
   !<#### Example of usage: 3 files blocks
   !<```fortran
   !< error = vtm%write_files_list_of_block(filenames=['file_1.vts','file_2.vts','file_3.vtu'])
   !<```
   !<
   !<#### Example of usage: 3 files blocks with custom name
   !<```fortran
   !< error = vtm%write_files_list_of_block(filenames=['file_1.vts','file_2.vts','file_3.vtu'],&
   !<                                       names=['block-bar','block-foo','block-baz'])
   !<```
   class(xml_writer_abstract), intent(inout)        :: self         !< Writer.
   character(*),               intent(in)           :: filenames(:) !< List of VTK-XML wrapped file names.
   character(*),               intent(in), optional :: names(:)     !< List names attributed to wrapped files.
   integer(I4P)                                     :: error        !< Error status.
   integer(I4P)                                     :: f            !< File counter.
   integer(I4P)                                     :: child         !< Index of the dataset in its level.

   if (present(names)) then
      if (size(names, dim=1)==size(filenames, dim=1)) then
         do f=1, size(filenames, dim=1)
            child = self%next_vtm_index()
            call self%write_self_closing_tag(name='DataSet',                                     &
                                             attributes='index="'//trim(str(child, .true.))//               &
                                                       '" file="'//attr_text(filenames(f))// &
                                                       '" name="'//attr_text(names(f))//'"')
         enddo
      endif
   else
      do f=1,size(filenames, dim=1)
         child = self%next_vtm_index()
         call self%write_self_closing_tag(name='DataSet',                                &
                                          attributes='index="'//trim(str(child, .true.))//               &
                                                    '" file="'//attr_text(filenames(f))//'"')
      enddo
   endif
   error = self%error
   endfunction write_parallel_block_files_array

   function write_parallel_block_files_string(self, filenames, names, delimiter) result(error)
   !< Write list of files that belong to the current block (list passed as single string).
   !<
   !<#### Example of usage: 3 files blocks
   !<```fortran
   !< error = vtm%write_files_list_of_block(filenames='file_1.vts file_2.vts file_3.vtu')
   !<```
   !<
   !<#### Example of usage: 3 files blocks with custom name
   !<```fortran
   !< error = vtm%write_files_list_of_block(filenames='file_1.vts file_2.vts file_3.vtu',&
   !<                                       names='block-bar block-foo block-baz')
   !<```
   class(xml_writer_abstract), intent(inout)        :: self          !< Writer.
   character(*),               intent(in)           :: filenames     !< List of VTK-XML wrapped file names.
   character(*),               intent(in), optional :: names         !< List names attributed to wrapped files.
   character(*),               intent(in), optional :: delimiter     !< Delimiter character.
   integer(I4P)                                     :: error         !< Error status.
   type(string), allocatable                        :: filenames_(:) !< List of VTK-XML wrapped file names.
   type(string), allocatable                        :: names_(:)     !< List names attributed to wrapped files.
   type(string)                                     :: delimiter_    !< Delimiter character.
   type(string)                                     :: buffer        !< A string buffer.
   integer(I4P)                                     :: f             !< File counter.
   integer(I4P)                                     :: child         !< Index of the dataset in its level.

   delimiter_ = ' ' ; if (present(delimiter)) delimiter_ = delimiter
   buffer = filenames
   call buffer%split(tokens=filenames_, sep=delimiter_%chars())
   if (present(names)) then
      buffer = names
      call buffer%split(tokens=names_, sep=delimiter_%chars())
      if (size(names_, dim=1)==size(filenames_, dim=1)) then
         do f=1, size(filenames_, dim=1)
            child = self%next_vtm_index()
            call self%write_self_closing_tag(name='DataSet',                                      &
                                             attributes='index="'//trim(str(child, .true.))//               &
                                                       '" file="'//attr_text(filenames_(f)%chars())// &
                                                       '" name="'//attr_text(names_(f)%chars())//'"')
         enddo
      endif
   else
      do f=1,size(filenames_, dim=1)
         child = self%next_vtm_index()
         call self%write_self_closing_tag(name='DataSet',                               &
                                          attributes='index="'//trim(str(child, .true.))//               &
                                                    '" file="'//attr_text(filenames_(f)%chars())//'"')
      enddo
   endif
   error = self%error
   endfunction write_parallel_block_files_string
endmodule vtk_fortran_vtk_file_xml_writer_abstract
