<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)"  srcset="docs/public/logo-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/public/logo.svg">
  <img src="docs/public/logo.svg" alt="VTKFortran, a vortex dipole brushed over an AMR grid" width="320">
</picture>

#### *VTK files from pure Fortran*

### **V**isualization **T**ool**k**it files in pure **Fortran**

> Write the VTK XML formats that ParaView and VisIt read: image, rectilinear, structured and unstructured grids,
> polygonal data, parallel pieces, multi-block assemblies, time series. ASCII, binary, raw or zlib compressed. Then read
> them back. Pure Fortran 2008, no VTK to install.

[![Version](https://img.shields.io/github/v/release/szaghi/VTKFortran?label=version)](https://github.com/szaghi/VTKFortran/releases)
[![CI](https://github.com/szaghi/VTKFortran/actions/workflows/ci.yml/badge.svg)](https://github.com/szaghi/VTKFortran/actions/workflows/ci.yml)
[![Fortran](https://img.shields.io/badge/Fortran-modern-734f96?logo=fortran&logoColor=white)](https://fortran-lang.org/)
[![License: GPL v3](https://img.shields.io/badge/license-GPL%20v3-blue)](LICENSE.gpl3.md)
[![License: BSD-2](https://img.shields.io/badge/license-BSD--2--Clause-blue)](LICENSE.bsd-2.md)
[![License: BSD-3](https://img.shields.io/badge/license-BSD--3--Clause-blue)](LICENSE.bsd-3.md)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE.mit.md)

<div>
<table>
<tr>
<td><b>📐 Every VTK XML dataset</b><br><sub>Image data, rectilinear, structured and unstructured grids (polyhedra included), polygonal data with vertices, lines, strips and polygons; tables, block-structured and tree-based AMR. <a href="https://szaghi.github.io/VTKFortran/guide/topologies#image-data-vti">Topologies</a></sub></td>
<td><b>🗜️ Any format, zlib too</b><br><sub>ASCII to read by eye, base64 binary inline, raw binary appended for speed; the binary formats compressed as VTK does, byte for byte; VTKHDF, one HDF5 file, with HDF5. <a href="https://szaghi.github.io/VTKFortran/guide/formats#output-format-selection">Formats</a></sub></td>
</tr>
<tr>
<td><b>⚡ Parallel pieces</b><br><sub>Each rank writes its own piece, one rank writes the <code>.pvtu</code>, <code>.pvts</code>, <code>.pvtr</code>, <code>.pvti</code> or <code>.pvtp</code> header, ghost cells marked as ParaView expects; or all the ranks write one <code>.vtkhdf</code> together. Every file keeps its own state: OpenMP threads write files at the same time too, with ifx or nvfortran. <a href="https://szaghi.github.io/VTKFortran/guide/parallel">Parallel files</a></sub></td>
<td><b>🎞️ Time series</b><br><sub>A <code>.pvd</code> collection valid after every step, or the whole series in one <code>.vtkhdf</code> valid after every piece: a crashed run still opens; restarts append to it. <a href="https://szaghi.github.io/VTKFortran/guide/parallel#time-series-pvd">Time series</a></sub></td>
</tr>
<tr>
<td><b>🧩 Assemblies</b><br><sub>Multi-block <code>.vtm</code> files with blocks nested to any depth, mirroring the parts of a model. <a href="https://szaghi.github.io/VTKFortran/guide/parallel#nested-blocks">Multi-block</a></sub></td>
<td><b>📖 Read them back</b><br><sub>Every file VTKFortran writes, VTKHDF included, and the same files written by VTK, read array by array without loading the whole file; parallel headers checked against their pieces. <a href="https://szaghi.github.io/VTKFortran/guide/reading">Reading</a></sub></td>
</tr>
<tr>
<td><b>🏷️ Field data and metadata</b><br><sub>Time, cycle, solver name and any global array or string attached to the dataset; active scalars and vectors chosen for the reader. <a href="https://szaghi.github.io/VTKFortran/guide/data#field-data-global-metadata">Field data</a></sub></td>
<td><b>🔢 All kinds, all ranks</b><br><sub>Every PENF kind from <code>I1P</code> to <code>R8P</code>, ranks 1 to 4, scalars, vectors and tensors; unsigned arrays such as <code>vtkGhostType</code>. <a href="https://szaghi.github.io/VTKFortran/guide/data#writing-arrays">Data arrays</a></sub></td>
</tr>
<tr>
<td><b>💾 Big data</b><br><sub>Arrays beyond 2 GiB with <code>UInt64</code> headers, more than 2^31 elements, 64-bit connectivity; appended data kept on disk while writing. <a href="https://szaghi.github.io/VTKFortran/guide/formats#large-meshes-64-bit-counts-and-connectivity">Large meshes</a></sub></td>
<td><b>🧰 Any build</b><br><sub>CMake, FoBiS or fpm; gfortran, ifx and nvfortran pass every test. Small dependencies, fetched for you; zlib and HDF5 optional. <a href="https://szaghi.github.io/VTKFortran/guide/installation">Installation</a></sub></td>
</tr>
</table>
</div>

<table>
<tr>
<td width="33%"><a href="https://szaghi.github.io/VTKFortran/#quick-start"><img src="docs/examples/images/quickstart.png" alt="a torus, written by the quick start program, rendered by ParaView: a structured grid coloured by its temperature"></a><br><sub><b>A torus</b>: the structured grid of the quick start and its temperature, in ParaView</sub></td>
<td width="33%"><a href="https://szaghi.github.io/VTKFortran/manual/cookbook#write-one-vtkhdf-from-mpi-ranks"><img src="docs/examples/images/vtkhdf_mpi.png" alt="four blocks of four hexahedra, one colour per rank, read by ParaView from the VTKHDF file written by the four ranks"></a><br><sub><b>Four ranks, one file</b>: each MPI rank writes its partition of one <code>.vtkhdf</code></sub></td>
<td width="33%"><a href="https://szaghi.github.io/VTKFortran/manual/cookbook#a-tree-based-amr"><img src="docs/examples/images/vtkhdf_htg.png" alt="the quadtrees of the HyperTreeGrid example, refined around a circle, coloured by depth, read by ParaView from the VTKHDF file"></a><br><sub><b>A tree-based AMR</b>: quadtrees refined around a circle, coloured by depth</sub></td>
</tr>
</table>

**[Full documentation](https://szaghi.github.io/VTKFortran/)**: [start](https://szaghi.github.io/VTKFortran/guide/) · [tutorial](https://szaghi.github.io/VTKFortran/manual/) · [cookbook](https://szaghi.github.io/VTKFortran/manual/cookbook) · [reference](https://szaghi.github.io/VTKFortran/guide/features) · [API](https://szaghi.github.io/VTKFortran/api/)

</div>

---

## Quick start

```bash
git clone https://github.com/szaghi/VTKFortran && cd VTKFortran
fobis fetch                                                   # BeFoR64, FACE, FoXy, PENF, StringiFor
fobis build --mode static-gnu                                 # static/libvtkfortran.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the 45 test programs
```

or install the latest release in one line, into `~/.local` and usable through pkg-config (the
[installation page](https://szaghi.github.io/VTKFortran/guide/installation) has its options: build system, compiler,
prefix; CMake and fpm builds, zlib and HDF5 too):

```bash
curl -fsSL https://github.com/szaghi/VTKFortran/releases/latest/download/install.sh | bash
```

as a FoBiS dependency, in the `fobos` of your project (then `fobis fetch && fobis build`):

```ini
[dependencies]
deps_dir   = src/third_party
BeFoR64    = https://github.com/szaghi/BeFoR64 :: branch=master      # VTKFortran's own dependencies: fobis fetch
FACE       = https://github.com/szaghi/FACE :: branch=master         # is not transitive
FoXy       = https://github.com/szaghi/FoXy :: branch=master
PENF       = https://github.com/szaghi/PENF :: branch=master
StringiFor = https://github.com/szaghi/StringiFor :: branch=master
VTKFortran = https://github.com/szaghi/VTKFortran :: branch=master
```

or as an fpm dependency, in your `fpm.toml`:

```toml
[dependencies]
VTKFortran = { git = "https://github.com/szaghi/VTKFortran", branch = "master" }
```

A torus as a structured grid, with a temperature and a velocity at its points, in raw binary (the quick start program
of the documentation):

```fortran
use penf, only : I4P, R8P
use vtk_fortran, only : vtk_file
integer(I4P), parameter :: nu=48, nv=24, nw=3
real(R8P)               :: x(nu,nv,nw), y(nu,nv,nw), z(nu,nv,nw), t(nu,nv,nw), u(nu,nv,nw), v(nu,nv,nw), w(nu,nv,nw)
type(vtk_file)          :: torus
integer(I4P)            :: error

! ... x, y, z the points of the torus, t the temperature, u, v, w the velocity
error = torus%initialize(format='raw', filename='torus.vts', mesh_topology='StructuredGrid', &
                         nx1=1, nx2=nu, ny1=1, ny2=nv, nz1=1, nz2=nw)
error = torus%xml_writer%write_piece(nx1=1, nx2=nu, ny1=1, ny2=nv, nz1=1, nz2=nw)
error = torus%xml_writer%write_geo(n=nu*nv*nw, x=x, y=y, z=z)
error = torus%xml_writer%write_dataarray(location='node', action='open')
error = torus%xml_writer%write_dataarray(data_name='temperature', x=t, one_component=.true.)
error = torus%xml_writer%write_dataarray(data_name='velocity', x=u, y=v, z=w)
error = torus%xml_writer%write_dataarray(location='node', action='close')
error = torus%xml_writer%write_piece()
error = torus%finalize()
```

The [tutorial](https://szaghi.github.io/VTKFortran/manual/) builds a heat solver's output chapter by chapter, from a
first file to a parallel, restartable time series; the [cookbook](https://szaghi.github.io/VTKFortran/manual/cookbook)
has a recipe per dataset, format and parallel file; the [reference](https://szaghi.github.io/VTKFortran/guide/features)
maps every feature to its page.

## Grows with your simulation

From a first file to a parallel, restartable time series: the
[tutorial](https://szaghi.github.io/VTKFortran/manual/tutorial/01-first-file) builds `heat`, a small solver of the heat
equation, chapter by chapter: its [time series](https://szaghi.github.io/VTKFortran/manual/tutorial/04-time-series),
its [parallel pieces](https://szaghi.github.io/VTKFortran/manual/tutorial/06-parallel) with ghost cells and a checked
header, [an assembly](https://szaghi.github.io/VTKFortran/manual/tutorial/07-assembly) of the domain and its probes, a
[restart](https://szaghi.github.io/VTKFortran/manual/tutorial/08-restart) that continues the series. This is its time
series played in ParaView: two hot blobs merging and cooling down, on the middle plane of the cube.

<p align="center"><img src="docs/examples/images/heat_4.gif" alt="an animation of the temperature on the middle plane of a cube: two peaks merging and decaying" width="480"></p>

## Authors

**[Stefano Zaghi](https://github.com/szaghi)**
> *Chief Yak Shaver & Serial Library Resurrector* — has written more XML from Fortran than anyone should, then taught it to read the XML back

Contributions are welcome: see the [Contributing](https://szaghi.github.io/VTKFortran/guide/contributing) page.

## License

VTKFortran is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](LICENSE.mit.md) |

© [Stefano Zaghi](https://github.com/szaghi)
