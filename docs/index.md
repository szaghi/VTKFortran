---
layout: home

hero:
  name: VTKFortran
  text: VTK files from pure Fortran
  image:
    light: /logo.svg
    dark: /logo-dark.svg
    alt: VTKFortran (Visualization Toolkit files in pure Fortran), a vortex dipole brushed over an AMR grid
  tagline: "Visualization Toolkit files in pure Fortran: Write the VTK XML formats that ParaView and VisIt read: image, rectilinear, structured and unstructured grids, polygonal data, parallel pieces, multi-block assemblies, time series. ASCII, binary, raw or zlib compressed. Then read them back. Pure Fortran 2008, no VTK to install."
  actions:
    - theme: brand
      text: Quick start
      link: /#quick-start
    - theme: alt
      text: Tutorial
      link: /manual/tutorial/01-first-file
    - theme: alt
      text: Cookbook
      link: /manual/cookbook
    - theme: alt
      text: Reference
      link: /guide/features
    - theme: alt
      text: API
      link: /api/
    - theme: alt
      text: View on GitHub
      link: https://github.com/szaghi/VTKFortran
features:
  - icon:
      light: /icons/datasets.svg
      dark: /icons/datasets-dark.svg
      width: 44
      height: 44
    title: Every VTK XML dataset
    details: "Image data, rectilinear, structured and unstructured grids (polyhedra included), polygonal data with vertices, lines, strips and polygons; tables, block-structured and tree-based AMR."
    link: /guide/topologies#image-data-vti
    linkText: Topologies
  - icon:
      light: /icons/encodings.svg
      dark: /icons/encodings-dark.svg
      width: 44
      height: 44
    title: Any format, zlib too
    details: "ASCII to read by eye, base64 binary inline, raw binary appended for speed; the binary formats compressed as VTK does, byte for byte; VTKHDF, one HDF5 file, with HDF5."
    link: /guide/formats#output-format-selection
    linkText: Formats
  - icon:
      light: /icons/parallel.svg
      dark: /icons/parallel-dark.svg
      width: 44
      height: 44
    title: Parallel pieces
    details: "Each rank writes its own piece, one rank writes the .pvtu, .pvts, .pvtr, .pvti or .pvtp header, ghost cells marked as ParaView expects; or all the ranks write one .vtkhdf together. Every file keeps its own state: OpenMP threads write files at the same time too, with ifx or nvfortran."
    link: /guide/parallel
    linkText: Parallel files
  - icon:
      light: /icons/time.svg
      dark: /icons/time-dark.svg
      width: 44
      height: 44
    title: Time series
    details: "A .pvd collection valid after every step, or the whole series in one .vtkhdf valid after every piece: a crashed run still opens; restarts append to it."
    link: /guide/parallel#time-series-pvd
    linkText: Time series
  - icon:
      light: /icons/assemblies.svg
      dark: /icons/assemblies-dark.svg
      width: 44
      height: 44
    title: Assemblies
    details: "Multi-block .vtm files with blocks nested to any depth, mirroring the parts of a model."
    link: /guide/parallel#nested-blocks
    linkText: Multi-block
  - icon:
      light: /icons/readback.svg
      dark: /icons/readback-dark.svg
      width: 44
      height: 44
    title: Read them back
    details: "Every file VTKFortran writes, VTKHDF included, and the same files written by VTK, read array by array without loading the whole file; parallel headers checked against their pieces."
    link: /guide/reading
    linkText: Reading
  - icon:
      light: /icons/fielddata.svg
      dark: /icons/fielddata-dark.svg
      width: 44
      height: 44
    title: Field data and metadata
    details: "Time, cycle, solver name and any global array or string attached to the dataset; active scalars and vectors chosen for the reader."
    link: /guide/data#field-data-global-metadata
    linkText: Field data
  - icon:
      light: /icons/kinds.svg
      dark: /icons/kinds-dark.svg
      width: 44
      height: 44
    title: All kinds, all ranks
    details: "Every PENF kind from I1P to R8P, ranks 1 to 4, scalars, vectors and tensors; unsigned arrays such as vtkGhostType."
    link: /guide/data#writing-arrays
    linkText: Data arrays
  - icon:
      light: /icons/bigdata.svg
      dark: /icons/bigdata-dark.svg
      width: 44
      height: 44
    title: Big data
    details: "Arrays beyond 2 GiB with UInt64 headers, more than 2^31 elements, 64-bit connectivity; appended data kept on disk while writing."
    link: /guide/formats#large-meshes-64-bit-counts-and-connectivity
    linkText: Large meshes
  - icon:
      light: /icons/build.svg
      dark: /icons/build-dark.svg
      width: 44
      height: 44
    title: Any build
    details: "CMake, FoBiS or fpm; gfortran, ifx and nvfortran pass every test. Small dependencies, fetched for you; zlib and HDF5 optional."
    link: /guide/installation
    linkText: Installation
---

<script setup>
import { VPTeamMembers } from 'vitepress/theme-without-fonts'

const authors = [
  {
    avatar: 'https://github.com/szaghi.png',
    name: 'Stefano Zaghi',
    title: 'Chief Yak Shaver & Serial Library Resurrector',
    desc: 'Has written more XML from Fortran than anyone should, then taught it to read the XML back.',
    links: [{ icon: 'github', link: 'https://github.com/szaghi' }],
  },
]
</script>

## Quick start

A real session: a short program writes a torus as a structured grid with a temperature and a velocity field, then a
second one reads the file back and prints what it holds.

<p align="center"><img src="./examples/images/quickstart-cast.svg" alt="a terminal session: the quick start program writes torus.vts, the head of the file is shown, the inspect program lists its arrays"></p>

This is the whole program: compute the points and the fields, then one call for each part of the file. `torus.vts`
opened in ParaView is the first image of the [gallery](#gallery).

<<< @/examples/snippets/quickstart.f90

Reading is as short: `initialize` with `action='read'`, then ask for what you need. The `inspect` program of the session:

<<< @/examples/snippets/inspect.f90

Every example on these pages is a program compiled and run to produce the output and the images shown.

Build it from the sources, install the latest release, or add it to the dependencies of your project:

::: code-group

```bash [From the sources]
git clone https://github.com/szaghi/VTKFortran && cd VTKFortran
fobis fetch                                                   # BeFoR64, FACE, FoXy, PENF, StringiFor
fobis build --mode static-gnu                                 # static/libvtkfortran.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the 45 test programs
```

```bash [One-line installer]
# the latest release into ~/.local, usable through pkg-config
curl -fsSL https://github.com/szaghi/VTKFortran/releases/latest/download/install.sh | bash
```

```ini [FoBiS dependency]
[dependencies]
deps_dir   = src/third_party
BeFoR64    = https://github.com/szaghi/BeFoR64 :: branch=master      # VTKFortran's own dependencies: fobis fetch
FACE       = https://github.com/szaghi/FACE :: branch=master         # is not transitive
FoXy       = https://github.com/szaghi/FoXy :: branch=master
PENF       = https://github.com/szaghi/PENF :: branch=master
StringiFor = https://github.com/szaghi/StringiFor :: branch=master
VTKFortran = https://github.com/szaghi/VTKFortran :: branch=master
```

```toml [fpm dependency]
[dependencies]
VTKFortran = { git = "https://github.com/szaghi/VTKFortran", branch = "master" }
```

:::

The [installation](/guide/installation) page has the installer's options and the CMake and fpm builds, with zlib and
HDF5. The [tutorial](/manual/) builds a heat solver's output chapter by chapter; the [cookbook](/manual/cookbook) has a
recipe per dataset, format and parallel file; the [reference](/guide/features) maps every feature to its page.

## Gallery

Datasets written by the examples of these pages, rendered by ParaView; each links to the page with its program.

| | | |
|---|---|---|
| [![a torus, written by the quick start program, rendered by ParaView: a structured grid coloured by its temperature](./examples/images/quickstart.png)](#quick-start) | [![four blocks of four hexahedra, one colour per rank, read by ParaView from the VTKHDF file written by the four ranks](./examples/images/vtkhdf_mpi.png)](/manual/cookbook#write-one-vtkhdf-from-mpi-ranks) | [![the quadtrees of the HyperTreeGrid example, refined around a circle, coloured by depth, read by ParaView from the VTKHDF file](./examples/images/vtkhdf_htg.png)](/manual/cookbook#a-tree-based-amr) |
| **A torus**: the structured grid of the quick start and its temperature | **Four ranks, one file**: each MPI rank writes its partition of one `.vtkhdf` | **A tree-based AMR**: quadtrees refined around a circle, coloured by depth |
| [![a cube described as a polyhedron, a tetrahedron and a wedge](./examples/images/polyhedron.png)](/manual/cookbook#cells-of-any-type-polyhedra-included-unstructuredgrid) | [![a quarter of an annulus with its curvilinear cells](./examples/images/curvilinear.png)](/manual/cookbook#a-curvilinear-grid-structuredgrid) | [![the 14 linear VTK cells, from the vertex to the pyramid, their points numbered in VTK order](./examples/images/ref_cells.png)](/guide/topologies#cell-types) |
| **Polyhedra**: a cube as a polyhedron, next to a tetrahedron and a wedge | **A curvilinear grid**: a quarter of an annulus coloured by its radius | **The linear cells**: the 14 of VTK, their points in VTK's order |

## Grows with your simulation

From a first file to a parallel, restartable time series: the [tutorial](/manual/tutorial/01-first-file) builds `heat`, a
small solver of the heat equation, chapter by chapter. This is its time series played in ParaView: two hot blobs merging
and cooling down, on the middle plane of the cube.

<p align="center"><img src="./examples/images/heat_4.gif" alt="an animation of the temperature on the middle plane of a cube: two peaks merging and decaying"></p>

| | |
|---|---|
| <img src="./examples/images/heat_6.png" alt="the cube split in four pieces"> | <img src="./examples/images/heat_7.png" alt="the cube cut at the height of eight probes"> |
| [Parallel pieces](/manual/tutorial/06-parallel), ghost cells and a checked header | [An assembly](/manual/tutorial/07-assembly) of the domain and its probes |

Quick answers in the [cookbook](/manual/cookbook): every kind of dataset, data and format, parallel and composite files,
reading.

## Authors

<VPTeamMembers size="medium" :members="authors" />

Contributions are welcome: see the [Contributing](/guide/contributing) page.

## License

VTKFortran is available under your choice of license.

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](https://github.com/szaghi/VTKFortran/blob/master/LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](https://github.com/szaghi/VTKFortran/blob/master/LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](https://github.com/szaghi/VTKFortran/blob/master/LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](https://github.com/szaghi/VTKFortran/blob/master/LICENSE.mit.md) |

© [Stefano Zaghi](https://github.com/szaghi)
