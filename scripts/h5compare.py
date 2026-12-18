#!/usr/bin/env python3
"""Compare two HDF5 files object by object, as h5diff does, with h5py (which reads compressed datasets).

Usage: h5compare.py [--quiet] A.h5 B.h5 [A2.h5 B2.h5 ...]
       h5compare.py --dirs DIR_A DIR_B [--glob '*.vtkhdf']

Every object of each file is compared with the object at the same path of the other: what it is (group, dataset, soft link),
the members of a group, the shape, the kind (integer, unsigned, real, text) and the bytes of each element of a dataset,
its values (NaN equal to NaN), and the attributes of each object (names, kinds, values). The chunks, the filters and the
layout are not compared (they are how the values are stored, not what they are), nor the order of creation of the links.
A text compares by its characters: its padding and its length in the file are reported apart, as `text type` notes, not as
differences. Exit status: 0 when every pair is the same, 1 when one differs, 2 on an error.

The files written by VTKFortran on HDFor are compared so with those written by the HDF5 library (szaghi/HDFor#4 step 2.8):
h5diff cannot, when its HDF5 has no deflate filter.
"""

from __future__ import annotations

import argparse
import sys
from pathlib import Path

import h5py
import numpy as np


def kind(dtype: np.dtype) -> str:
    """The kind of the elements: text, or the numpy kind and size."""
    if h5py.check_string_dtype(dtype) is not None or dtype.kind in "SUO":
        return "text"
    return f"{dtype.kind}{dtype.itemsize}"


def text_type(dtype: np.dtype) -> str:
    """How a text is stored: variable length, or its fixed length."""
    info = h5py.check_string_dtype(dtype)
    if info is not None and info.length is None:
        return "variable"
    return f"fixed {dtype.itemsize}"


def as_text(value) -> list[str]:  # noqa: ANN001
    """The texts of a value, without trailing NULs."""
    flat = np.asarray(value, dtype=object).reshape(-1)
    out = []
    for item in flat:
        if isinstance(item, bytes):
            item = item.decode("utf-8", "replace")
        out.append(str(item).rstrip("\x00"))
    return out


def same_values(a, b) -> bool:  # noqa: ANN001
    """Values equal, NaN equal to NaN."""
    a = np.asarray(a)
    b = np.asarray(b)
    if a.shape != b.shape:
        return False
    if a.dtype.kind == "f" and b.dtype.kind == "f":
        return bool(np.array_equal(a, b, equal_nan=True))
    return bool(np.array_equal(a, b))


def compare_attributes(path: str, a, b, out: list[str], notes: list[str]) -> None:  # noqa: ANN001
    """Compare the attributes of two objects."""
    names_a, names_b = set(a.attrs.keys()), set(b.attrs.keys())
    for name in sorted(names_a ^ names_b):
        out.append(f"{path}: attribute {name} in one file only")
    for name in sorted(names_a & names_b):
        ta, tb = a.attrs.get_id(name).dtype, b.attrs.get_id(name).dtype
        if kind(ta) != kind(tb):
            out.append(f"{path}: attribute {name}: kind {kind(ta)} and {kind(tb)}")
            continue
        va, vb = a.attrs[name], b.attrs[name]
        if kind(ta) == "text":
            if as_text(va) != as_text(vb):
                out.append(f"{path}: attribute {name}: {as_text(va)[:3]} and {as_text(vb)[:3]}")
            elif text_type(ta) != text_type(tb):
                notes.append(f"{path}: attribute {name}: text type {text_type(ta)} and {text_type(tb)}")
        elif np.shape(va) != np.shape(vb) or not same_values(va, vb):
            out.append(f"{path}: attribute {name}: values differ")


def compare(fa: h5py.File, fb: h5py.File) -> tuple[list[str], list[str]]:
    """The differences between two files, and the notes."""
    out: list[str] = []
    notes: list[str] = []

    def link(f: h5py.File, path: str):  # noqa: ANN202
        """The link at a path, None if there is none."""
        try:
            return f.get(path, getlink=True)
        except (KeyError, RuntimeError):
            return None

    def walk(path: str) -> None:
        la = link(fa, path)
        lb = link(fb, path)
        if (la is None) != (lb is None):
            out.append(f"{path}: in one file only")
            return
        if isinstance(la, h5py.SoftLink) or isinstance(lb, h5py.SoftLink):
            if not (isinstance(la, h5py.SoftLink) and isinstance(lb, h5py.SoftLink)) or la.path != lb.path:
                out.append(f"{path}: soft link {getattr(la, 'path', la)} and {getattr(lb, 'path', lb)}")
            return
        a, b = fa[path], fb[path]
        if isinstance(a, h5py.Group) != isinstance(b, h5py.Group):
            out.append(f"{path}: a group in one file, a dataset in the other")
            return
        compare_attributes(path, a, b, out, notes)
        if isinstance(a, h5py.Group):
            names_a, names_b = set(a.keys()), set(b.keys())
            for name in sorted(names_a ^ names_b):
                out.append(f"{path.rstrip('/')}/{name}: in one file only")
            for name in sorted(names_a & names_b):
                walk(f"{path.rstrip('/')}/{name}")
            return
        if a.shape != b.shape:
            out.append(f"{path}: shape {a.shape} and {b.shape}")
            return
        if kind(a.dtype) != kind(b.dtype):
            out.append(f"{path}: kind {kind(a.dtype)} and {kind(b.dtype)}")
            return
        if kind(a.dtype) == "text":
            if as_text(a[()]) != as_text(b[()]):
                out.append(f"{path}: texts differ")
            elif text_type(a.dtype) != text_type(b.dtype):
                notes.append(f"{path}: text type {text_type(a.dtype)} and {text_type(b.dtype)}")
        elif not same_values(a[()], b[()]):
            out.append(f"{path}: values differ")

    walk("/")
    return out, notes


def main() -> int:
    """Compare the pairs of files named."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--dirs", action="store_true", help="compare two directories, file by file")
    parser.add_argument("--glob", default="*", help="the files of the directories compared (--dirs)")
    parser.add_argument("--quiet", action="store_true", help="the summary of each pair only")
    parser.add_argument("paths", nargs="+")
    args = parser.parse_args()
    pairs: list[tuple[Path, Path]] = []
    if args.dirs:
        da, db = Path(args.paths[0]), Path(args.paths[1])
        for a in sorted(da.glob(args.glob)):
            pairs.append((a, db / a.name))
    else:
        paths = [Path(p) for p in args.paths]
        pairs = list(zip(paths[0::2], paths[1::2]))
    status = 0
    for a, b in pairs:
        if not b.exists():
            print(f"MISSING {b}")
            status = max(status, 1)
            continue
        try:
            with h5py.File(a, "r") as fa, h5py.File(b, "r") as fb:
                out, notes = compare(fa, fb)
        except (OSError, KeyError, ValueError, TypeError, RuntimeError) as exc:
            print(f"ERROR   {a.name}: {exc}")
            status = 2
            continue
        print(f"{'SAME   ' if not out else 'DIFFER '} {a.name}: {len(out)} differences, {len(notes)} notes")
        if not args.quiet:
            for line in out + [f"note: {n}" for n in notes]:
                print(f"        {line}")
        if out:
            status = max(status, 1)
    return status


if __name__ == "__main__":
    sys.exit(main())
