# =============================================================================
#               ____ _   _ ____  _          _
#  _ __  _   _ / ___| | | |  _ \| |      __| | ___  _ __ ___
# | '_ \| | | | |  _| |_| | | | | |     / _` |/ _ \| '_ ` _ \
# | |_) | |_| | |_| |  _  | |_| | |___ | (_| | (_) | | | | | |
# | .__/ \__, |\____|_| |_|____/|_____(_)__,_|\___/|_| |_| |_|
# |_|    |___/
# =============================================================================
# Authors:
#   Patrick Lehmann
#
# Testsuite:        Check libghdl IIR translation of constrained array types.
#
# License:
# ============================================================================
#  Copyright (C) 2019-2026 Tristan Gingold
#
#  This program is free software: you can redistribute it and/or modify
#  it under the terms of the GNU General Public License as published by
#  the Free Software Foundation, either version 2 of the License, or
#  (at your option) any later version.
#
#  This program is distributed in the hope that it will be useful,
#  but WITHOUT ANY WARRANTY; without even the implied warranty of
#  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#  GNU General Public License for more details.
#
#  You should have received a copy of the GNU General Public License
#  along with this program.  If not, see <gnu.org/licenses>.
#
# SPDX-License-Identifier: GPL-2.0-or-later
# ============================================================================
from inspect import currentframe
from pathlib import Path
from textwrap import dedent
from unittest import TestCase

from pyVHDLModel.Formatting.VHDL import VHDLWriter

from pyGHDL.dom.NonStandard import Design, Document
from pyGHDL.dom.Expression import AscendingRangeExpression, DescendingRangeExpression
from pyGHDL.dom.Name import SimpleName
from pyGHDL.dom.Symbol import ConstrainedArraySubtypeSymbol, ConstrainedScalarSubtypeSymbol, SimpleSubtypeSymbol
from pyGHDL.dom.Symbol import ConstrainedRecordSubtypeSymbol, ArrayElementConstraint, RecordElementConstraint
from pyGHDL.dom.Type import ArrayType


if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class ConstrainedArrayTypes(TestCase):
    """
    Translation of constrained array type declarations, which GHDL reports as an anonymous type declaration
    holding an ``Array_Subtype_Definition``. An index constraint is a range, a type mark, or a type mark with a
    range constraint.
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/ConstrainedArray.vhdl"

    @staticmethod
    def _package():
        design = Design()
        document = Document(ConstrainedArrayTypes._filename)
        design.Documents.append(document)
        return document.Packages["constrainedarray"]

    def test_Range(self) -> None:
        """``type ranged_t is array (0 to 3) of bit;``"""
        arrayType = self._package().DeclaredItems[1]

        self.assertIsInstance(arrayType, ArrayType)
        self.assertEqual("ranged_t", arrayType.Identifier)
        self.assertEqual(1, len(arrayType.Dimensions))
        self.assertIsInstance(arrayType.Dimensions[0], AscendingRangeExpression)
        self.assertIsInstance(arrayType.ElementType, SimpleSubtypeSymbol)
        self.assertEqual("type ranged_t is array (0 to 3) of bit;\n", VHDLWriter().Format(arrayType))

    def test_TypeMark(self) -> None:
        """``type enumerated_t is array (state_t) of integer;`` - the index is constrained by a type mark, no box."""
        arrayType = self._package().DeclaredItems[2]

        self.assertIsInstance(arrayType, ArrayType)
        self.assertEqual(1, len(arrayType.Dimensions))
        self.assertIsInstance(arrayType.Dimensions[0], SimpleName)
        self.assertEqual("state_t", arrayType.Dimensions[0].Identifier)
        self.assertIsInstance(arrayType.ElementType, SimpleSubtypeSymbol)
        self.assertEqual("type enumerated_t is array (state_t) of integer;\n", VHDLWriter().Format(arrayType))

    def test_TwoDimensions(self) -> None:
        """``type matrix_t is array (7 downto 0, state_t) of bit_vector(1 downto 0);`` - two dimensions and a
        constrained element subtype."""
        arrayType = self._package().DeclaredItems[3]

        self.assertIsInstance(arrayType, ArrayType)
        self.assertEqual(2, len(arrayType.Dimensions))
        self.assertIsInstance(arrayType.Dimensions[0], DescendingRangeExpression)
        self.assertIsInstance(arrayType.Dimensions[1], SimpleName)
        self.assertIsInstance(arrayType.ElementType, ConstrainedArraySubtypeSymbol)
        self.assertEqual(
            "type matrix_t is array (7 downto 0, state_t) of bit_vector(1 downto 0);\n",
            VHDLWriter().Format(arrayType),
        )

    def test_SubtypeIndication(self) -> None:
        """``type subtyped_t is array (natural range 0 to 7) of bit;`` - the index is a subtype indication with a
        range constraint, which GHDL reports as a ``Subtype_Definition``."""
        arrayType = self._package().DeclaredItems[4]

        self.assertIsInstance(arrayType, ArrayType)
        self.assertEqual(1, len(arrayType.Dimensions))
        self.assertIsInstance(arrayType.Dimensions[0], ConstrainedScalarSubtypeSymbol)
        self.assertIsInstance(arrayType.ElementType, SimpleSubtypeSymbol)
        self.assertEqual("type subtyped_t is array (natural range 0 to 7) of bit;\n", VHDLWriter().Format(arrayType))


class ArrayElementConstraints(TestCase):
    """
    An array constraint is an index constraint or :vhdlkw:`open`, optionally followed by the element constraint of
    the array's element (VHDL-2008). The element constraint was dropped: ``vec_array_t(0 to 3)(7 downto 0)`` became
    ``vec_array_t(0 to 3)``.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, declarations: str) -> list:
        testName = currentframe().f_back.f_code.co_name[5:]
        filename = self._root / f"{self.__class__.__name__}_{testName}.vhdl"
        sourceCode = dedent("""\
            package p is
              type vec_array_t is array (natural range <>) of bit_vector;
              type matrix_t is array (integer range <>) of vec_array_t;
              type rec_t is record
                data : bit_vector;
              end record;
              type rec_array_t is array (natural range <>) of rec_t;
              type rec_vec_t is record
                arr : vec_array_t;
              end record;
            {declarations}
            end package;
            """).format(declarations=declarations)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Packages["p"].DeclaredItems[5:]

    def test_ArrayElementConstraint(self) -> None:
        """``vec_array_t(0 to 3)(7 downto 0)``"""
        (signal,) = self.parse("  signal s : vec_array_t(0 to 3)(7 downto 0);")
        subtype = signal.Subtype

        self.assertIsInstance(subtype, ConstrainedArraySubtypeSymbol)
        self.assertEqual(1, len(subtype.Constraints))
        self.assertIsInstance(subtype.ElementConstraint, ArrayElementConstraint)
        self.assertIs(subtype, subtype.ElementConstraint.Parent)
        self.assertEqual(1, len(subtype.ElementConstraint.Constraints))
        self.assertIsInstance(subtype.ElementConstraint.Constraints[0], DescendingRangeExpression)
        self.assertIsNone(subtype.ElementConstraint.ElementConstraint)
        self.assertEqual("signal s : vec_array_t(0 to 3)(7 downto 0);\n", VHDLWriter().Format(signal))

    def test_Open(self) -> None:
        """``matrix_t(open)(3 downto -4)``"""
        (subtypeDeclaration,) = self.parse("  subtype s_t is matrix_t(open)(3 downto -4);")
        subtype = subtypeDeclaration.Type

        self.assertIsInstance(subtype, ConstrainedArraySubtypeSymbol)
        self.assertTrue(subtype.IsOpen)
        self.assertIsInstance(subtype.ElementConstraint, ArrayElementConstraint)
        self.assertFalse(subtype.ElementConstraint.IsOpen)
        self.assertEqual("subtype s_t is matrix_t(open)(3 downto -4);\n", VHDLWriter().Format(subtypeDeclaration))

    def test_Nested(self) -> None:
        """``matrix_t(0 to 1)(0 to 2)(7 downto 0)`` - the element constraint has an element constraint itself."""
        (signal,) = self.parse("  signal s : matrix_t(0 to 1)(0 to 2)(7 downto 0);")
        elementConstraint = signal.Subtype.ElementConstraint

        self.assertIsInstance(elementConstraint, ArrayElementConstraint)
        self.assertIsInstance(elementConstraint.ElementConstraint, ArrayElementConstraint)
        self.assertIs(elementConstraint, elementConstraint.ElementConstraint.Parent)
        self.assertEqual("signal s : matrix_t(0 to 1)(0 to 2)(7 downto 0);\n", VHDLWriter().Format(signal))

    def test_RecordElementConstraint(self) -> None:
        """``rec_array_t(0 to 1)(data(7 downto 0))`` - the element of the array is a record."""
        (signal,) = self.parse("  signal s : rec_array_t(0 to 1)(data(7 downto 0));")
        elementConstraint = signal.Subtype.ElementConstraint

        self.assertIsInstance(elementConstraint, RecordElementConstraint)
        self.assertEqual(1, len(elementConstraint.Constraints))
        self.assertEqual("signal s : rec_array_t(0 to 1)(data(7 downto 0));\n", VHDLWriter().Format(signal))

    def test_InRecordConstraint(self) -> None:
        """``rec_vec_t(arr(0 to 3)(7 downto 0))`` - an array element constraint inside a record constraint."""
        (signal,) = self.parse("  signal s : rec_vec_t(arr(0 to 3)(7 downto 0));")
        subtype = signal.Subtype

        self.assertIsInstance(subtype, ConstrainedRecordSubtypeSymbol)
        (constraint,) = subtype.Constraints.values()
        self.assertIsInstance(constraint, ArrayElementConstraint)
        self.assertIsInstance(constraint.ElementConstraint, ArrayElementConstraint)
        self.assertEqual("signal s : rec_vec_t(arr(0 to 3)(7 downto 0));\n", VHDLWriter().Format(signal))
