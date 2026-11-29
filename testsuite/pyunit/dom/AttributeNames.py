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
# Testsuite:        Check libghdl IIR translation of attribute names.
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
from pyGHDL.dom.Literal import IntegerLiteral, PhysicalIntegerLiteral
from pyGHDL.dom.Name import AttributeName, ParenthesisName, SimpleName

if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class AttributeNames(TestCase):
    """
    An attribute name keeps its signature and its parameter expression: ``prefix [signature] ' designator (expression)``
    (IEEE Std 1076-2008, 8.6). The parser reads ``m'range(2)`` as a parenthesis name, whose prefix is the attribute
    name; the parameter of an attribute of kind range, subtype or signal becomes the attribute name's parameter, while
    the parenthesized expression after an attribute of kind function stays a function call.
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
              type matrix is array (natural range <>, natural range <>) of bit;
              constant m : matrix(0 to 1, 0 to 3) := (others => (others => '0'));
              function f (a : integer) return bit;
            {declarations}
            end package;
            """).format(declarations=declarations)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Packages["p"].DeclaredItems[3:]

    def test_Parameter(self) -> None:
        """``m'range(2)`` in an index constraint."""
        (signal,) = self.parse("  signal s : bit_vector(m'range(2));")

        (name,) = signal.Subtype.Constraints
        self.assertIsInstance(name, AttributeName)
        self.assertEqual("range", name.Identifier)
        self.assertIsInstance(name.Prefix, SimpleName)
        self.assertIsInstance(name.Parameter, IntegerLiteral)
        self.assertEqual(2, name.Parameter.Value)
        self.assertIs(name, name.Parameter.Parent)
        self.assertIsNone(name.Signature)
        self.assertEqual("signal s : bit_vector(m'range(2));\n", VHDLWriter().Format(signal))

    def test_Parameter_ReverseRange(self) -> None:
        """``m'reverse_range(2)`` as the range of an integer type."""
        (integerType,) = self.parse("  type index is range m'reverse_range(2);")

        name = integerType.Range
        self.assertIsInstance(name, AttributeName)
        self.assertEqual("reverse_range", name.Identifier)
        self.assertEqual(2, name.Parameter.Value)

    def test_Parameter_Signal(self) -> None:
        """``s'delayed(5 ns)'last_event``: the parameter of a signal attribute in the prefix of another attribute."""
        _, constant = self.parse("  signal s : bit;\n  constant c : time := s'delayed(5 ns)'last_event;")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, AttributeName)
        self.assertEqual("last_event", name.Identifier)
        self.assertIsNone(name.Parameter)
        self.assertIsInstance(name.Prefix, AttributeName)
        self.assertEqual("delayed", name.Prefix.Identifier)
        self.assertIsInstance(name.Prefix.Parameter, PhysicalIntegerLiteral)
        self.assertEqual("constant c : time := s'delayed(5 ns)'last_event;\n", VHDLWriter().Format(constant))

    def test_Parameter_Index(self) -> None:
        """``matrix'index(2)'high`` (VHDL-2019): ``'index`` is an attribute of kind subtype."""
        (constant,) = self.parse("  constant h : integer := matrix'index(2)'high;")

        name = constant.DefaultExpression.Name
        self.assertEqual("high", name.Identifier)
        self.assertEqual("index", name.Prefix.Identifier)
        self.assertEqual(2, name.Prefix.Parameter.Value)

    def test_FunctionCall(self) -> None:
        """``m'length(2)``: ``'length`` is an attribute of kind function, the parenthesis is a function call."""
        (constant,) = self.parse("  constant l : natural := m'length(2);")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, ParenthesisName)
        self.assertIsInstance(name.Prefix, AttributeName)
        self.assertEqual("length", name.Prefix.Identifier)
        self.assertIsNone(name.Prefix.Parameter)
        self.assertEqual("constant l : natural := m'length(2);\n", VHDLWriter().Format(constant))

    def test_Signature(self) -> None:
        """``f[integer return bit]'path_name``: the signature selects an overload of the prefix."""
        (constant,) = self.parse("  constant pn : string := f[integer return bit]'path_name;")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, AttributeName)
        self.assertEqual("path_name", name.Identifier)
        self.assertEqual("f", name.Prefix.Identifier)
        self.assertEqual(("integer",), name.Signature.ParameterTypeNames)
        self.assertEqual("bit", name.Signature.ReturnTypeName)
        self.assertIs(name, name.Signature.Parent)
        self.assertIs(name.Signature, name.Signature.ParameterTypes[0].Parent)
        self.assertIsNone(name.Parameter)
        self.assertEqual("constant pn : string := f[integer return bit]'path_name;\n", VHDLWriter().Format(constant))

    def test_NoSignatureNoParameter(self) -> None:
        """``m'high``."""
        (constant,) = self.parse("  constant x : integer := m'high;")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, AttributeName)
        self.assertIsNone(name.Signature)
        self.assertIsNone(name.Parameter)
