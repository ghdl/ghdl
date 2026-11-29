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
# Testsuite:        Check libghdl IIR translation of sliced names.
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

from pyVHDLModel.Base import Direction
from pyVHDLModel.Formatting.VHDL import VHDLWriter

from pyGHDL.dom.NonStandard import Design, Document
from pyGHDL.dom.Literal import IntegerLiteral
from pyGHDL.dom.Name import AttributeName, ParenthesisName, SimpleName, SlicedName
from pyGHDL.dom.Range import RangeFromName, SimpleRange
from pyGHDL.dom.Symbol import ConstrainedScalarSubtypeSymbol, RangeAttributeSymbol, SignalSymbol, VariableSymbol

if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class SlicedNames(TestCase):
    """
    A slice name ``prefix ( discrete_range )`` (IEEE Std 1076-2008, 8.5) keeps its discrete range. The parser reads a
    slice as a parenthesis name; one with a range expression, a discrete subtype indication or a range attribute name as
    its single positional association becomes a sliced name. Any other parenthesis name stays one, because an index and
    a subtype name can't be told apart without semantic analysis.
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
              constant v : bit_vector(7 downto 0) := (others => '0');
              constant r : bit_vector(3 downto 0) := (others => '0');
              type matrix is array (natural range <>, natural range <>) of bit;
              constant m : matrix(0 to 1, 0 to 3) := (others => (others => '0'));
            {declarations}
            end package;
            """).format(declarations=declarations)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Packages["p"].DeclaredItems[4:]

    def test_RangeExpression(self) -> None:
        """``v(3 downto 0)``."""
        (constant,) = self.parse("  constant c : bit_vector(3 downto 0) := v(3 downto 0);")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, SlicedName)
        self.assertIsInstance(name.Prefix, SimpleName)
        self.assertEqual("v", name.Prefix.Identifier)
        self.assertIsInstance(name.Range, SimpleRange)
        self.assertIs(name, name.Range.Parent)
        self.assertIs(Direction.DownTo, name.Range.Direction)
        self.assertIsInstance(name.Range.LeftBound, IntegerLiteral)
        self.assertEqual(3, name.Range.LeftBound.Value)
        self.assertEqual(0, name.Range.RightBound.Value)
        self.assertEqual("constant c : bit_vector(3 downto 0) := v(3 downto 0);\n", VHDLWriter().Format(constant))

    def test_RangeExpression_Bounds(self) -> None:
        """``v(v'low + 3 downto v'low)``: the bounds are expressions."""
        (constant,) = self.parse("  constant c : bit_vector(3 downto 0) := v(v'low + 3 downto v'low);")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, SlicedName)
        self.assertIsInstance(name.Range, SimpleRange)
        self.assertEqual(
            "constant c : bit_vector(3 downto 0) := v(v'low + 3 downto v'low);\n", VHDLWriter().Format(constant)
        )

    def test_RangeAttribute(self) -> None:
        """``v(r'range)``."""
        (constant,) = self.parse("  constant c : bit_vector(3 downto 0) := v(r'range);")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, SlicedName)
        self.assertIsInstance(name.Range, RangeFromName)
        self.assertIs(name, name.Range.Parent)
        self.assertIsInstance(name.Range.Symbol, RangeAttributeSymbol)
        self.assertIsInstance(name.Range.Symbol.Name, AttributeName)
        self.assertEqual("range", name.Range.Symbol.Name.Identifier)
        self.assertEqual("r", name.Range.Symbol.Name.Prefix.Identifier)
        self.assertEqual("constant c : bit_vector(3 downto 0) := v(r'range);\n", VHDLWriter().Format(constant))

    def test_RangeAttribute_ReverseRange(self) -> None:
        """``v(r'reverse_range)``."""
        (constant,) = self.parse("  constant c : bit_vector(0 to 3) := v(r'reverse_range);")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, SlicedName)
        self.assertIsInstance(name.Range, RangeFromName)
        self.assertEqual("reverse_range", name.Range.Symbol.Name.Identifier)

    def test_RangeAttribute_Parameter(self) -> None:
        """``v(m'range(2))``: the range attribute name has a parameter."""
        (constant,) = self.parse("  constant c : bit_vector(0 to 3) := v(m'range(2));")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, SlicedName)
        self.assertIsInstance(name.Range, RangeFromName)
        attributeName = name.Range.Symbol.Name
        self.assertIsInstance(attributeName, AttributeName)
        self.assertEqual("range", attributeName.Identifier)
        self.assertEqual(2, attributeName.Parameter.Value)
        self.assertEqual("constant c : bit_vector(0 to 3) := v(m'range(2));\n", VHDLWriter().Format(constant))

    def test_SubtypeIndication(self) -> None:
        """``v(natural range 3 downto 0)``: a discrete subtype indication."""
        (constant,) = self.parse("  constant c : bit_vector(3 downto 0) := v(natural range 3 downto 0);")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, SlicedName)
        self.assertIsInstance(name.Range, RangeFromName)
        self.assertIsInstance(name.Range.Symbol, ConstrainedScalarSubtypeSymbol)
        self.assertEqual(
            "constant c : bit_vector(3 downto 0) := v(natural range 3 downto 0);\n", VHDLWriter().Format(constant)
        )

    def test_Index(self) -> None:
        """``v(2)`` stays a parenthesis name."""
        (constant,) = self.parse("  constant b : bit := v(2);")

        name = constant.DefaultExpression.Name
        self.assertIsInstance(name, ParenthesisName)
        self.assertEqual("constant b : bit := v(2);\n", VHDLWriter().Format(constant))

    def test_Index_FunctionAttribute(self) -> None:
        """``v(r'length - 1)`` and ``v(r'length)``: an attribute of kind function is an index."""
        first, second = self.parse("  constant b : bit := v(r'length - 1);\n  constant c : bit := v(r'length);")

        self.assertIsInstance(first.DefaultExpression.Name, ParenthesisName)
        self.assertIsInstance(second.DefaultExpression.Name, ParenthesisName)

    def test_Target(self) -> None:
        """A slice as the target of a signal and a variable assignment."""
        sourceCode = dedent("""\
            entity e is
            end entity;

            architecture a of e is
              signal s : bit_vector(7 downto 0);
              signal r : bit_vector(3 downto 0);
            begin
              s(3 downto 0) <= r;

              process
                variable v : bit_vector(7 downto 0);
              begin
                v(r'range) := r;
                wait;
              end process;
            end architecture;
            """)
        document = Document(self._root / f"{self.__class__.__name__}_Target.vhdl", sourceCode)
        self._design.Documents.append(document)
        signalAssignment, process = document.Architectures["e"]["a"].Statements

        self.assertIsInstance(signalAssignment.Target, SignalSymbol)
        self.assertIsInstance(signalAssignment.Target.Name, SlicedName)
        self.assertIsInstance(signalAssignment.Target.Name.Range, SimpleRange)
        self.assertEqual("s(3 downto 0)", VHDLWriter().Format(signalAssignment.Target))

        variableAssignment = process.Statements[0]
        self.assertIsInstance(variableAssignment.Target, VariableSymbol)
        self.assertIsInstance(variableAssignment.Target.Name, SlicedName)
        self.assertIsInstance(variableAssignment.Target.Name.Range, RangeFromName)
        self.assertEqual("v(r'range)", VHDLWriter().Format(variableAssignment.Target))
