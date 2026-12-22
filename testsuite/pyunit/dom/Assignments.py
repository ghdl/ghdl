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
# Testsuite:        Check libghdl IIR translation of conditional/selected/force/release assignments.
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
from pathlib import Path
from textwrap import dedent
from unittest import TestCase, expectedFailure

from pyGHDL.dom.NonStandard import Design, Document
from pyGHDL.dom import DOMException
from pyVHDLModel.Base import ForceMode
from pyVHDLModel.Formatting.VHDL import VHDLWriter

from pyGHDL.dom.Symbol import SignalSymbol, VariableSymbol, AggregateSymbol
from pyGHDL.dom.Aggregates import IndexedAggregateElement, RangedAggregateElement
from pyGHDL.dom.Concurrent import ConcurrentSimpleSignalAssignment
from pyGHDL.dom.Concurrent import ConcurrentConditionalSignalAssignment, ConcurrentSelectedSignalAssignment
from pyGHDL.dom.Concurrent import SelectedWaveform, OthersSelectedWaveform
from pyGHDL.dom.Sequential import (
    SequentialVariableAssignment,
    SequentialSimpleSignalAssignment,
    SequentialConditionalVariableAssignment, SequentialConditionalSignalAssignment,
    SequentialSelectedVariableAssignment, SequentialSelectedSignalAssignment,
    SelectedExpression, OthersSelectedExpression,
    SignalForceAssignment, SignalReleaseAssignment,
)


if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class Assignments(TestCase):
    """
    Regression tests: conditional/selected/force/release assignment statements were previously the
    only gap remaining in both the concurrent and sequential statement dispatchers - either warn-only
    (silently dropped) or a hard crash ('Unknown ... statement kind').
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/Assignments.vhdl"

    @staticmethod
    def _architecture():
        design = Design()
        document = Document(Assignments._filename)
        design.Documents.append(document)
        return document.Architectures["assignments"]["rtl"]

    def test_ConcurrentConditionalSignalAssignment(self) -> None:
        """``s <= '1' when sel = 0 else '0' when sel = 1 else 'Z';``"""
        architecture = self._architecture()
        statement = architecture.Statements[0]

        self.assertIsInstance(statement, ConcurrentConditionalSignalAssignment)
        self.assertIsInstance(statement.Target, SignalSymbol)
        self.assertEqual(3, len(statement.ConditionalWaveforms))
        self.assertIsNotNone(statement.ConditionalWaveforms[0].Condition)
        self.assertIsNone(statement.ConditionalWaveforms[-1].Condition)

    def test_ConcurrentSelectedSignalAssignment(self) -> None:
        """``with sel select s2 <= '1' when 0 | 1, '0' when 2, 'Z' when others;`` - includes a
        grouped choice ('0 | 1')."""
        architecture = self._architecture()
        statement = architecture.Statements[1]

        self.assertIsInstance(statement, ConcurrentSelectedSignalAssignment)
        self.assertIsInstance(statement.Target, SignalSymbol)
        self.assertEqual(3, len(statement.SelectedWaveforms))

        grouped = statement.SelectedWaveforms[0]
        self.assertIsInstance(grouped, SelectedWaveform)
        self.assertEqual(2, len(grouped.Choices))

        self.assertIsInstance(statement.SelectedWaveforms[-1], OthersSelectedWaveform)

    def test_SequentialVariableAssignment(self) -> None:
        """``v := '1';``"""
        process = self._architecture().Statements[2]
        statement = process.Statements[0]

        self.assertIsInstance(statement, SequentialVariableAssignment)
        self.assertIsInstance(statement.Target, VariableSymbol)
        self.assertIsNotNone(statement.Expression)

    def test_SequentialConditionalVariableAssignment(self) -> None:
        """``v2 := '1' when sel = 0 else '0' when sel = 1 else 'Z';`` (VHDL-2008)"""
        process = self._architecture().Statements[2]
        statement = process.Statements[1]

        self.assertIsInstance(statement, SequentialConditionalVariableAssignment)
        self.assertIsInstance(statement.Target, VariableSymbol)
        self.assertEqual(3, len(statement.ConditionalExpressions))
        self.assertIsNone(statement.ConditionalExpressions[-1].Condition)

    def test_SequentialConditionalSignalAssignment(self) -> None:
        """``s <= '1' when sel = 0 else '0';`` (sequential form, VHDL-2008)"""
        process = self._architecture().Statements[2]
        statement = process.Statements[2]

        self.assertIsInstance(statement, SequentialConditionalSignalAssignment)
        self.assertIsInstance(statement.Target, SignalSymbol)
        self.assertEqual(2, len(statement.ConditionalWaveforms))

    def test_SequentialSelectedVariableAssignment(self) -> None:
        """``with sel select v := '1' when 0, '0' when others;``"""
        process = self._architecture().Statements[2]
        statement = process.Statements[3]

        self.assertIsInstance(statement, SequentialSelectedVariableAssignment)
        self.assertIsInstance(statement.Target, VariableSymbol)
        self.assertEqual(2, len(statement.SelectedExpressions))
        self.assertIsInstance(statement.SelectedExpressions[0], SelectedExpression)
        self.assertIsInstance(statement.SelectedExpressions[-1], OthersSelectedExpression)

    def test_SequentialSelectedSignalAssignment(self) -> None:
        """``with sel select s <= '1' when 0, '0' when others;`` (sequential form)"""
        process = self._architecture().Statements[2]
        statement = process.Statements[4]

        self.assertIsInstance(statement, SequentialSelectedSignalAssignment)
        self.assertIsInstance(statement.Target, SignalSymbol)
        self.assertEqual(2, len(statement.SelectedWaveforms))

    def test_SignalForceAssignment(self) -> None:
        """``s <= force '1';`` (VHDL-2008)"""
        process = self._architecture().Statements[2]
        statement = process.Statements[5]

        self.assertIsInstance(statement, SignalForceAssignment)
        self.assertIsInstance(statement.Target, SignalSymbol)
        self.assertIsNotNone(statement.Expression)

    def test_SignalReleaseAssignment(self) -> None:
        """``s <= release;`` (VHDL-2008)"""
        process = self._architecture().Statements[2]
        statement = process.Statements[6]

        self.assertIsInstance(statement, SignalReleaseAssignment)
        self.assertIsInstance(statement.Target, SignalSymbol)

    def test_SequentialVariableAssignment_Aggregate(self) -> None:
        """``(v, v2) := bit_vector'("10");`` - the aggregate target was rejected as ``Unknown name kind 'Aggregate'``."""
        process = self._architecture().Statements[2]
        statement = process.Statements[7]

        self.assertIsInstance(statement, SequentialVariableAssignment)
        self.assertIsInstance(statement.Target, AggregateSymbol)
        self.assertEqual(2, len(statement.Target.Targets))
        for target in statement.Target.Targets:
            self.assertIsInstance(target, VariableSymbol)
        self.assertEqual(["v", "v2"], [target.Name.Identifier for target in statement.Target.Targets])

    def test_SequentialSignalAssignment_Aggregate(self) -> None:
        """``(s, s2) <= bit_vector'("01");`` (sequential)"""
        process = self._architecture().Statements[2]
        statement = process.Statements[8]

        self.assertIsInstance(statement, SequentialSimpleSignalAssignment)
        self.assertIsInstance(statement.Target, AggregateSymbol)
        for target in statement.Target.Targets:
            self.assertIsInstance(target, SignalSymbol)

    def test_ConcurrentSignalAssignment_Aggregate(self) -> None:
        """``(s, s2) <= bit_vector'("01");`` (concurrent)"""
        statement = self._architecture().Statements[3]

        self.assertIsInstance(statement, ConcurrentSimpleSignalAssignment)
        self.assertIsInstance(statement.Target, AggregateSymbol)
        for target in statement.Target.Targets:
            self.assertIsInstance(target, SignalSymbol)

    def test_Aggregate_Choice(self) -> None:
        """``(0 => v, 1 => v2) := ...`` - a target aggregate with choices raised ``DOMException``."""
        sourceCode = dedent(
            """\
            architecture rtl of Choices is
              type complex is record
                re, im : bit;
              end record;
              signal c : complex;
            begin
              process is
                variable v, v2 : bit;
                variable w : bit_vector(3 downto 0);
              begin
                (0 => v, 1 => v2) := bit_vector'("10");
                (re => v, im => v2) := c;
                (3 downto 2 => w(1 downto 0), 1 => v, 0 => v2) := "0000";
              end process;
            end architecture;
            """
        )
        document = Document(self._root / "Assignments_AggregateChoice.vhdl", sourceCode)
        process = document.Architectures["choices"]["rtl"].Statements[0]
        indexed, named, ranged = process.Statements

        self.assertIsInstance(indexed.Target, AggregateSymbol)
        first, second = indexed.Target.Elements
        self.assertIsInstance(first, IndexedAggregateElement)
        self.assertEqual("0", str(first.Index))
        self.assertIsInstance(first.Expression, VariableSymbol)
        self.assertIs(first, first.Expression.Parent)
        self.assertEqual(["v", "v2"], [target.Name.Identifier for target in indexed.Target.Targets])

        # Without semantic analysis, a record element name is a choice by expression.
        self.assertEqual(["re", "im"], [element.Index.Name.Identifier for element in named.Target.Elements])

        self.assertIsInstance(ranged.Target.Elements[0], RangedAggregateElement)
        self.assertEqual(3, len(ranged.Target.Targets))

        writer = VHDLWriter()
        self.assertEqual('(0 => v, 1 => v2) := bit_vector\'("10");\n', writer.Format(indexed))
        self.assertEqual("(re => v, im => v2) := c;\n", writer.Format(named))

    def test_Aggregate_Others(self) -> None:
        """``(others => v) := ...`` - :vhdlkw:`others` isn't allowed in an aggregate target."""
        sourceCode = dedent(
            """\
            architecture rtl of Others is
            begin
              process is
                variable v : bit;
              begin
                (others => v) := bit_vector'("10");
              end process;
            end architecture;
            """
        )
        with self.assertRaises(DOMException):
            Document(self._root / "Assignments_AggregateOthers.vhdl", sourceCode)


class MatchingSelectedAssignments(TestCase):
    """
    A matching selected assignment (``with ... select?``, VHDL-2008) has ``IsMatching`` set; the label of a sequential
    selected assignment is kept.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        sourceCode = dedent(
            """\
            entity e is
            end entity;

            architecture rtl of e is
              signal sel : bit_vector(1 downto 0);
              signal s   : bit;
            begin
              with sel select s <= '0' when "00", '1' when others;
              cs: with sel select? s <= '1' when "1-", '0' when others;

              process (sel) is
                variable v : bit;
              begin
                sv: with sel select v := '0' when "00", '1' when others;
                with sel select? v := '1' when "1-", '0' when others;
                with sel select s <= '0' when "00", '1' when others;
                ss: with sel select? s <= '1' when "1-", '0' when others;
              end process;
            end architecture;
            """
        )
        cls._design = Design()
        document = Document(cls._root / "MatchingSelectedAssignments.vhdl", sourceCode)
        cls._design.Documents.append(document)
        cls._architecture = document.Architectures["e"]["rtl"]

    def test_ConcurrentSelectedSignalAssignment(self) -> None:
        """``with sel select s <= ...`` and ``cs: with sel select? s <= ...``"""
        ordinary, matching = self._architecture.Statements[0:2]

        self.assertIsInstance(ordinary, ConcurrentSelectedSignalAssignment)
        self.assertFalse(ordinary.IsMatching)
        self.assertIsInstance(matching, ConcurrentSelectedSignalAssignment)
        self.assertTrue(matching.IsMatching)
        self.assertEqual("cs", matching.Label)

    def test_SequentialSelectedVariableAssignment(self) -> None:
        """``sv: with sel select v := ...`` and ``with sel select? v := ...``"""
        ordinary, matching = self._architecture.Statements[2].Statements[0:2]

        self.assertIsInstance(ordinary, SequentialSelectedVariableAssignment)
        self.assertFalse(ordinary.IsMatching)
        self.assertEqual("sv", ordinary.Label)
        self.assertIsInstance(matching, SequentialSelectedVariableAssignment)
        self.assertTrue(matching.IsMatching)
        self.assertIsNone(matching.Label)

    def test_SequentialSelectedSignalAssignment(self) -> None:
        """``with sel select s <= ...`` and ``ss: with sel select? s <= ...`` (sequential)"""
        ordinary, matching = self._architecture.Statements[2].Statements[2:4]

        self.assertIsInstance(ordinary, SequentialSelectedSignalAssignment)
        self.assertFalse(ordinary.IsMatching)
        self.assertIsNone(ordinary.Label)
        self.assertIsInstance(matching, SequentialSelectedSignalAssignment)
        self.assertTrue(matching.IsMatching)
        self.assertEqual("ss", matching.Label)


class ForceModes(TestCase):
    """
    A force or release assignment has a force mode (``ForceMode``): :vhdlkw:`in`, :vhdlkw:`out`, or ``None`` if the
    source text gives none.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, name: str, statements: str) -> list:
        sourceCode = dedent("""\
            entity e is
            end entity;

            architecture rtl of e is
              signal s : bit;
            begin
              process is
              begin
            {statements}
                wait;
              end process;
            end architecture;
            """).format(statements=statements)
        document = Document(self._root / f"ForceModes_{name}.vhdl", sourceCode)
        self._design.Documents.append(document)

        return document.Architectures["e"]["rtl"].Statements[0].Statements[:-1]

    def test_WithoutForceMode(self) -> None:
        """``fs: s <= force '1';`` and ``rs: s <= release;``"""
        force, release = self.parse("WithoutForceMode", "    fs: s <= force '1';\n    rs: s <= release;")

        self.assertIsInstance(force, SignalForceAssignment)
        self.assertIsNone(force.ForceMode)
        self.assertEqual("fs", force.Label)
        self.assertIsInstance(release, SignalReleaseAssignment)
        self.assertIsNone(release.ForceMode)
        self.assertEqual("rs", release.Label)
        self.assertEqual("fs : s <= force '1';\n", VHDLWriter().Format(force))
        self.assertEqual("rs : s <= release;\n", VHDLWriter().Format(release))

    @expectedFailure
    def test_ForceModes(self) -> None:
        """
        ``s <= force in '1';``, ``s <= force out '0';``, ``s <= release in;`` and ``s <= release out;``

        GHDL's parser (``Parse_Force_Mode_Opt`` in ``vhdl-parse.adb``) records the force mode, but doesn't skip the
        reserved word :vhdlkw:`in` or :vhdlkw:`out`, so it reports a syntax error.
        """
        forceIn, forceOut, releaseIn, releaseOut = self.parse(
            "ForceModes",
            "    s <= force in '1';\n    s <= force out '0';\n    s <= release in;\n    s <= release out;",
        )

        self.assertIs(ForceMode.In, forceIn.ForceMode)
        self.assertIs(ForceMode.Out, forceOut.ForceMode)
        self.assertIs(ForceMode.In, releaseIn.ForceMode)
        self.assertIs(ForceMode.Out, releaseOut.ForceMode)
        self.assertEqual("s <= force in '1';\n", VHDLWriter().Format(forceIn))
        self.assertEqual("s <= release out;\n", VHDLWriter().Format(releaseOut))
