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
# Testsuite:        Check libghdl IIR translation of sequential statements.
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
from unittest import TestCase

from pyGHDL.dom.NonStandard import Design, Document
from pyVHDLModel.Formatting.VHDL import VHDLWriter

from pyGHDL.dom.Sequential import EndlessLoopStatement, WhileLoopStatement, ExitStatement, NextStatement
from pyGHDL.dom.Symbol import LoopSymbol


if __name__ == "__main__":
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class LoopConditions(TestCase):
    """
    Regression tests: WhileLoopStatement, ExitStatement, and NextStatement previously hardcoded
    Condition to None instead of reading it - a while loop's own condition, and the 'when ...'
    clause on exit/next statements, were silently dropped.
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/LoopConditions.vhdl"

    def test_WhileLoopCondition(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["loopconditions"]["rtl"]
        process = architecture.Statements[0]
        loop = process.Statements[0]

        self.assertIsInstance(loop, WhileLoopStatement)
        self.assertIsNotNone(loop.Condition)

    def test_ExitAndNextConditions(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["loopconditions"]["rtl"]
        process = architecture.Statements[0]
        loop = process.Statements[0]

        exitStatement, nextStatement, variableAssignment = loop.Statements

        self.assertIsInstance(exitStatement, ExitStatement)
        self.assertIsNotNone(exitStatement.Condition)

        self.assertIsInstance(nextStatement, NextStatement)
        self.assertIsNotNone(nextStatement.Condition)

        # Regression check: 'i := i + 1;' was previously silently dropped (warn-only), not even
        # appearing in loop.Statements at all.
        from pyGHDL.dom.Sequential import SequentialVariableAssignment
        self.assertIsInstance(variableAssignment, SequentialVariableAssignment)


class LoopLabels(TestCase):
    """
    Next and exit statements passed their own label as the loop label and as a string; the loop label is a
    ``LoopSymbol``, the statement keeps its own label.
    """

    _root = Path(__file__).resolve().parent

    def test_NextAndExitLoopLabels(self):
        sourceCode = """\
entity LoopLabels is
end entity LoopLabels;

architecture rtl of LoopLabels is
begin
	process is
	begin
		outer : for i in 0 to 3 loop
			inner : for j in 0 to 3 loop
				skip : next outer when j = 2;
				exit inner;
			end loop;
		end loop;
		wait;
	end process;
end architecture rtl;
"""
        design = Design()
        document = Document(self._root / "LoopLabels_test.vhdl", sourceCode)
        design.Documents.append(document)

        architecture = document.Architectures["looplabels"]["rtl"]
        process = architecture.Statements[0]
        outerLoop = process.Statements[0]
        innerLoop = outerLoop.Statements[0]
        nextStatement, exitStatement = innerLoop.Statements

        self.assertIsInstance(nextStatement, NextStatement)
        self.assertIsInstance(nextStatement.LoopReference, LoopSymbol)
        self.assertEqual("outer", nextStatement.LoopReference.Name.Identifier)
        self.assertEqual("skip", nextStatement.Label)

        self.assertIsInstance(exitStatement, ExitStatement)
        self.assertIsInstance(exitStatement.LoopReference, LoopSymbol)
        self.assertEqual("inner", exitStatement.LoopReference.Name.Identifier)
        self.assertIsNone(exitStatement.Label)


class EndlessLoops(TestCase):
    """
    A loop statement without iteration scheme is an ``EndlessLoopStatement``; libghdl represents it as a while loop
    without condition.
    """

    _root = Path(__file__).resolve().parent

    def test_EndlessLoop(self) -> None:
        sourceCode = """\
entity EndlessLoops is
end entity EndlessLoops;

architecture rtl of EndlessLoops is
begin
	process is
	begin
		loop
			exit;
		end loop;
		forever : loop
			wait;
		end loop;
	end process;
end architecture rtl;
"""
        design = Design()
        document = Document(self._root / "EndlessLoops_test.vhdl", sourceCode)
        design.Documents.append(document)

        process = document.Architectures["endlessloops"]["rtl"].Statements[0]
        unlabelled, labelled = process.Statements

        self.assertIsInstance(unlabelled, EndlessLoopStatement)
        self.assertNotIsInstance(unlabelled, WhileLoopStatement)
        self.assertIsNone(unlabelled.Label)
        self.assertEqual(1, len(unlabelled.Statements))
        self.assertIsInstance(unlabelled.Statements[0], ExitStatement)
        self.assertEqual("loop\n  exit;\nend loop;\n", VHDLWriter().Format(unlabelled))

        self.assertIsInstance(labelled, EndlessLoopStatement)
        self.assertEqual("forever", labelled.Label)
        self.assertEqual(1, len(labelled.Statements))


class CaseStatements(TestCase):
    """
    Regression tests for sequential case statements: the alternative written directly before ``when others =>`` was
    built from the ``others`` choice node and got the ``others`` statements, and ``when others =>`` itself lost its
    statements.
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/CaseStatements.vhdl"

    @staticmethod
    def _process():
        design = Design()
        document = Document(CaseStatements._filename)
        design.Documents.append(document)

        architecture = document.Architectures["casestatements"]["rtl"]
        return architecture.Statements[0]

    def test_AlternativesBeforeOthers(self) -> None:
        """``when 0 => ... when 1 | 2 => ... when others => ...``"""
        from pyGHDL.dom.Sequential import CaseStatement, Case, OthersCase

        statement = self._process().Statements[0]
        self.assertIsInstance(statement, CaseStatement)

        case0, case12, others = statement.Cases
        self.assertIsInstance(case0, Case)
        self.assertEqual(1, len(case0.Choices))
        self.assertEqual(1, len(case0.Statements))

        self.assertIsInstance(case12, Case)
        self.assertEqual(2, len(case12.Choices))
        self.assertEqual(2, len(case12.Statements))
        self.assertEqual("b", case12.Statements[0].Target.Name.Identifier)
        self.assertEqual("c", case12.Statements[1].Target.Name.Identifier)

        self.assertIsInstance(others, OthersCase)
        self.assertEqual(3, len(others.Statements))
        self.assertEqual("d", others.Statements[0].Target.Name.Identifier)
        self.assertEqual("f", others.Statements[2].Target.Name.Identifier)

    def test_SingleAlternativeBeforeOthers(self) -> None:
        """``when 0 => a := 1; when others => b := 2; c := 3;``"""
        from pyGHDL.dom.Sequential import Case, OthersCase

        statement = self._process().Statements[1]

        case0, others = statement.Cases
        self.assertIsInstance(case0, Case)
        self.assertEqual(1, len(case0.Statements))
        self.assertEqual("a", case0.Statements[0].Target.Name.Identifier)

        self.assertIsInstance(others, OthersCase)
        self.assertEqual(2, len(others.Statements))
        self.assertEqual("b", others.Statements[0].Target.Name.Identifier)
        self.assertEqual("c", others.Statements[1].Target.Name.Identifier)

    def test_OthersWithNullStatement(self) -> None:
        """``when others => null;``"""
        from pyGHDL.dom.Sequential import OthersCase, NullStatement

        statement = self._process().Statements[2]

        others = statement.Cases[1]
        self.assertIsInstance(others, OthersCase)
        self.assertEqual(1, len(others.Statements))
        self.assertIsInstance(others.Statements[0], NullStatement)


class MatchingCaseStatements(TestCase):
    """
    A matching case statement (``case? ... end case?``, VHDL-2008) is a :class:`~pyGHDL.dom.Sequential.CaseStatement`
    with ``IsMatching`` set.
    """

    _root = Path(__file__).resolve().parent

    def test_CaseStatement(self) -> None:
        """``case s is`` and ``case? s is``"""
        from pyGHDL.dom.Sequential import CaseStatement

        sourceCode = dedent(
            """\
            entity e is
            end entity;

            architecture rtl of e is
              signal s : bit_vector(1 downto 0);
            begin
              process (s) is
                variable v : bit;
              begin
                lbl: case s is
                  when "00"   => v := '0';
                  when others => v := '1';
                end case lbl;
                case? s is
                  when "1-"   => v := '1';
                  when others => v := '0';
                end case?;
              end process;
            end architecture;
            """
        )
        design = Design()
        document = Document(self._root / "MatchingCaseStatements_CaseStatement.vhdl", sourceCode)
        design.Documents.append(document)

        process = document.Architectures["e"]["rtl"].Statements[0]
        ordinary, matching = process.Statements

        self.assertIsInstance(ordinary, CaseStatement)
        self.assertFalse(ordinary.IsMatching)
        self.assertEqual("lbl", ordinary.Label)
        self.assertIsInstance(matching, CaseStatement)
        self.assertTrue(matching.IsMatching)
        self.assertIsNone(matching.Label)

        vhdl = VHDLWriter().Format(process)
        self.assertIn("case? s is", vhdl)
        self.assertIn("end case?;", vhdl)
