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
# Testsuite:        Check libghdl IIR translation of concurrent statements.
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

from pyGHDL.dom.Concurrent import (
    ConcurrentAssertStatement,
    ConcurrentBlockStatement,
    ConcurrentConditionalSignalAssignment,
    ConcurrentProcedureCall,
    ConcurrentSelectedSignalAssignment,
    ConcurrentSimpleSignalAssignment,
    ProcessStatement,
)
from pyGHDL.dom.Expression import EqualExpression
from pyGHDL.dom.Name import AllName, SimpleName
from pyGHDL.dom.NonStandard import Design, Document

if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class ProcessSensitivityList(TestCase):
    """
    A process sensitivity list holds the names of the listed signals. ``process (all)`` holds a single ``AllName``
    without prefix; a process without sensitivity list has ``None``.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, statements: str) -> list:
        testName = currentframe().f_back.f_code.co_name[5:]
        filename = self._root / f"{self.__class__.__name__}_{testName}.vhdl"
        sourceCode = dedent("""\
            entity e is
            end entity;

            architecture a of e is
              signal clk, d, q : bit;
            begin
            {statements}
            end architecture;
            """).format(statements=statements)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Architectures["e"]["a"].Statements

    def test_All(self) -> None:
        (process,) = self.parse("\n".join(["  process (all)", "  begin", "    q <= d;", "  end process;"]))

        self.assertIsInstance(process, ProcessStatement)
        (name,) = process.SensitivityList
        self.assertIsInstance(name, AllName)
        self.assertIsNone(name.Prefix)
        self.assertEqual(
            "process (all) is\nbegin\n  q <= d;\nend process;\n",
            VHDLWriter().Format(process),
        )

    def test_Names(self) -> None:
        (process,) = self.parse("\n".join(["  process (clk, d)", "  begin", "    q <= d;", "  end process;"]))

        clk, d = process.SensitivityList
        self.assertIsInstance(clk, SimpleName)
        self.assertEqual("clk", clk.Identifier)
        self.assertIsInstance(d, SimpleName)
        self.assertEqual("d", d.Identifier)

    def test_None(self) -> None:
        (process,) = self.parse("\n".join(["  process", "  begin", "    wait;", "  end process;"]))

        self.assertIsNone(process.SensitivityList)


class PostponedStatements(TestCase):
    """
    A process, a concurrent procedure call, a concurrent assertion and a concurrent signal assignment can be
    :vhdlkw:`postponed` (``IsPostponed``).
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, statements: str) -> list:
        testName = currentframe().f_back.f_code.co_name[5:]
        filename = self._root / f"{self.__class__.__name__}_{testName}.vhdl"
        sourceCode = dedent("""\
            entity e is
            end entity;

            architecture a of e is
              signal s, t, g : bit;

              procedure log (x : bit) is
              begin
              end procedure;
            begin
            {statements}
            end architecture;
            """).format(statements=statements)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Architectures["e"]["a"].Statements

    def test_Processes(self) -> None:
        labeled, unlabeled, plain = self.parse(
            "\n".join(
                [
                    "  p1: postponed process (s) begin end process;",
                    "  postponed process begin wait; end postponed process;",
                    "  process begin wait; end process;",
                ]
            )
        )

        self.assertIsInstance(labeled, ProcessStatement)
        self.assertTrue(labeled.IsPostponed)
        self.assertEqual("p1", labeled.Label)
        self.assertTrue(unlabeled.IsPostponed)
        self.assertFalse(plain.IsPostponed)
        self.assertEqual("p1 : postponed process (s) is\nbegin\nend process p1;\n", VHDLWriter().Format(labeled))
        self.assertEqual("postponed process is\nbegin\n  wait;\nend process;\n", VHDLWriter().Format(unlabeled))

    def test_ProcedureCalls(self) -> None:
        postponed, plain = self.parse("\n".join(["  c1: postponed log(s);", "  log(s);"]))

        self.assertIsInstance(postponed, ConcurrentProcedureCall)
        self.assertTrue(postponed.IsPostponed)
        self.assertEqual("c1", postponed.Label)
        self.assertFalse(plain.IsPostponed)
        self.assertEqual("c1 : postponed log(s);\n", VHDLWriter().Format(postponed))

    def test_Assertions(self) -> None:
        postponed, plain = self.parse(
            "\n".join(["  a1: postponed assert s = '1' report \"x\";", "  assert s = '1';"])
        )

        self.assertIsInstance(postponed, ConcurrentAssertStatement)
        self.assertTrue(postponed.IsPostponed)
        self.assertEqual("a1", postponed.Label)
        self.assertFalse(plain.IsPostponed)

    def test_SignalAssignments(self) -> None:
        simple, conditional, selected, plain = self.parse(
            "\n".join(
                [
                    "  c2: postponed t <= s;",
                    "  c3: postponed t <= s when g = '1' else '0';",
                    "  c4: postponed with s select t <= '1' when '0', '0' when others;",
                    "  t <= s;",
                ]
            )
        )

        self.assertIsInstance(simple, ConcurrentSimpleSignalAssignment)
        self.assertTrue(simple.IsPostponed)
        self.assertEqual("c2", simple.Label)
        self.assertIsInstance(conditional, ConcurrentConditionalSignalAssignment)
        self.assertTrue(conditional.IsPostponed)
        self.assertEqual("c3", conditional.Label)
        self.assertIsInstance(selected, ConcurrentSelectedSignalAssignment)
        self.assertTrue(selected.IsPostponed)
        self.assertEqual("c4", selected.Label)
        self.assertFalse(plain.IsPostponed)
        self.assertEqual("c2 : postponed t <= s;\n", VHDLWriter().Format(simple))
        self.assertTrue(VHDLWriter().Format(conditional).startswith("c3 : postponed t <= s when"))
        self.assertTrue(VHDLWriter().Format(selected).startswith("c4 : postponed with s select"))


class GuardedBlocks(TestCase):
    """
    A block statement can have a guard condition (``GuardCondition``); a concurrent signal assignment in it can be
    :vhdlkw:`guarded` (``IsGuarded``).
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, statements: str) -> list:
        testName = currentframe().f_back.f_code.co_name[5:]
        filename = self._root / f"{self.__class__.__name__}_{testName}.vhdl"
        sourceCode = dedent("""\
            entity e is
            end entity;

            architecture a of e is
              signal s, t, g : bit;
            begin
            {statements}
            end architecture;
            """).format(statements=statements)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Architectures["e"]["a"].Statements

    def test_GuardCondition(self) -> None:
        guarded, plain = self.parse(
            "\n".join(
                [
                    "  b1: block (g = '1') begin",
                    "    t <= guarded s;",
                    "  end block;",
                    "  b2: block is begin end block;",
                ]
            )
        )

        self.assertIsInstance(guarded, ConcurrentBlockStatement)
        self.assertIsInstance(guarded.GuardCondition, EqualExpression)
        self.assertEqual("b1", guarded.Label)
        self.assertEqual(1, len(guarded.Statements))
        self.assertIsNone(plain.GuardCondition)
        self.assertTrue(VHDLWriter().Format(guarded).startswith("b1 : block (g = '1')\nbegin\n"))

    def test_GuardedSignalAssignments(self) -> None:
        (block,) = self.parse(
            "\n".join(
                [
                    "  b1: block (g = '1') begin",
                    "    c1: t <= guarded s;",
                    "    c2: t <= guarded s when g = '1' else '0';",
                    "    c3: with s select t <= guarded '1' when '0', '0' when others;",
                    "    t <= s;",
                    "  end block;",
                ]
            )
        )
        simple, conditional, selected, plain = block.Statements

        self.assertIsInstance(simple, ConcurrentSimpleSignalAssignment)
        self.assertTrue(simple.IsGuarded)
        self.assertEqual("c1", simple.Label)
        self.assertIsInstance(conditional, ConcurrentConditionalSignalAssignment)
        self.assertTrue(conditional.IsGuarded)
        self.assertIsInstance(selected, ConcurrentSelectedSignalAssignment)
        self.assertTrue(selected.IsGuarded)
        self.assertFalse(plain.IsGuarded)
        self.assertEqual("c1 : t <= guarded s;\n", VHDLWriter().Format(simple))
        self.assertTrue(VHDLWriter().Format(conditional).startswith("c2 : t <= guarded s when"))
        self.assertIn("select t <= guarded '1' when", VHDLWriter().Format(selected))
