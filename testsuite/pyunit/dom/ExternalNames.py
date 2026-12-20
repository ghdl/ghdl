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
# Testsuite:        Check libghdl IIR translation of external names.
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
from pyGHDL.dom.Name import (
    DesignRootPathName,
    LibraryRootPathName,
    RelativeUpPathName,
    SimplePathName,
    IndexedPathName,
    ExternalConstantName,
    ExternalSignalName,
    ExternalVariableName,
)
from pyGHDL.dom.Symbol import SimpleSubtypeSymbol, ConstrainedArraySubtypeSymbol

if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class ExternalNames(TestCase):
    """
    External names (``<<signal .tb.dut.s : bit>>``, VHDL-2008) raised ``DOMException: Unknown name kind``. They are
    translated to an external constant, signal or variable name, whose pathname is a chain of path names.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, declarations: str, statements: str = "") -> list:
        testName = currentframe().f_back.f_code.co_name[5:]
        filename = self._root / f"{self.__class__.__name__}_{testName}.vhdl"
        sourceCode = dedent("""\
            architecture sim of tb is
            {declarations}
            begin
            {statements}
            end architecture;
            """).format(declarations=declarations, statements=statements)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Architectures["tb"]["sim"]

    def test_AbsolutePathname(self) -> None:
        """``<<signal .tb.dut.s : bit>>``"""
        architecture = self.parse("  alias a is <<signal .tb.dut.s : bit>>;")
        alias = architecture.DeclaredItems[0]
        name = alias.Name.Name

        self.assertIsInstance(name, ExternalSignalName)
        self.assertIsInstance(name.Subtype, SimpleSubtypeSymbol)
        objectName = name.Pathname
        self.assertIsInstance(objectName, SimplePathName)
        self.assertEqual("s", objectName.Identifier)
        self.assertEqual("dut", objectName.Prefix.Identifier)
        self.assertEqual("tb", objectName.Prefix.Prefix.Identifier)
        self.assertIsInstance(objectName.Root, DesignRootPathName)
        self.assertIs(name, objectName.Root.Parent)
        self.assertEqual("alias a is <<signal .tb.dut.s : bit>>;\n", VHDLWriter().Format(alias))

    def test_PackagePathname(self) -> None:
        """``<<constant @work.pkg.c : natural>>``"""
        architecture = self.parse("  alias a is <<constant @work.pkg.c : natural>>;")
        alias = architecture.DeclaredItems[0]
        name = alias.Name.Name

        self.assertIsInstance(name, ExternalConstantName)
        self.assertEqual("c", name.Pathname.Identifier)
        self.assertEqual("pkg", name.Pathname.Prefix.Identifier)
        self.assertIsInstance(name.Pathname.Root, LibraryRootPathName)
        self.assertEqual("work", name.Pathname.Root.Identifier)
        self.assertEqual("alias a is <<constant @work.pkg.c : natural>>;\n", VHDLWriter().Format(alias))

    def test_RelativePathname(self) -> None:
        """``<<variable ^.^.inst.v : integer>>``"""
        architecture = self.parse("  alias a is <<variable ^.^.inst.v : integer>>;")
        alias = architecture.DeclaredItems[0]
        name = alias.Name.Name

        self.assertIsInstance(name, ExternalVariableName)
        up = name.Pathname.Prefix.Prefix
        self.assertIsInstance(up, RelativeUpPathName)
        self.assertIsInstance(up.Prefix, RelativeUpPathName)
        self.assertIsNone(up.Prefix.Prefix)
        self.assertEqual("alias a is <<variable ^.^.inst.v : integer>>;\n", VHDLWriter().Format(alias))

    def test_IndexedPathName(self) -> None:
        """``<<signal dut.gen(3).s : bit_vector(7 downto 0)>>`` - a generate statement label with an index."""
        architecture = self.parse("  alias a is <<signal dut.gen(3).s : bit_vector(7 downto 0)>>;")
        alias = architecture.DeclaredItems[0]
        name = alias.Name.Name

        self.assertIsInstance(name.Subtype, ConstrainedArraySubtypeSymbol)
        generate = name.Pathname.Prefix
        self.assertIsInstance(generate, IndexedPathName)
        self.assertEqual("gen", generate.Identifier)
        self.assertEqual("3", str(generate.Index))
        self.assertIsInstance(generate.Root, SimplePathName)
        self.assertEqual("dut", generate.Root.Identifier)
        self.assertEqual("alias a is <<signal dut.gen(3).s : bit_vector(7 downto 0)>>;\n", VHDLWriter().Format(alias))

    def test_InExpressionAndTarget(self) -> None:
        """``<<signal .tb.dut.t : bit>> <= <<signal .tb.dut.s : bit>>;``"""
        architecture = self.parse("", "  <<signal .tb.dut.t : bit>> <= <<signal .tb.dut.s : bit>>;")
        statement = architecture.Statements[0]

        self.assertIsInstance(statement.Target.Name, ExternalSignalName)
        self.assertEqual("t", statement.Target.Name.Pathname.Identifier)
        self.assertEqual(
            "<<signal .tb.dut.t : bit>> <= <<signal .tb.dut.s : bit>>;\n", VHDLWriter().Format(statement)
        )
