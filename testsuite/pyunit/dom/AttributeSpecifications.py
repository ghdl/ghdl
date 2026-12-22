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
# Testsuite:        Check libghdl IIR translation of attribute specifications.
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

from pyVHDLModel.Declaration import EntityClass, EntityNameListMarker
from pyVHDLModel.Formatting.VHDL import VHDLWriter

from pyGHDL.dom.Attribute import AttributeSpecification, AllEntityNameList, OthersEntityNameList
from pyGHDL.dom.Name import SimpleName
from pyGHDL.dom.NonStandard import Design, Document

if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class EntityNameLists(TestCase):
    """
    The entity name list of an attribute specification is a list of names, :vhdlkw:`others` or :vhdlkw:`all`. Both
    reserved words became an empty list of names before, and ``VHDLWriter`` wrote ``attribute keep of  : signal ...``.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        sourceCode = dedent("""\
            entity e is
            end entity;

            architecture rtl of e is
              signal s, t : bit;
              attribute keep : boolean;
              attribute keep of s, t : signal is true;
              attribute keep of others : signal is false;
              attribute keep of all : label is true;
            begin
            end architecture;
            """)
        cls._design = Design()
        document = Document(cls._root / "EntityNameLists.vhdl", sourceCode)
        cls._design.Documents.append(document)
        cls._names, cls._others, cls._all = document.Architectures["e"]["rtl"].DeclaredItems[2:]

    def test_Names(self) -> None:
        """``attribute keep of s, t : signal is true;``"""
        specification = self._names

        self.assertIsInstance(specification, AttributeSpecification)
        self.assertIsInstance(specification.Identifiers, list)
        self.assertEqual(2, len(specification.Identifiers))
        for name in specification.Identifiers:
            self.assertIsInstance(name, SimpleName)
        self.assertEqual(["s", "t"], [name.Identifier for name in specification.Identifiers])
        self.assertIs(EntityClass.Signal, specification.EntityClass)
        self.assertEqual("attribute keep of s, t : signal is true;\n", VHDLWriter().Format(specification))

    def test_Others(self) -> None:
        """``attribute keep of others : signal is false;``"""
        specification = self._others

        self.assertIsInstance(specification, AttributeSpecification)
        self.assertIsInstance(specification.Identifiers, OthersEntityNameList)
        self.assertIsInstance(specification.Identifiers, EntityNameListMarker)
        self.assertIs(specification, specification.Identifiers.Parent)
        self.assertEqual("others", str(specification.Identifiers))
        self.assertIs(EntityClass.Signal, specification.EntityClass)
        self.assertEqual("attribute keep of others : signal is false;\n", VHDLWriter().Format(specification))

    def test_All(self) -> None:
        """``attribute keep of all : label is true;``"""
        specification = self._all

        self.assertIsInstance(specification, AttributeSpecification)
        self.assertIsInstance(specification.Identifiers, AllEntityNameList)
        self.assertIsInstance(specification.Identifiers, EntityNameListMarker)
        self.assertIs(specification, specification.Identifiers.Parent)
        self.assertEqual("all", str(specification.Identifiers))
        self.assertIs(EntityClass.Label, specification.EntityClass)
        self.assertEqual("attribute keep of all : label is true;\n", VHDLWriter().Format(specification))
