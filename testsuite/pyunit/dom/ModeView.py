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
# Testsuite:        Check libghdl IIR translation of VHDL-2019 mode views.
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
from unittest import TestCase

from pyVHDLModel import VHDLVersion
from pyVHDLModel.Name import AttributeName, SimpleName
from pyVHDLModel.Symbol import PossibleReference

from pyGHDL.dom.NonStandard import Design, Document
from pyGHDL.dom.Misc import Alias
from pyGHDL.dom.Symbol import SimpleSubtypeSymbol, ConstrainedArraySubtypeSymbol
from pyGHDL.dom.InterfaceItem import (
    ModeViewDeclaration,
    SimpleModeViewElement,
    CompositeModeViewElement,
    PortViewSignalInterfaceItem,
    ParameterViewSignalInterfaceItem,
)


if __name__ == "__main__":  # pragma: no cover
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class ModeViews(TestCase):
    """
    Checks translation of VHDL-2019 mode views: Mode_View_Declaration, Simple/Array/Record
    Mode_View_Element (Array/Record merged into CompositeModeViewElement), Interface_View_Declaration
    on ports and subprogram parameters (record and array mode view indications, optional subtype indication),
    multi-identifier elements sharing one mode, nested/hierarchical composite elements, the 'converse attribute and
    aliases of mode views.
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/ModeViews.vhdl"

    @staticmethod
    def _design() -> Design:
        design = Design(vhdlVersion=VHDLVersion.VHDL2019)
        document = Document(ModeViews._filename)
        design.Documents.append(document)
        return design

    def test_SimpleAndCompositeElements(self) -> None:
        design = self._design()
        document = design.Documents[0]
        outerView = document.Packages["modeviews"].DeclaredItems[3]

        self.assertIsInstance(outerView, ModeViewDeclaration)
        self.assertEqual("OuterView", outerView.Identifier)
        self.assertEqual(2, len(outerView.Elements))

        ab, c = outerView.Elements
        self.assertIsInstance(ab, SimpleModeViewElement)
        self.assertEqual(("a", "b"), ab.Identifiers)

        self.assertIsInstance(c, CompositeModeViewElement)
        self.assertEqual(("c",), c.Identifiers)
        self.assertEqual("InnerView", c.ModeViewName.Name.Identifier)
        self.assertFalse(c.IsArrayModeView)

    def test_ArrayElements(self) -> None:
        design = self._design()
        arrayView = design.Documents[0].Packages["modeviews"].DeclaredItems[6]

        self.assertIsInstance(arrayView, ModeViewDeclaration)
        self.assertEqual("ArrayView", arrayView.Identifier)

        v, w = arrayView.Elements
        self.assertIsInstance(v, CompositeModeViewElement)
        self.assertEqual(("v",), v.Identifiers)
        self.assertTrue(v.IsArrayModeView)
        self.assertIsInstance(v.ModeViewName.Name, SimpleName)
        self.assertEqual("InnerView", v.ModeViewName.Name.Identifier)

        self.assertIsInstance(w, CompositeModeViewElement)
        self.assertEqual(("w",), w.Identifiers)
        self.assertTrue(w.IsArrayModeView)
        self.assertIsInstance(w.ModeViewName.Name, AttributeName)
        self.assertEqual("converse", w.ModeViewName.Name.Identifier)
        self.assertEqual("InnerView", w.ModeViewName.Name.Prefix.Identifier)

    def test_AliasOfConverse(self) -> None:
        design = self._design()
        alias = design.Documents[0].Packages["modeviews"].DeclaredItems[7]

        self.assertIsInstance(alias, Alias)
        self.assertEqual("OuterConverse", alias.Identifier)
        self.assertIsInstance(alias.Name.Name, AttributeName)
        self.assertEqual("converse", alias.Name.Name.Identifier)
        self.assertEqual("OuterView", alias.Name.Name.Prefix.Identifier)
        self.assertEqual(PossibleReference.View, alias.Name._possibleReferences)

    def test_AliasOfModeView(self) -> None:
        design = self._design()
        alias = design.Documents[0].Packages["modeviews"].DeclaredItems[8]

        self.assertIsInstance(alias, Alias)
        self.assertEqual("OuterAlias", alias.Identifier)
        self.assertIsInstance(alias.Name.Name, SimpleName)
        self.assertEqual("OuterView", alias.Name.Name.Identifier)
        # Parse-only: 'OuterView' could name anything, a mode view among others.
        self.assertIn(PossibleReference.View, alias.Name._possibleReferences)

    def test_ElementsKeepTheirDocumentation(self) -> None:
        """A mode view element is a declaration, so it carries its own comment."""
        design = self._design()
        innerView = design.Documents[0].Packages["modeviews"].DeclaredItems[2]

        x, y = innerView.Elements
        self.assertEqual("--! An output element.", x.Documentation)
        self.assertEqual("--! An input element.", y.Documentation)

    def test_PortWithModeView(self) -> None:
        design = self._design()
        document = design.Documents[0]
        entity = document.Entities["consumer"]

        p1, p2 = entity.PortItems
        self.assertIsInstance(p1, PortViewSignalInterfaceItem)
        self.assertEqual(("p1",), p1.Identifiers)
        self.assertEqual("OuterView", p1.ModeViewIndication.Name.Identifier)
        self.assertFalse(p1.IsArrayModeView)
        self.assertIsNone(p1.SubtypeIndication)

        self.assertIsInstance(p2, PortViewSignalInterfaceItem)
        self.assertEqual(("p2",), p2.Identifiers)
        # 'converse - the reference is an AttributeName, not a plain SimpleName
        self.assertIsInstance(p2.ModeViewIndication.Name, AttributeName)
        self.assertEqual("converse", p2.ModeViewIndication.Name.Identifier)
        self.assertEqual("OuterView", p2.ModeViewIndication.Name.Prefix.Identifier)
        self.assertFalse(p2.IsArrayModeView)
        self.assertIsNone(p2.SubtypeIndication)

    def test_PortWithModeViewIndications(self) -> None:
        design = self._design()
        entity = design.Documents[0].Entities["indications"]

        p1, p2, p34 = entity.PortItems
        self.assertIsInstance(p1, PortViewSignalInterfaceItem)
        self.assertEqual(("p1",), p1.Identifiers)
        self.assertEqual("OuterView", p1.ModeViewIndication.Name.Identifier)
        self.assertFalse(p1.IsArrayModeView)
        self.assertIsInstance(p1.SubtypeIndication, SimpleSubtypeSymbol)
        self.assertEqual("OuterRecord", p1.SubtypeIndication.Name.Identifier)

        self.assertIsInstance(p2, PortViewSignalInterfaceItem)
        self.assertEqual(("p2",), p2.Identifiers)
        self.assertEqual("InnerView", p2.ModeViewIndication.Name.Identifier)
        self.assertTrue(p2.IsArrayModeView)
        self.assertIsInstance(p2.SubtypeIndication, ConstrainedArraySubtypeSymbol)
        self.assertEqual("InnerVector", p2.SubtypeIndication.Name.Identifier)

        self.assertIsInstance(p34, PortViewSignalInterfaceItem)
        self.assertEqual(("p3", "p4"), p34.Identifiers)
        self.assertEqual("InnerView", p34.ModeViewIndication.Name.Identifier)
        self.assertFalse(p34.IsArrayModeView)
        self.assertIsNone(p34.SubtypeIndication)

    def test_ParameterWithModeView(self) -> None:
        design = self._design()
        document = design.Documents[0]
        architecture = document.Architectures["consumer"]["rtl"]
        procedure = architecture.DeclaredItems[0]

        parameter = procedure.ParameterItems[0]
        self.assertIsInstance(parameter, ParameterViewSignalInterfaceItem)
        self.assertEqual(("s",), parameter.Identifiers)
        self.assertEqual("OuterView", parameter.ModeViewIndication.Name.Identifier)
        self.assertFalse(parameter.IsArrayModeView)
        self.assertIsNone(parameter.SubtypeIndication)

    def test_ParameterWithModeViewIndications(self) -> None:
        design = self._design()
        architecture = design.Documents[0].Architectures["indications"]["rtl"]
        procedure = architecture.DeclaredItems[0]

        s, t = procedure.ParameterItems
        self.assertIsInstance(s, ParameterViewSignalInterfaceItem)
        self.assertEqual(("s",), s.Identifiers)
        self.assertEqual("InnerView", s.ModeViewIndication.Name.Identifier)
        self.assertFalse(s.IsArrayModeView)
        self.assertIsInstance(s.SubtypeIndication, SimpleSubtypeSymbol)
        self.assertEqual("InnerRecord", s.SubtypeIndication.Name.Identifier)

        self.assertIsInstance(t, ParameterViewSignalInterfaceItem)
        self.assertEqual(("t",), t.Identifiers)
        self.assertIsInstance(t.ModeViewIndication.Name, AttributeName)
        self.assertEqual("converse", t.ModeViewIndication.Name.Identifier)
        self.assertTrue(t.IsArrayModeView)
        self.assertIsInstance(t.SubtypeIndication, SimpleSubtypeSymbol)
        self.assertEqual("InnerVector", t.SubtypeIndication.Name.Identifier)
