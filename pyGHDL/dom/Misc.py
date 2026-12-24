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
# Package module:   DOM: Elements not covered by the VHDL standard.
#
# License:
# ============================================================================
#  Copyright (C) 2019-2022 Tristan Gingold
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
"""
This module implements derived classes for VHDL constructs not covered by another module, e.g. an alias.
"""

from __future__ import annotations

from pyTooling.Decorators import export, InheritDocString, DocStringMergeStrategy

from pyVHDLModel.Declaration import Alias as VHDLModel_Alias
from pyVHDLModel.Subprogram import SubprogramSignature
from pyVHDLModel.Symbol import Symbol, PossibleReference

from pyGHDL.libghdl import utils
from pyGHDL.libghdl._types import Iir
from pyGHDL.libghdl.vhdl import nodes
from pyGHDL.dom import DOMMixin
from pyGHDL.dom._Utils import GetDesignatorOfNode, GetDocumentationOfNode, GetIirKindOfNode, GetNameOfNode


@export
@InheritDocString(VHDLModel_Alias, strategy=DocStringMergeStrategy.BaseLast)
class Alias(VHDLModel_Alias, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Declaration.Alias`.
    """

    def __init__(
        self,
        node: Iir,
        aliasName: str,
        name: Symbol,
        subtype: Symbol = None,
        documentation: str = None,
        signature: SubprogramSignature = None,
    ) -> None:
        """
        Initializes an alias declaration.

        :param node:          The IIR node this object was translated from.
        :param aliasName:     The alias' identifier.
        :param name:          Reference to the name being aliased.
        :param subtype:       Optional, reference to the alias' subtype, or ``None`` if none was given.
        :param documentation: Optional, the documentation comment associated with this declaration.
        :param signature:     Optional, the signature selecting an overload of the aliased subprogram, or ``None``.
        """
        super().__init__(aliasName, name, subtype, documentation, signature=signature)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, aliasNode: Iir):
        """
        Translates the IIR node of the alias declaration to an :class:`Alias`.

        :param aliasNode: The IIR node of the alias declaration.
        :returns:         The translated alias declaration.
        """
        from pyGHDL.dom._Translate import GetName, GetSubtypeIndicationFromNode
        from pyGHDL.dom.Symbol import Symbol as DOMSymbol, SimpleSubtypeSymbol

        aliasName = GetDesignatorOfNode(aliasNode)
        documentation = GetDocumentationOfNode(aliasNode)

        signature = None
        nameNode = nodes.Get_Name(aliasNode)
        if GetIirKindOfNode(nameNode) == nodes.Iir_Kind.Signature:
            parameterTypes = [
                SimpleSubtypeSymbol(typeMark, GetName(typeMark))
                for typeMark in utils.flist_iter(nodes.Get_Type_Marks_List(nameNode))
            ]
            returnTypeNode = nodes.Get_Return_Type_Mark(nameNode)
            if returnTypeNode == nodes.Null_Iir:
                returnType = None
            else:
                returnType = SimpleSubtypeSymbol(returnTypeNode, GetName(returnTypeNode))

            signature = SubprogramSignature(parameterTypes, returnType)
            nameNode = nodes.Get_Signature_Prefix(nameNode)

        subtypeIndicationNode = nodes.Get_Subtype_Indication(aliasNode)
        if subtypeIndicationNode == nodes.Null_Iir:
            subtype = None
            if (
                GetIirKindOfNode(nameNode) is nodes.Iir_Kind.Attribute_Name
                and GetNameOfNode(nameNode).lower() == "converse"
            ):
                # 'converse is the only attribute denoting a mode view (VHDL-2019).
                possibleReferences = PossibleReference.View
            else:
                # Without a subtype indication, the alias can refer to almost anything nameable.
                possibleReferences = (
                    PossibleReference.PackageMember | PossibleReference.EnumLiteral | PossibleReference.View
                )
        else:
            subtype = GetSubtypeIndicationFromNode(aliasNode, "alias", aliasName)
            # With a subtype indication, the LRM restricts this to referencing an object.
            possibleReferences = PossibleReference.Object

        name = DOMSymbol(nameNode, GetName(nameNode), possibleReferences)

        return cls(aliasNode, aliasName, name, subtype, documentation, signature)
