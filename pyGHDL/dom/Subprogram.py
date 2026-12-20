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
# Package module:   DOM: Interface items (e.g. generic or port)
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
This module implements derived subprogram classes from :mod:`pyVHDLModel.Subprogram`.
"""

from __future__ import annotations

from typing import List, Self

from pyTooling.Decorators import export, InheritDocString, DocStringMergeStrategy
from pyTooling.MetaClasses import ExtendedType

from pyVHDLModel.Symbol import Symbol
from pyVHDLModel.Interface import GenericInterfaceItemMixin, ParameterInterfaceItemMixin
from pyVHDLModel.Subprogram import Procedure as VHDLModel_Procedure, Function as VHDLModel_Function
from pyVHDLModel.Subprogram import Operator as VHDLModel_Operator
from pyVHDLModel.Subprogram import ProcedureMethod as VHDLModel_ProcedureMethod
from pyVHDLModel.Subprogram import FunctionMethod as VHDLModel_FunctionMethod
from pyVHDLModel.Instantiation import FunctionInstantiation as VHDLModel_FunctionInstantiation
from pyVHDLModel.Instantiation import ProcedureInstantiation as VHDLModel_ProcedureInstantiation

from pyGHDL.libghdl._types import Iir
from pyGHDL.libghdl.vhdl import nodes
from pyGHDL.dom import DOMMixin
from pyGHDL.dom._Utils import GetNameOfNode, GetDocumentationOfNode, GetIirKindOfNode
from pyGHDL.dom.Symbol import SimpleSubtypeSymbol


@export
class FunctionParserMixin(metaclass=ExtendedType, mixin=True):
    """
    Mixin translating the IIR node of a function declaration, shared by :class:`Function` and :class:`FunctionMethod`.
    """

    @classmethod
    def parse(cls, functionNode: Iir) -> Self:
        """
        Translates the IIR node of the function declaration to an object of this class.

        :param functionNode: The IIR node of the function declaration.
        :returns:            The translated function declaration.
        """
        from pyGHDL.dom._Translate import (
            GetName,
            GetGenericsFromChainedNodes,
            GetParameterFromChainedNodes,
            GetDeclaredItemsFromChainedNodes,
            GetSequentialStatementsFromChainedNodes,
        )

        functionName = GetNameOfNode(functionNode)
        if functionName.startswith('"'):
            # The designator of an operator is the operator symbol without quotation marks.
            functionName = functionName[1:-1]

        documentation = GetDocumentationOfNode(functionNode)
        isPure = nodes.Get_Pure_Flag(functionNode)

        generics = GetGenericsFromChainedNodes(nodes.Get_Generic_Chain(functionNode))
        parameters = GetParameterFromChainedNodes(nodes.Get_Interface_Declaration_Chain(functionNode))

        returnType = nodes.Get_Return_Type_Mark(functionNode)
        returnTypeName = GetName(returnType)
        returnTypeSymbol = SimpleSubtypeSymbol(returnType, returnTypeName)

        declaredItems = []
        statements = []
        bodyNode = nodes.Get_Subprogram_Body(functionNode)
        if bodyNode != nodes.Null_Iir:
            declaredItems = GetDeclaredItemsFromChainedNodes(
                nodes.Get_Declaration_Chain(bodyNode), "function", functionName
            )
            statements = GetSequentialStatementsFromChainedNodes(
                nodes.Get_Sequential_Statement_Chain(bodyNode), "function", functionName
            )

        return cls(
            functionNode,
            functionName,
            returnTypeSymbol,
            isPure,
            generics,
            parameters,
            declaredItems,
            statements,
            documentation,
        )


@export
@InheritDocString(VHDLModel_Function, strategy=DocStringMergeStrategy.BaseLast)
class Function(VHDLModel_Function, FunctionParserMixin, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Subprogram.Function`.
    """

    def __init__(
        self,
        node: Iir,
        functionName: str,
        returnType: Symbol,
        isPure: bool = True,
        genericItems: List[GenericInterfaceItemMixin] = None,
        parameterItems: List[ParameterInterfaceItemMixin] = None,
        declaredItems: List = None,
        statements: List[SequentialStatement] = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a function.

        :param node:           The IIR node this object was translated from.
        :param functionName:   The function's identifier.
        :param returnType:     Reference to the subtype of the function's return value.
        :param isPure:         Optional, ``True`` if the subprogram was declared pure.
        :param genericItems:   Optional, list of all generics, in declaration order.
        :param parameterItems: Optional, list of all parameters, in declaration order.
        :param declaredItems:  Optional, list of all declared items in this sequential declaration region.
        :param statements:     Optional, list of all sequential statements in the subprogram's body.
        :param documentation:  Optional, the documentation comment associated with this declaration.
        """
        super().__init__(
            functionName,
            returnType,
            isPure,
            genericItems,
            parameterItems,
            declaredItems,
            statements,
            documentation=documentation,
        )
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_Operator, strategy=DocStringMergeStrategy.BaseLast)
class Operator(VHDLModel_Operator, FunctionParserMixin, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Subprogram.Operator`.
    """

    def __init__(
        self,
        node: Iir,
        operatorSymbol: str,
        returnType: Symbol,
        isPure: bool = True,
        genericItems: List[GenericInterfaceItemMixin] = None,
        parameterItems: List[ParameterInterfaceItemMixin] = None,
        declaredItems: List = None,
        statements: List[SequentialStatement] = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes an operator.

        :param node:           The IIR node this object was translated from.
        :param operatorSymbol: The operator symbol without quotation marks.
        :param returnType:     Reference to the subtype of the function's return value.
        :param isPure:         Optional, ``True`` if the subprogram was declared pure.
        :param genericItems:   Optional, list of all generics, in declaration order.
        :param parameterItems: Optional, list of all parameters, in declaration order.
        :param declaredItems:  Optional, list of all declared items in this sequential declaration region.
        :param statements:     Optional, list of all sequential statements in the subprogram's body.
        :param documentation:  Optional, the documentation comment associated with this declaration.
        """
        super().__init__(
            operatorSymbol,
            returnType,
            isPure,
            genericItems,
            parameterItems,
            declaredItems,
            statements,
            documentation=documentation,
        )
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_FunctionMethod, strategy=DocStringMergeStrategy.BaseLast)
class FunctionMethod(VHDLModel_FunctionMethod, FunctionParserMixin, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Subprogram.FunctionMethod`.
    """

    def __init__(
        self,
        node: Iir,
        functionName: str,
        returnType: Symbol,
        isPure: bool = True,
        genericItems: List[GenericInterfaceItemMixin] = None,
        parameterItems: List[ParameterInterfaceItemMixin] = None,
        declaredItems: List = None,
        statements: List[SequentialStatement] = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a function declared as a method of a protected type.

        :param node:           The IIR node this object was translated from.
        :param functionName:   The function's identifier.
        :param returnType:     Reference to the subtype of the function's return value.
        :param isPure:         Optional, ``True`` if the subprogram was declared pure.
        :param genericItems:   Optional, list of all generics, in declaration order.
        :param parameterItems: Optional, list of all parameters, in declaration order.
        :param declaredItems:  Optional, list of all declared items in this sequential declaration region.
        :param statements:     Optional, list of all sequential statements in the subprogram's body.
        :param documentation:  Optional, the documentation comment associated with this declaration.
        """
        super().__init__(
            functionName,
            returnType,
            isPure,
            genericItems,
            parameterItems,
            declaredItems,
            statements,
            documentation=documentation,
        )
        DOMMixin.__init__(self, node)


@export
class ProcedureParserMixin(metaclass=ExtendedType, mixin=True):
    """
    Mixin translating the IIR node of a procedure declaration, shared by :class:`Procedure` and
    :class:`ProcedureMethod`.
    """

    @classmethod
    def parse(cls, procedureNode: Iir) -> Self:
        """
        Translates the IIR node of the procedure declaration to an object of this class.

        :param procedureNode: The IIR node of the procedure declaration.
        :returns:             The translated procedure declaration.
        """
        from pyGHDL.dom._Translate import (
            GetGenericsFromChainedNodes,
            GetParameterFromChainedNodes,
            GetDeclaredItemsFromChainedNodes,
            GetSequentialStatementsFromChainedNodes,
        )

        procedureName = GetNameOfNode(procedureNode)
        documentation = GetDocumentationOfNode(procedureNode)

        generics = GetGenericsFromChainedNodes(nodes.Get_Generic_Chain(procedureNode))
        parameters = GetParameterFromChainedNodes(nodes.Get_Interface_Declaration_Chain(procedureNode))

        declaredItems = []
        statements = []
        bodyNode = nodes.Get_Subprogram_Body(procedureNode)
        if bodyNode != nodes.Null_Iir:
            declaredItems = GetDeclaredItemsFromChainedNodes(
                nodes.Get_Declaration_Chain(bodyNode), "procedure", procedureName
            )
            statements = GetSequentialStatementsFromChainedNodes(
                nodes.Get_Sequential_Statement_Chain(bodyNode), "procedure", procedureName
            )

        return cls(procedureNode, procedureName, generics, parameters, declaredItems, statements, documentation)


@export
@InheritDocString(VHDLModel_Procedure, strategy=DocStringMergeStrategy.BaseLast)
class Procedure(VHDLModel_Procedure, ProcedureParserMixin, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Subprogram.Procedure`.
    """

    def __init__(
        self,
        node: Iir,
        procedureName: str,
        genericItems: List[GenericInterfaceItemMixin] = None,
        parameterItems: List[ParameterInterfaceItemMixin] = None,
        declaredItems: List = None,
        statements: List[SequentialStatement] = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a procedure.

        :param node:           The IIR node this object was translated from.
        :param procedureName:  The procedure's identifier.
        :param genericItems:   Optional, list of all generics, in declaration order.
        :param parameterItems: Optional, list of all parameters, in declaration order.
        :param declaredItems:  Optional, list of all declared items in this sequential declaration region.
        :param statements:     Optional, list of all sequential statements in the subprogram's body.
        :param documentation:  Optional, the documentation comment associated with this declaration.
        """
        super().__init__(
            procedureName,
            genericItems,
            parameterItems,
            declaredItems,
            statements,
            documentation=documentation,
        )
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_ProcedureMethod, strategy=DocStringMergeStrategy.BaseLast)
class ProcedureMethod(VHDLModel_ProcedureMethod, ProcedureParserMixin, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Subprogram.ProcedureMethod`.
    """

    def __init__(
        self,
        node: Iir,
        procedureName: str,
        genericItems: List[GenericInterfaceItemMixin] = None,
        parameterItems: List[ParameterInterfaceItemMixin] = None,
        declaredItems: List = None,
        statements: List[SequentialStatement] = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a procedure declared as a method of a protected type.

        :param node:           The IIR node this object was translated from.
        :param procedureName:  The procedure's identifier.
        :param genericItems:   Optional, list of all generics, in declaration order.
        :param parameterItems: Optional, list of all parameters, in declaration order.
        :param declaredItems:  Optional, list of all declared items in this sequential declaration region.
        :param statements:     Optional, list of all sequential statements in the subprogram's body.
        :param documentation:  Optional, the documentation comment associated with this declaration.
        """
        super().__init__(
            procedureName,
            genericItems,
            parameterItems,
            declaredItems,
            statements,
            documentation=documentation,
        )
        DOMMixin.__init__(self, node)


@export
class FunctionInstantiation(VHDLModel_FunctionInstantiation, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          function add_int is new work.pkg.generic_add generic map (T => integer);

    .. note::

       Neither ``ReturnType`` nor ``IsPure`` can be read here: verified against real GHDL that
       ``Get_Return_Type``/``Get_Pure_Flag`` on a ``Function_Instantiation_Declaration`` are not
       resolved at the parse-only level this project operates at (``Get_Pure_Flag`` returns ``False``
       even for an actually-pure referenced function) - both are properties of the referenced
       uninstantiated function, not the instantiation itself, and can only be known by resolving it.
    """

    def __init__(
        self,
        node: Iir,
        functionName: str,
        subprogramReference: Symbol,
        genericAssociationItems: List = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a function instantiation.

        :param node:                    The IIR node this object was translated from.
        :param functionName:            The function's identifier.
        :param subprogramReference:     Reference to the instantiated generic subprogram.
        :param genericAssociationItems: Optional, list of all generic associations in the generic map aspect.
        :param documentation:           Optional, the documentation comment associated with this declaration.
        """
        super().__init__(
            functionName,
            subprogramReference,
            genericAssociationItems=genericAssociationItems,
            documentation=documentation,
        )
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, functionNode: Iir) -> Self:
        """
        Translates the IIR node of the function declaration to a :class:`FunctionInstantiation`.

        :param functionNode: The IIR node of the function declaration.
        :returns:            The translated function declaration.
        """
        from pyGHDL.dom._Translate import GetName, GetGenericMapAspect
        from pyGHDL.dom.Symbol import SubprogramReferenceSymbol

        functionName = GetNameOfNode(functionNode)
        documentation = GetDocumentationOfNode(functionNode)

        uninstantiatedNameNode = nodes.Get_Uninstantiated_Subprogram_Name(functionNode)
        if GetIirKindOfNode(uninstantiatedNameNode) == nodes.Iir_Kind.Signature:
            # FIXME: same limitation as Alias.parse() - the signature's parameter/return type marks
            #        (used to disambiguate overloaded subprograms) are not captured.
            uninstantiatedNameNode = nodes.Get_Signature_Prefix(uninstantiatedNameNode)
        subprogramReference = SubprogramReferenceSymbol(uninstantiatedNameNode, GetName(uninstantiatedNameNode))

        genericAssociationItems = GetGenericMapAspect(nodes.Get_Generic_Map_Aspect_Chain(functionNode))

        return cls(functionNode, functionName, subprogramReference, genericAssociationItems, documentation)


@export
class ProcedureInstantiation(VHDLModel_ProcedureInstantiation, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          procedure my_proc is new work.pkg.generic_proc generic map (T => integer);
    """

    def __init__(
        self,
        node: Iir,
        procedureName: str,
        subprogramReference: Symbol,
        genericAssociationItems: List = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a procedure instantiation.

        :param node:                    The IIR node this object was translated from.
        :param procedureName:           The procedure's identifier.
        :param subprogramReference:     Reference to the instantiated generic subprogram.
        :param genericAssociationItems: Optional, list of all generic associations in the generic map aspect.
        :param documentation:           Optional, the documentation comment associated with this declaration.
        """
        super().__init__(
            procedureName,
            subprogramReference,
            genericAssociationItems=genericAssociationItems,
            documentation=documentation,
        )
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, procedureNode: Iir) -> Self:
        """
        Translates the IIR node of the procedure declaration to a :class:`ProcedureInstantiation`.

        :param procedureNode: The IIR node of the procedure declaration.
        :returns:             The translated procedure declaration.
        """
        from pyGHDL.dom._Translate import GetName, GetGenericMapAspect
        from pyGHDL.dom.Symbol import SubprogramReferenceSymbol

        procedureName = GetNameOfNode(procedureNode)
        documentation = GetDocumentationOfNode(procedureNode)

        uninstantiatedNameNode = nodes.Get_Uninstantiated_Subprogram_Name(procedureNode)
        if GetIirKindOfNode(uninstantiatedNameNode) == nodes.Iir_Kind.Signature:
            uninstantiatedNameNode = nodes.Get_Signature_Prefix(uninstantiatedNameNode)
        subprogramReference = SubprogramReferenceSymbol(uninstantiatedNameNode, GetName(uninstantiatedNameNode))

        genericAssociationItems = GetGenericMapAspect(nodes.Get_Generic_Map_Aspect_Chain(procedureNode))

        return cls(procedureNode, procedureName, subprogramReference, genericAssociationItems, documentation)
