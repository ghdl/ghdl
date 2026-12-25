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
This module implements derived interface item classes from :mod:`pyVHDLModel.Interface`.
"""

from __future__ import annotations

from typing import List, Iterable, Self, Optional as Nullable

from pyTooling.Decorators import export, InheritDocString, DocStringMergeStrategy

from pyVHDLModel.Base import Mode, ExpressionUnion
from pyVHDLModel.Symbol import Symbol, InterfaceSubprogramDefaultSymbols
from pyVHDLModel.Interface import ParameterInterfaceItemMixin
from pyVHDLModel.Interface import GenericConstantInterfaceItem as VHDLModel_GenericConstantInterfaceItem
from pyVHDLModel.Interface import GenericTypeInterfaceItem as VHDLModel_GenericTypeInterfaceItem
from pyVHDLModel.Interface import GenericProcedureInterfaceItem as VHDLModel_GenericProcedureInterfaceItem
from pyVHDLModel.Interface import GenericFunctionInterfaceItem as VHDLModel_GenericFunctionInterfaceItem
from pyVHDLModel.Interface import GenericPackageInterfaceItem as VHDLModel_GenericPackageInterfaceItem
from pyVHDLModel.Interface import PortSignalInterfaceItem as VHDLModel_PortSignalInterfaceItem
from pyVHDLModel.Interface import PortSimpleSignalInterfaceItem as VHDLModel_PortSimpleSignalInterfaceItem
from pyVHDLModel.Interface import PortRecordViewSignalInterfaceItem as VHDLModel_PortRecordViewSignalInterfaceItem
from pyVHDLModel.Interface import PortArrayViewSignalInterfaceItem as VHDLModel_PortArrayViewSignalInterfaceItem
from pyVHDLModel.Interface import ParameterConstantInterfaceItem as VHDLModel_ParameterConstantInterfaceItem
from pyVHDLModel.Interface import ParameterVariableInterfaceItem as VHDLModel_ParameterVariableInterfaceItem
from pyVHDLModel.Interface import ParameterSignalInterfaceItem as VHDLModel_ParameterSignalInterfaceItem
from pyVHDLModel.Interface import ParameterSimpleSignalInterfaceItem as VHDLModel_ParameterSimpleSignalInterfaceItem
from pyVHDLModel.Interface import (
    ParameterRecordViewSignalInterfaceItem as VHDLModel_ParameterRecordViewSignalInterfaceItem,
)
from pyVHDLModel.Interface import (
    ParameterArrayViewSignalInterfaceItem as VHDLModel_ParameterArrayViewSignalInterfaceItem,
)
from pyVHDLModel.Interface import ParameterFileInterfaceItem as VHDLModel_ParameterFileInterfaceItem
from pyVHDLModel.Interface import ModeViewDeclaration as VHDLModel_ModeViewDeclaration
from pyVHDLModel.Interface import SimpleModeViewElement as VHDLModel_SimpleModeViewElement
from pyVHDLModel.Interface import RecordModeViewElement as VHDLModel_RecordModeViewElement
from pyVHDLModel.Interface import ArrayModeViewElement as VHDLModel_ArrayModeViewElement

from pyGHDL.libghdl._types import Iir
from pyGHDL.libghdl.vhdl import nodes
from pyGHDL.dom import DOMMixin
from pyGHDL.dom._Utils import (
    GetNameOfNode,
    GetDesignatorOfNode,
    GetModeOfNode,
    GetDocumentationOfNode,
)
from pyGHDL.dom._Translate import GetSubtypeIndicationFromNode, GetExpressionFromNode, GetName
from pyGHDL.dom._Translate import GetParameterFromChainedNodes, GetInterfaceSubprogramDefaultFromNode
from pyGHDL.dom._Translate import GetModeViewIndicationFromNode
from pyGHDL.dom.Symbol import ModeViewSymbol, SimpleSubtypeSymbol


@export
@InheritDocString(VHDLModel_GenericConstantInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class GenericConstantInterfaceItem(VHDLModel_GenericConstantInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.GenericConstantInterfaceItem`.
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        mode: Mode,
        subtype: Symbol,
        defaultExpression: ExpressionUnion,
        documentation: str = None,
    ) -> None:
        """
        Initializes a constant in a generic clause.

        :param node:              The IIR node this object was translated from.
        :param identifiers:       A list of identifiers.
        :param mode:              The interface item's mode.
        :param subtype:           Reference to the object's subtype.
        :param defaultExpression: The default value, or ``None`` if none was given.
        :param documentation:     Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, mode, subtype, defaultExpression, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, genericNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the generic declaration to a :class:`GenericConstantInterfaceItem`.

        :param genericNode:        The IIR node of the generic declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated generic declaration.
        """
        name = GetNameOfNode(genericNode)
        documentation = GetDocumentationOfNode(genericNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)
        mode = GetModeOfNode(genericNode)
        subtypeIndication = GetSubtypeIndicationFromNode(genericNode, "generic", name)
        default = nodes.Get_Default_Value(genericNode)
        value = GetExpressionFromNode(default) if default else None

        return cls(genericNode, identifiers, mode, subtypeIndication, value, documentation)


@export
@InheritDocString(VHDLModel_GenericTypeInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class GenericTypeInterfaceItem(VHDLModel_GenericTypeInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.GenericTypeInterfaceItem`.
    """

    def __init__(self, node: Iir, identifier: str, documentation: str = None) -> None:
        """
        Initializes a type in a generic clause.

        :param node:          The IIR node this object was translated from.
        :param identifier:    The generic type's identifier.
        :param documentation: Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifier, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, genericNode: Iir) -> Self:
        """
        Translates the IIR node of the generic declaration to a :class:`GenericTypeInterfaceItem`.

        :param genericNode: The IIR node of the generic declaration.
        :returns:           The translated generic declaration.
        """
        name = GetNameOfNode(genericNode)
        documentation = GetDocumentationOfNode(genericNode)

        return cls(genericNode, name, documentation)


@export
@InheritDocString(VHDLModel_GenericPackageInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class GenericPackageInterfaceItem(VHDLModel_GenericPackageInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.GenericPackageInterfaceItem`.
    """

    def __init__(self, node: Iir, name: str, documentation: str = None) -> None:
        """
        Initializes a package in a generic clause.

        :param node:          The IIR node this object was translated from.
        :param name:          The generic package's identifier.
        :param documentation: Optional, the documentation comment associated with this declaration.
        """
        super().__init__(name, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, genericNode: Iir) -> Self:
        """
        Translates the IIR node of the generic declaration to a :class:`GenericPackageInterfaceItem`.

        :param genericNode: The IIR node of the generic declaration.
        :returns:           The translated generic declaration.
        """
        name = GetNameOfNode(genericNode)
        documentation = GetDocumentationOfNode(genericNode)

        return cls(genericNode, name, documentation)


@export
@InheritDocString(VHDLModel_GenericProcedureInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class GenericProcedureInterfaceItem(VHDLModel_GenericProcedureInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.GenericProcedureInterfaceItem`.
    """

    def __init__(
        self,
        node: Iir,
        identifier: str,
        parameterItems: Iterable[ParameterInterfaceItemMixin] = None,
        default: InterfaceSubprogramDefaultSymbols = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a procedure in a generic clause.

        :param node:           The IIR node this object was translated from.
        :param identifier:     The generic procedure's identifier.
        :param parameterItems: Optional, list of all parameters, in declaration order.
        :param default:        Optional, the default subprogram (``is <>`` or ``is name``), or ``None`` if none was given.
        :param documentation:  Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifier, parameterItems, default, documentation=documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, genericNode: Iir) -> Self:
        """
        Translates the IIR node of the generic declaration to a :class:`GenericProcedureInterfaceItem`.

        :param genericNode: The IIR node of the generic declaration.
        :returns:           The translated generic declaration.
        """
        name = GetNameOfNode(genericNode)
        documentation = GetDocumentationOfNode(genericNode)
        parameters = GetParameterFromChainedNodes(nodes.Get_Interface_Declaration_Chain(genericNode))
        default = GetInterfaceSubprogramDefaultFromNode(genericNode)

        return cls(genericNode, name, parameters, default, documentation)


@export
@InheritDocString(VHDLModel_GenericFunctionInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class GenericFunctionInterfaceItem(VHDLModel_GenericFunctionInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.GenericFunctionInterfaceItem`.
    """

    def __init__(
        self,
        node: Iir,
        identifier: str,
        returnType: Symbol,
        parameterItems: Iterable[ParameterInterfaceItemMixin] = None,
        default: InterfaceSubprogramDefaultSymbols = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a function in a generic clause.

        :param node:           The IIR node this object was translated from.
        :param identifier:     The generic function's identifier.
        :param returnType:     Reference to the subtype of the function's return value.
        :param parameterItems: Optional, list of all parameters, in declaration order.
        :param default:        Optional, the default subprogram (``is <>`` or ``is name``), or ``None`` if none was given.
        :param documentation:  Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifier, returnType, parameterItems, default, documentation=documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, genericNode: Iir) -> Self:
        """
        Translates the IIR node of the generic declaration to a :class:`GenericFunctionInterfaceItem`.

        :param genericNode: The IIR node of the generic declaration.
        :returns:           The translated generic declaration.
        """
        name = GetDesignatorOfNode(genericNode)
        documentation = GetDocumentationOfNode(genericNode)

        returnType = nodes.Get_Return_Type_Mark(genericNode)
        returnTypeName = GetName(returnType)
        returnTypeSymbol = SimpleSubtypeSymbol(returnType, returnTypeName)
        parameters = GetParameterFromChainedNodes(nodes.Get_Interface_Declaration_Chain(genericNode))
        default = GetInterfaceSubprogramDefaultFromNode(genericNode)

        return cls(genericNode, name, returnTypeSymbol, parameters, default, documentation)


@export
@InheritDocString(VHDLModel_PortSimpleSignalInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class PortSimpleSignalInterfaceItem(VHDLModel_PortSimpleSignalInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.PortSimpleSignalInterfaceItem`.
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        mode: Mode,
        subtype: Symbol,
        defaultExpression: ExpressionUnion = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a port declared with a simple mode.

        :param node:              The IIR node this object was translated from.
        :param identifiers:       A list of identifiers.
        :param mode:              The interface item's mode.
        :param subtype:           Reference to the object's subtype.
        :param defaultExpression: Optional, the default value, or ``None`` if none was given.
        :param documentation:     Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, mode, subtype, defaultExpression, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, portNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the port declaration to a :class:`PortSimpleSignalInterfaceItem`.

        :param portNode:           The IIR node of the port declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated port declaration.
        """
        name = GetNameOfNode(portNode)
        documentation = GetDocumentationOfNode(portNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)
        mode = GetModeOfNode(portNode)
        subtypeIndication = GetSubtypeIndicationFromNode(portNode, "port", name)

        defaultValue = nodes.Get_Default_Value(portNode)
        value = GetExpressionFromNode(defaultValue) if defaultValue != nodes.Null_Iir else None

        return cls(portNode, identifiers, mode, subtypeIndication, value, documentation)


@export
class PortRecordViewSignalInterfaceItem(VHDLModel_PortRecordViewSignalInterfaceItem, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          port (
            p1 : view MyView;
            p2 : view MyView of RecordType
          );
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        modeViewIndication: ModeViewSymbol,
        subtypeIndication: Nullable[Symbol] = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a port declared with a record mode view indication (VHDL-2019).

        :param node:               The IIR node this object was translated from.
        :param identifiers:        A list of identifiers.
        :param modeViewIndication: Reference to the mode view applied to this port.
        :param subtypeIndication:  Optional, the subtype indication after :vhdlkw:`of`, or ``None`` if absent.
        :param documentation:      Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, modeViewIndication, subtypeIndication, documentation=documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, portNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the port declaration to a :class:`PortRecordViewSignalInterfaceItem`.

        :param portNode:          The IIR node of the port declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated port declaration.
        """
        name = GetNameOfNode(portNode)
        documentation = GetDocumentationOfNode(portNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)

        modeViewIndication, subtypeIndication = GetModeViewIndicationFromNode(portNode, "port", name)

        return cls(portNode, identifiers, modeViewIndication, subtypeIndication, documentation)


@export
class PortArrayViewSignalInterfaceItem(VHDLModel_PortArrayViewSignalInterfaceItem, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          port (p3 : view (MyView) of RecordVector);
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        modeViewIndication: ModeViewSymbol,
        subtypeIndication: Symbol,
        documentation: str = None,
    ) -> None:
        """
        Initializes a port declared with an array mode view indication (VHDL-2019).

        :param node:               The IIR node this object was translated from.
        :param identifiers:        A list of identifiers.
        :param modeViewIndication: Reference to the mode view applied to this port.
        :param subtypeIndication:  The subtype indication after :vhdlkw:`of`.
        :param documentation:      Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, modeViewIndication, subtypeIndication, documentation=documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, portNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the port declaration to a :class:`PortArrayViewSignalInterfaceItem`.

        :param portNode:          The IIR node of the port declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated port declaration.
        """
        name = GetNameOfNode(portNode)
        documentation = GetDocumentationOfNode(portNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)

        modeViewIndication, subtypeIndication = GetModeViewIndicationFromNode(portNode, "port", name)

        return cls(portNode, identifiers, modeViewIndication, subtypeIndication, documentation)


@export
@InheritDocString(VHDLModel_ParameterConstantInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class ParameterConstantInterfaceItem(VHDLModel_ParameterConstantInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.ParameterConstantInterfaceItem`.
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        mode: Mode,
        subtype: Symbol,
        defaultExpression: ExpressionUnion = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a constant parameter of a subprogram.

        :param node:              The IIR node this object was translated from.
        :param identifiers:       A list of identifiers.
        :param mode:              The interface item's mode.
        :param subtype:           Reference to the object's subtype.
        :param defaultExpression: Optional, the default value, or ``None`` if none was given.
        :param documentation:     Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, mode, subtype, defaultExpression, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, parameterNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the parameter declaration to a :class:`ParameterConstantInterfaceItem`.

        :param parameterNode:      The IIR node of the parameter declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated parameter declaration.
        """
        name = GetNameOfNode(parameterNode)
        documentation = GetDocumentationOfNode(parameterNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)
        mode = GetModeOfNode(parameterNode)
        subtypeIndication = GetSubtypeIndicationFromNode(parameterNode, "parameter", name)

        defaultValue = nodes.Get_Default_Value(parameterNode)
        value = GetExpressionFromNode(defaultValue) if defaultValue != nodes.Null_Iir else None

        return cls(parameterNode, identifiers, mode, subtypeIndication, value, documentation)


@export
@InheritDocString(VHDLModel_ParameterVariableInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class ParameterVariableInterfaceItem(VHDLModel_ParameterVariableInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.ParameterVariableInterfaceItem`.
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        mode: Mode,
        subtype: Symbol,
        defaultExpression: ExpressionUnion = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a variable parameter of a subprogram.

        :param node:              The IIR node this object was translated from.
        :param identifiers:       A list of identifiers.
        :param mode:              The interface item's mode.
        :param subtype:           Reference to the object's subtype.
        :param defaultExpression: Optional, the default value, or ``None`` if none was given.
        :param documentation:     Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, mode, subtype, defaultExpression, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, parameterNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the parameter declaration to a :class:`ParameterVariableInterfaceItem`.

        :param parameterNode:      The IIR node of the parameter declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated parameter declaration.
        """
        name = GetNameOfNode(parameterNode)
        documentation = GetDocumentationOfNode(parameterNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)
        mode = GetModeOfNode(parameterNode)
        subtypeIndication = GetSubtypeIndicationFromNode(parameterNode, "parameter", name)

        defaultValue = nodes.Get_Default_Value(parameterNode)
        value = GetExpressionFromNode(defaultValue) if defaultValue != nodes.Null_Iir else None

        return cls(parameterNode, identifiers, mode, subtypeIndication, value, documentation)


@export
@InheritDocString(VHDLModel_ParameterSimpleSignalInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class ParameterSimpleSignalInterfaceItem(VHDLModel_ParameterSimpleSignalInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.ParameterSimpleSignalInterfaceItem`.
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        mode: Mode,
        subtype: Symbol,
        defaultExpression: ExpressionUnion = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a signal parameter declared with a simple mode.

        :param node:              The IIR node this object was translated from.
        :param identifiers:       A list of identifiers.
        :param mode:              The interface item's mode.
        :param subtype:           Reference to the object's subtype.
        :param defaultExpression: Optional, the default value, or ``None`` if none was given.
        :param documentation:     Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, mode, subtype, defaultExpression, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, parameterNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the parameter declaration to a :class:`ParameterSimpleSignalInterfaceItem`.

        :param parameterNode:      The IIR node of the parameter declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated parameter declaration.
        """
        name = GetNameOfNode(parameterNode)
        documentation = GetDocumentationOfNode(parameterNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)
        mode = GetModeOfNode(parameterNode)
        subtypeIndication = GetSubtypeIndicationFromNode(parameterNode, "parameter", name)

        defaultValue = nodes.Get_Default_Value(parameterNode)
        value = GetExpressionFromNode(defaultValue) if defaultValue != nodes.Null_Iir else None

        return cls(parameterNode, identifiers, mode, subtypeIndication, value, documentation)


@export
class ParameterRecordViewSignalInterfaceItem(VHDLModel_ParameterRecordViewSignalInterfaceItem, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          procedure proc(signal s : view MyView; signal t : view MyView of RecordType);
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        modeViewIndication: ModeViewSymbol,
        subtypeIndication: Nullable[Symbol] = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a signal parameter declared with a record mode view indication (VHDL-2019).

        :param node:               The IIR node this object was translated from.
        :param identifiers:        A list of identifiers.
        :param modeViewIndication: Reference to the mode view applied to this parameter.
        :param subtypeIndication:  Optional, the subtype indication after :vhdlkw:`of`, or ``None`` if absent.
        :param documentation:      Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, modeViewIndication, subtypeIndication, documentation=documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, parameterNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the parameter declaration to a :class:`ParameterRecordViewSignalInterfaceItem`.

        :param parameterNode:     The IIR node of the parameter declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated parameter declaration.
        """
        name = GetNameOfNode(parameterNode)
        documentation = GetDocumentationOfNode(parameterNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)

        modeViewIndication, subtypeIndication = GetModeViewIndicationFromNode(parameterNode, "parameter", name)

        return cls(parameterNode, identifiers, modeViewIndication, subtypeIndication, documentation)


@export
class ParameterArrayViewSignalInterfaceItem(VHDLModel_ParameterArrayViewSignalInterfaceItem, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          procedure proc(signal t : view (MyView) of RecordVector);
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        modeViewIndication: ModeViewSymbol,
        subtypeIndication: Symbol,
        documentation: str = None,
    ) -> None:
        """
        Initializes a signal parameter declared with an array mode view indication (VHDL-2019).

        :param node:               The IIR node this object was translated from.
        :param identifiers:        A list of identifiers.
        :param modeViewIndication: Reference to the mode view applied to this parameter.
        :param subtypeIndication:  The subtype indication after :vhdlkw:`of`.
        :param documentation:      Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, modeViewIndication, subtypeIndication, documentation=documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, parameterNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the parameter declaration to a :class:`ParameterArrayViewSignalInterfaceItem`.

        :param parameterNode:     The IIR node of the parameter declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated parameter declaration.
        """
        name = GetNameOfNode(parameterNode)
        documentation = GetDocumentationOfNode(parameterNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)

        modeViewIndication, subtypeIndication = GetModeViewIndicationFromNode(parameterNode, "parameter", name)

        return cls(parameterNode, identifiers, modeViewIndication, subtypeIndication, documentation)


@export
@InheritDocString(VHDLModel_ParameterFileInterfaceItem, strategy=DocStringMergeStrategy.BaseLast)
class ParameterFileInterfaceItem(VHDLModel_ParameterFileInterfaceItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Interface.ParameterFileInterfaceItem`.
    """

    def __init__(self, node: Iir, identifiers: List[str], subtype: Symbol, documentation: str = None) -> None:
        """
        Initializes a file parameter of a subprogram.

        :param node:          The IIR node this object was translated from.
        :param identifiers:   A list of identifiers.
        :param subtype:       Reference to the object's subtype.
        :param documentation: Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, subtype, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, parameterNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the parameter declaration to a :class:`ParameterFileInterfaceItem`.

        :param parameterNode:      The IIR node of the parameter declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated parameter declaration.
        """
        name = GetNameOfNode(parameterNode)
        documentation = GetDocumentationOfNode(parameterNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)
        subtypeIndication = GetSubtypeIndicationFromNode(parameterNode, "parameter", name)

        return cls(parameterNode, identifiers, subtypeIndication, documentation)


@export
class SimpleModeViewElement(VHDLModel_SimpleModeViewElement, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          view MyView of RecordType is
            a, b : out;
          end view;
    """

    def __init__(self, node: Iir, identifiers: List[str], mode: Mode, documentation: str = None) -> None:
        """
        Initializes a simple mode view element.

        :param node:          The IIR node this object was translated from.
        :param identifiers:   A list of identifiers.
        :param mode:          The element's mode.
        :param documentation: Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, mode, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, elementNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the element declaration to a :class:`SimpleModeViewElement`.

        :param elementNode:        The IIR node of the element declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated element declaration.
        """
        name = GetNameOfNode(elementNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)
        mode = GetModeOfNode(elementNode)
        documentation = GetDocumentationOfNode(elementNode)

        return cls(elementNode, identifiers, mode, documentation)


@export
class RecordModeViewElement(VHDLModel_RecordModeViewElement, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          view OuterView of OuterRecord is
            b : view InnerView;
          end view;
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        modeViewName: ModeViewSymbol,
        documentation: str = None,
    ) -> None:
        """
        Initializes a mode view element with an element record mode view indication.

        :param node:          The IIR node this object was translated from.
        :param identifiers:   A list of identifiers.
        :param modeViewName:  Reference to the mode view applied to this element.
        :param documentation: Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, modeViewName, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, elementNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the element declaration to a :class:`RecordModeViewElement`.

        :param elementNode:        The IIR node of the element declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated element declaration.
        """
        name = GetNameOfNode(elementNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)

        modeViewNameNode = nodes.Get_Mode_View_Name(elementNode)
        modeViewName = ModeViewSymbol(modeViewNameNode, GetName(modeViewNameNode))
        documentation = GetDocumentationOfNode(elementNode)

        return cls(elementNode, identifiers, modeViewName, documentation)


@export
class ArrayModeViewElement(VHDLModel_ArrayModeViewElement, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          view OuterView of OuterRecord is
            c : view (InnerView);
          end view;
    """

    def __init__(
        self,
        node: Iir,
        identifiers: List[str],
        modeViewName: ModeViewSymbol,
        documentation: str = None,
    ) -> None:
        """
        Initializes a mode view element with an element array mode view indication.

        :param node:          The IIR node this object was translated from.
        :param identifiers:   A list of identifiers.
        :param modeViewName:  Reference to the mode view applied to this element.
        :param documentation: Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifiers, modeViewName, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, elementNode: Iir, furtherIdentifiers: Iterable[str] = None) -> Self:
        """
        Translates the IIR node of the element declaration to a :class:`ArrayModeViewElement`.

        :param elementNode:        The IIR node of the element declaration.
        :param furtherIdentifiers: Optional, the remaining identifiers, when one declaration names several.
        :returns:                  The translated element declaration.
        """
        name = GetNameOfNode(elementNode)
        identifiers = [name]
        if furtherIdentifiers is not None:
            identifiers.extend(furtherIdentifiers)

        modeViewNameNode = nodes.Get_Mode_View_Name(elementNode)
        modeViewName = ModeViewSymbol(modeViewNameNode, GetName(modeViewNameNode))
        documentation = GetDocumentationOfNode(elementNode)

        return cls(elementNode, identifiers, modeViewName, documentation)


@export
class ModeViewDeclaration(VHDLModel_ModeViewDeclaration, DOMMixin):
    """
    .. admonition:: Example

       .. code-block:: VHDL

          view MyView of RecordType is
            a : out;
            b : in;
          end view;
    """

    def __init__(
        self,
        node: Iir,
        identifier: str,
        subtype: Symbol,
        elements: List = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a mode view declaration (VHDL-2019).

        :param node:          The IIR node this object was translated from.
        :param identifier:    The mode view's identifier.
        :param subtype:       Reference to the subtype this mode view applies to.
        :param elements:      Optional, list of all mode view elements, in declaration order.
        :param documentation: Optional, the documentation comment associated with this declaration.
        """
        super().__init__(identifier, subtype, elements, documentation)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, modeViewNode: Iir) -> Self:
        """
        Translates the IIR node of the mode view declaration to a :class:`ModeViewDeclaration`.

        :param modeViewNode: The IIR node of the mode view declaration.
        :returns:            The translated mode view declaration.
        """
        from pyGHDL.dom._Translate import GetModeViewElementsFromChainedNodes

        name = GetNameOfNode(modeViewNode)
        documentation = GetDocumentationOfNode(modeViewNode)
        subtypeIndication = GetSubtypeIndicationFromNode(modeViewNode, "mode view", name)
        elements = GetModeViewElementsFromChainedNodes(nodes.Get_Elements_Definition_Chain(modeViewNode))

        return cls(modeViewNode, name, subtypeIndication, elements, documentation)
