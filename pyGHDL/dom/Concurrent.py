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
# Package module:   DOM: Concurrent statements.
#
# License:
# ============================================================================
#  Copyright (C) 2019-2021 Tristan Gingold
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
This module implements derived concurrent statement classes from :mod:`pyVHDLModel.Concurrent`.
"""

from __future__ import annotations

from typing import Iterable, List, Optional as Nullable, Self

from pyTooling.Decorators import export, InheritDocString, DocStringMergeStrategy

from pyVHDLModel.Base import ExpressionUnion, WaveformElement as VHDLModel_WaveformElement, ModelEntity, Range
from pyVHDLModel.Common import (
    ConditionalWaveform as VHDLModel_ConditionalWaveform,
    SelectedWaveform as VHDLModel_SelectedWaveform,
    OthersSelectedWaveform as VHDLModel_OthersSelectedWaveform,
)
from pyVHDLModel.Symbol import Symbol
from pyVHDLModel.Association import (
    AssociationItem,
    GenericAssociationItem as VHDLModel_GenericAssociationItem,
    PortAssociationItem as VHDLModel_PortAssociationItem,
    ParameterAssociationItem as VHDLModel_ParameterAssociationItem,
)
from pyVHDLModel.Sequential import SequentialStatement
from pyVHDLModel.Concurrent import (
    ComponentInstantiation as VHDLModel_ComponentInstantiation,
    EntityInstantiation as VHDLModel_EntityInstantiation,
    ConfigurationInstantiation as VHDLModel_ConfigurationInstantiation,
    ProcessStatement as VHDLModel_ProcessStatement,
    ConcurrentProcedureCall as VHDLModel_ConcurrentProcedureCall,
    ConcurrentBlockStatement as VHDLModel_ConcurrentBlockStatement,
    IfGenerateBranch as VHDLModel_IfGenerateBranch,
    ElsifGenerateBranch as VHDLModel_ElsifGenerateBranch,
    ElseGenerateBranch as VHDLModel_ElseGenerateBranch,
    IfGenerateStatement as VHDLModel_IfGenerateStatement,
    ConcurrentChoice,
    ConcurrentCase,
    CaseGenerateStatement as VHDLModel_CaseGenerateStatement,
    ForGenerateStatement as VHDLModel_ForGenerateStatement,
    ConcurrentSimpleSignalAssignment as VHDLModel_ConcurrentSimpleSignalAssignment,
    ConcurrentConditionalSignalAssignment as VHDLModel_ConcurrentConditionalSignalAssignment,
    ConcurrentSelectedSignalAssignment as VHDLModel_ConcurrentSelectedSignalAssignment,
    ConcurrentAssertStatement as VHDLModel_ConcurrentAssertStatement,
    ConcurrentStatement,
    GenerateCase as VHDLModel_GenerateCase,
    OthersGenerateCase as VHDLModel_OthersGenerateCase,
    IndexedGenerateChoice as VHDLModel_IndexedGenerateChoice,
    RangedGenerateChoice as VHDLModel_RangedGenerateChoice,
)

from pyGHDL.libghdl import Iir, utils
from pyGHDL.libghdl.vhdl import nodes
from pyGHDL.dom import DOMMixin, DOMException, Position
from pyGHDL.dom._Utils import GetLabelOfNode, GetDocumentationOfNode
from pyGHDL.dom.Name import AllName
from pyGHDL.dom.Symbol import (
    ArchitectureSymbol,
    EntityInstantiationSymbol,
    ComponentInstantiationSymbol,
    ConfigurationInstantiationSymbol,
    SignalSymbol,
)


@export
@InheritDocString(VHDLModel_GenericAssociationItem, strategy=DocStringMergeStrategy.BaseLast)
class GenericAssociationItem(VHDLModel_GenericAssociationItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Association.GenericAssociationItem`.
    """

    def __init__(self, associationNode: Iir, formal: Symbol, actual: ExpressionUnion) -> None:
        """
        Initializes a generic association item.

        :param associationNode: The IIR node of the association element.
        :param formal:          Reference to the formal part, or ``None`` for a positional association.
        :param actual:          The actual part of this association.
        """
        super().__init__(formal, actual)
        DOMMixin.__init__(self, associationNode)


@export
@InheritDocString(VHDLModel_PortAssociationItem, strategy=DocStringMergeStrategy.BaseLast)
class PortAssociationItem(VHDLModel_PortAssociationItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Association.PortAssociationItem`.
    """

    def __init__(self, associationNode: Iir, formal: Symbol, actual: ExpressionUnion) -> None:
        """
        Initializes a port association item.

        :param associationNode: The IIR node of the association element.
        :param formal:          Reference to the formal part, or ``None`` for a positional association.
        :param actual:          The actual part of this association.
        """
        super().__init__(formal, actual)
        DOMMixin.__init__(self, associationNode)


@export
@InheritDocString(VHDLModel_ParameterAssociationItem, strategy=DocStringMergeStrategy.BaseLast)
class ParameterAssociationItem(VHDLModel_ParameterAssociationItem, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Association.ParameterAssociationItem`.
    """

    def __init__(self, associationNode: Iir, formal: Symbol, actual: ExpressionUnion) -> None:
        """
        Initializes a parameter association item.

        :param associationNode: The IIR node of the association element.
        :param formal:          Reference to the formal part, or ``None`` for a positional association.
        :param actual:          The actual part of this association.
        """
        super().__init__(formal, actual)
        DOMMixin.__init__(self, associationNode)


@export
@InheritDocString(VHDLModel_ComponentInstantiation, strategy=DocStringMergeStrategy.BaseLast)
class ComponentInstantiation(VHDLModel_ComponentInstantiation, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ComponentInstantiation`.
    """

    def __init__(
        self,
        instantiationNode: Iir,
        label: str,
        componentSymbol: ComponentInstantiationSymbol,
        genericAssociationItems: Iterable[AssociationItem] = None,
        portAssociationItems: Iterable[AssociationItem] = None,
    ) -> None:
        """
        Initializes a component instantiation.

        :param instantiationNode:       The IIR node of the instantiation statement.
        :param label:                   The label of the component instantiation statement.
        :param componentSymbol:         Reference to the instantiated component.
        :param genericAssociationItems: Optional, list of all generic associations in the generic map aspect.
        :param portAssociationItems:    Optional, list of all port associations in the port map aspect.
        """
        super().__init__(label, componentSymbol, genericAssociationItems, portAssociationItems)
        DOMMixin.__init__(self, instantiationNode)

    @classmethod
    def parse(cls, instantiationNode: Iir, instantiatedUnit: Iir, label: str) -> Self:
        """
        Translates the IIR node of the instantiation statement to a :class:`ComponentInstantiation`.

        :param instantiationNode: The IIR node of the instantiation statement.
        :param instantiatedUnit:  The IIR node of the instantiated unit.
        :param label:             The statement's label, or ``None`` if it has none.
        :returns:                 The translated instantiation statement.
        """
        from pyGHDL.dom._Translate import GetName, GetGenericMapAspect, GetPortMapAspect

        componentSymbol = ComponentInstantiationSymbol(instantiatedUnit, GetName(instantiatedUnit))
        genericAssociationItems = GetGenericMapAspect(nodes.Get_Generic_Map_Aspect_Chain(instantiationNode))
        portAssociationItems = GetPortMapAspect(nodes.Get_Port_Map_Aspect_Chain(instantiationNode))

        return cls(instantiationNode, label, componentSymbol, genericAssociationItems, portAssociationItems)


@export
@InheritDocString(VHDLModel_EntityInstantiation, strategy=DocStringMergeStrategy.BaseLast)
class EntityInstantiation(VHDLModel_EntityInstantiation, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.EntityInstantiation`.
    """

    def __init__(
        self,
        instantiationNode: Iir,
        label: str,
        entitySymbol: EntityInstantiationSymbol,
        architectureSymbol: ArchitectureSymbol = None,  # TODO: merge both symbols ?
        genericAssociationItems: Iterable[AssociationItem] = None,
        portAssociationItems: Iterable[AssociationItem] = None,
    ) -> None:
        """
        Initializes a direct entity instantiation.

        :param instantiationNode:       The IIR node of the instantiation statement.
        :param label:                   The label of the entity instantiation statement.
        :param entitySymbol:            Reference to the directly instantiated entity.
        :param architectureSymbol:      Optional, reference to the selected architecture, if one was given.
        :param genericAssociationItems: Optional, list of all generic associations in the generic map aspect.
        :param portAssociationItems:    Optional, list of all port associations in the port map aspect.
        """
        super().__init__(label, entitySymbol, architectureSymbol, genericAssociationItems, portAssociationItems)
        DOMMixin.__init__(self, instantiationNode)

    @classmethod
    def parse(cls, instantiationNode: Iir, instantiatedUnit: Iir, label: str) -> Self:
        """
        Translates the IIR node of the instantiation statement to an :class:`EntityInstantiation`.

        :param instantiationNode: The IIR node of the instantiation statement.
        :param instantiatedUnit:  The IIR node of the instantiated unit.
        :param label:             The statement's label, or ``None`` if it has none.
        :returns:                 The translated instantiation statement.
        """
        from pyGHDL.dom._Translate import GetName, GetGenericMapAspect, GetPortMapAspect

        entityName = nodes.Get_Entity_Name(instantiatedUnit)
        entitySymbol = EntityInstantiationSymbol(entityName, GetName(entityName))

        architectureSymbol = None
        architectureId = nodes.Get_Architecture(instantiatedUnit)
        if architectureId != nodes.Null_Iir:
            architectureSymbol = ArchitectureSymbol(architectureId, GetName(architectureId))

        genericAssociationItems = GetGenericMapAspect(nodes.Get_Generic_Map_Aspect_Chain(instantiationNode))
        portAssociationItems = GetPortMapAspect(nodes.Get_Port_Map_Aspect_Chain(instantiationNode))

        return cls(
            instantiationNode, label, entitySymbol, architectureSymbol, genericAssociationItems, portAssociationItems
        )


@export
@InheritDocString(VHDLModel_ConfigurationInstantiation, strategy=DocStringMergeStrategy.BaseLast)
class ConfigurationInstantiation(VHDLModel_ConfigurationInstantiation, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ConfigurationInstantiation`.
    """

    def __init__(
        self,
        instantiationNode: Iir,
        label: str,
        configurationSymbol: ConfigurationInstantiationSymbol,
        genericAssociationItems: Iterable[AssociationItem] = None,
        portAssociationItems: Iterable[AssociationItem] = None,
    ) -> None:
        """
        Initializes a configuration instantiation.

        :param instantiationNode:       The IIR node of the instantiation statement.
        :param label:                   The label of the configuration instantiation statement.
        :param configurationSymbol:     Reference to the instantiated configuration.
        :param genericAssociationItems: Optional, list of all generic associations in the generic map aspect.
        :param portAssociationItems:    Optional, list of all port associations in the port map aspect.
        """
        super().__init__(label, configurationSymbol, genericAssociationItems, portAssociationItems)
        DOMMixin.__init__(self, instantiationNode)

    @classmethod
    def parse(cls, instantiationNode: Iir, instantiatedUnit: Iir, label: str) -> Self:
        """
        Translates the IIR node of the instantiation statement to a :class:`ConfigurationInstantiation`.

        :param instantiationNode: The IIR node of the instantiation statement.
        :param instantiatedUnit:  The IIR node of the instantiated unit.
        :param label:             The statement's label, or ``None`` if it has none.
        :returns:                 The translated instantiation statement.
        """
        from pyGHDL.dom._Translate import GetName, GetGenericMapAspect, GetPortMapAspect

        configurationName = nodes.Get_Configuration_Name(instantiatedUnit)
        configurationSymbol = ConfigurationInstantiationSymbol(configurationName, GetName(configurationName))

        genericAssociationItems = GetGenericMapAspect(nodes.Get_Generic_Map_Aspect_Chain(instantiationNode))
        portAssociationItems = GetPortMapAspect(nodes.Get_Port_Map_Aspect_Chain(instantiationNode))

        return cls(instantiationNode, label, configurationSymbol, genericAssociationItems, portAssociationItems)


@export
@InheritDocString(VHDLModel_ConcurrentBlockStatement, strategy=DocStringMergeStrategy.BaseLast)
class ConcurrentBlockStatement(VHDLModel_ConcurrentBlockStatement, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ConcurrentBlockStatement`.
    """

    def __init__(
        self,
        blockNode: Iir,
        label: str,
        genericItems: Iterable = None,
        genericAssociationItems: Iterable = None,
        portItems: Iterable = None,
        portAssociationItems: Iterable = None,
        declaredItems: Iterable = None,
        statements: Iterable[ConcurrentStatement] = None,
        guardCondition: ExpressionUnion = None,
        documentation: str = None,
    ) -> None:
        """
        Initializes a block statement.

        :param blockNode:               The IIR node of the :vhdlkw:`block` statement.
        :param label:                   The label of the :vhdlkw:`block` statement.
        :param genericItems:            Optional, list of all generics, in declaration order.
        :param genericAssociationItems: Optional, list of all generic associations in the generic map aspect.
        :param portItems:               Optional, list of all ports, in declaration order.
        :param portAssociationItems:    Optional, list of all port associations in the port map aspect.
        :param declaredItems:           Optional, list of all declared items in this concurrent declaration region.
        :param statements:              Optional, list of all concurrent statements in this construct.
        :param guardCondition:          Optional, the guard condition, or ``None`` if none was given.
        :param documentation:           Optional, the documentation comment associated with this statement.
        """
        super().__init__(
            label,
            genericItems,
            genericAssociationItems,
            portItems,
            portAssociationItems,
            declaredItems,
            statements,
            guardCondition,
            documentation=documentation,
        )
        DOMMixin.__init__(self, blockNode)

    @classmethod
    def parse(cls, blockNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the block statement to a :class:`ConcurrentBlockStatement`.

        :param blockNode: The IIR node of the block statement.
        :param label:     The statement's label, or ``None`` if it has none.
        :returns:         The translated block statement.
        """
        from pyGHDL.dom._Translate import (
            GetDeclaredItemsFromChainedNodes,
            GetConcurrentStatementsFromChainedNodes,
            GetExpressionFromNode,
            GetGenericsFromChainedNodes,
            GetPortsFromChainedNodes,
            GetGenericMapAspect,
            GetPortMapAspect,
        )

        # A block's generic/port clauses and their map aspects live on the block *header*, not on the
        # block node itself. A block without a header has none of them.
        blockHeader = nodes.Get_Block_Header(blockNode)
        if blockHeader != nodes.Null_Iir:
            genericItems = GetGenericsFromChainedNodes(nodes.Get_Generic_Chain(blockHeader))
            genericAssociationItems = GetGenericMapAspect(nodes.Get_Generic_Map_Aspect_Chain(blockHeader))
            portItems = GetPortsFromChainedNodes(nodes.Get_Port_Chain(blockHeader))
            portAssociationItems = GetPortMapAspect(nodes.Get_Port_Map_Aspect_Chain(blockHeader))
        else:
            genericItems = genericAssociationItems = portItems = portAssociationItems = None

        declaredItems = GetDeclaredItemsFromChainedNodes(nodes.Get_Declaration_Chain(blockNode), "block", label)
        statements = GetConcurrentStatementsFromChainedNodes(
            nodes.Get_Concurrent_Statement_Chain(blockNode), "block", label
        )

        # The guard condition is the expression of the implicit signal GUARD's declaration.
        guardCondition = None
        guardDeclaration = nodes.Get_Guard_Decl(blockNode)
        if guardDeclaration != nodes.Null_Iir:
            guardCondition = GetExpressionFromNode(nodes.Get_Guard_Expression(guardDeclaration))

        documentation = GetDocumentationOfNode(blockNode)

        return cls(
            blockNode,
            label,
            genericItems,
            genericAssociationItems,
            portItems,
            portAssociationItems,
            declaredItems,
            statements,
            guardCondition,
            documentation,
        )


@export
@InheritDocString(VHDLModel_ProcessStatement, strategy=DocStringMergeStrategy.BaseLast)
class ProcessStatement(VHDLModel_ProcessStatement, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ProcessStatement`.
    """

    def __init__(
        self,
        processNode: Iir,
        label: str = None,
        declaredItems: Iterable = None,
        statements: Iterable[SequentialStatement] = None,
        sensitivityList: Iterable[Symbol] = None,
        isPostponed: bool = False,
        documentation: str = None,
    ) -> None:
        """
        Initializes a :vhdlkw:`process` statement.

        :param processNode:     The IIR node of the :vhdlkw:`process` statement.
        :param label:           Optional, the label of the :vhdlkw:`process` statement, or ``None`` if it has none.
        :param declaredItems:   Optional, list of all declared items in this sequential declaration region.
        :param statements:      Optional, list of all sequential statements in this construct.
        :param sensitivityList: Optional, list of all signal names in the sensitivity list,
                                or ``None`` if none was given.
        :param isPostponed:     Optional, ``True`` for a :vhdlkw:`postponed` process.
        :param documentation:   Optional, the documentation comment associated with this statement.
        """
        super().__init__(label, declaredItems, statements, sensitivityList, isPostponed, documentation=documentation)
        DOMMixin.__init__(self, processNode)

    @classmethod
    def parse(cls, processNode: Iir, label: str, hasSensitivityList: bool) -> Self:
        """
        Translates the IIR node of the process statement to a :class:`ProcessStatement`.

        :param processNode:        The IIR node of the process statement.
        :param label:              The statement's label, or ``None`` if it has none.
        :param hasSensitivityList: ``True`` if the process was declared with a sensitivity list.
        :returns:                  The translated process statement.
        """
        from pyGHDL.dom._Translate import (
            GetName,
            GetDeclaredItemsFromChainedNodes,
            GetSequentialStatementsFromChainedNodes,
        )

        sensitivityList = None
        if hasSensitivityList:
            sensitivityListNode = nodes.Get_Sensitivity_List(processNode)
            if sensitivityListNode == nodes.Iir_List_All:
                # 'process (all)' has a single 'all' name without prefix in its sensitivity list.
                sensitivityList = [AllName(processNode, None)]
            else:
                sensitivityList = []
                for item in utils.list_iter(sensitivityListNode):
                    sensitivityList.append(GetName(item))

        declaredItems = GetDeclaredItemsFromChainedNodes(nodes.Get_Declaration_Chain(processNode), "process", label)
        statements = GetSequentialStatementsFromChainedNodes(
            nodes.Get_Sequential_Statement_Chain(processNode), "process", label
        )
        isPostponed = nodes.Get_Postponed_Flag(processNode)
        documentation = GetDocumentationOfNode(processNode)

        return cls(processNode, label, declaredItems, statements, sensitivityList, isPostponed, documentation)


@export
@InheritDocString(VHDLModel_IfGenerateBranch, strategy=DocStringMergeStrategy.BaseLast)
class IfGenerateBranch(VHDLModel_IfGenerateBranch, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.IfGenerateBranch`.
    """

    def __init__(
        self,
        branchNode: Iir,
        condition: ExpressionUnion,
        declaredItems: Iterable = None,
        statements: Iterable[ConcurrentStatement] = None,
        alternativeLabel: str = None,
    ) -> None:
        """
        Initializes an :vhdlkw:`if..generate` branch.

        :param branchNode:       The IIR node of the branch this object represents.
        :param condition:        The condition under which this branch's declarations and statements are elaborated.
        :param declaredItems:    Optional, list of all declared items in this concurrent declaration region.
        :param statements:       Optional, list of all concurrent statements in this construct.
        :param alternativeLabel: Optional, the branch's alternative label, if one was given.
        """
        super().__init__(condition, declaredItems, statements, alternativeLabel)
        DOMMixin.__init__(self, branchNode)

    @classmethod
    def parse(cls, generateNode: Iir) -> Self:
        """
        Translates the IIR node of the generate statement to an :class:`IfGenerateBranch`.

        :param generateNode: The IIR node of the generate statement.
        :returns:            The translated generate statement.
        """
        from pyGHDL.dom._Translate import (
            GetDeclaredItemsFromChainedNodes,
            GetConcurrentStatementsFromChainedNodes,
            GetExpressionFromNode,
        )

        condition = GetExpressionFromNode(nodes.Get_Condition(generateNode))
        body = nodes.Get_Generate_Statement_Body(generateNode)
        alternativeLabel = GetLabelOfNode(body)
        declarationChain = nodes.Get_Declaration_Chain(body)
        declaredItems = GetDeclaredItemsFromChainedNodes(declarationChain, "if-generate branch", alternativeLabel)
        statementChain = nodes.Get_Concurrent_Statement_Chain(body)
        statements = GetConcurrentStatementsFromChainedNodes(statementChain, "if-generate branch", alternativeLabel)

        return cls(generateNode, condition, declaredItems, statements, alternativeLabel)


@export
@InheritDocString(VHDLModel_ElsifGenerateBranch, strategy=DocStringMergeStrategy.BaseLast)
class ElsifGenerateBranch(VHDLModel_ElsifGenerateBranch, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ElsifGenerateBranch`.
    """

    def __init__(
        self,
        branchNode: Iir,
        condition: ExpressionUnion,
        declaredItems: Iterable = None,
        statements: Iterable[ConcurrentStatement] = None,
        alternativeLabel: str = None,
    ) -> None:
        """
        Initializes an :vhdlkw:`elsif` branch of an :vhdlkw:`if..generate` statement.

        :param branchNode:       The IIR node of the branch this object represents.
        :param condition:        The condition under which this branch's declarations and statements are elaborated.
        :param declaredItems:    Optional, list of all declared items in this concurrent declaration region.
        :param statements:       Optional, list of all concurrent statements in this construct.
        :param alternativeLabel: Optional, the branch's alternative label, if one was given.
        """
        super().__init__(condition, declaredItems, statements, alternativeLabel)
        DOMMixin.__init__(self, branchNode)

    @classmethod
    def parse(cls, generateNode: Iir, condition: Iir) -> Self:
        """
        Translates the IIR node of the generate statement to an :class:`ElsifGenerateBranch`.

        :param generateNode: The IIR node of the generate statement.
        :param condition:    The condition guarding the branch.
        :returns:            The translated generate statement.
        """
        from pyGHDL.dom._Translate import (
            GetDeclaredItemsFromChainedNodes,
            GetConcurrentStatementsFromChainedNodes,
            GetExpressionFromNode,
        )

        condition = GetExpressionFromNode(condition)
        body = nodes.Get_Generate_Statement_Body(generateNode)
        alternativeLabel = GetLabelOfNode(body)
        declarationChain = nodes.Get_Declaration_Chain(body)
        declaredItems = GetDeclaredItemsFromChainedNodes(declarationChain, "elsif-generate branch", alternativeLabel)
        statementChain = nodes.Get_Concurrent_Statement_Chain(body)
        statements = GetConcurrentStatementsFromChainedNodes(statementChain, "elsif-generate branch", alternativeLabel)

        return cls(generateNode, condition, declaredItems, statements, alternativeLabel)


@export
@InheritDocString(VHDLModel_ElseGenerateBranch, strategy=DocStringMergeStrategy.BaseLast)
class ElseGenerateBranch(VHDLModel_ElseGenerateBranch, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ElseGenerateBranch`.
    """

    def __init__(
        self,
        branchNode: Iir,
        declaredItems: Iterable = None,
        statements: Iterable[ConcurrentStatement] = None,
        alternativeLabel: str = None,
    ) -> None:
        """
        Initializes an else generate branch.

        :param branchNode:       The IIR node of the branch this object represents.
        :param declaredItems:    Optional, list of all declared items in this concurrent declaration region.
        :param statements:       Optional, list of all concurrent statements in this construct.
        :param alternativeLabel: Optional, the branch's alternative label, if one was given.
        """
        super().__init__(declaredItems, statements, alternativeLabel)
        DOMMixin.__init__(self, branchNode)

    @classmethod
    def parse(cls, generateNode: Iir) -> Self:
        """
        Translates the IIR node of the generate statement to an :class:`ElseGenerateBranch`.

        :param generateNode: The IIR node of the generate statement.
        :returns:            The translated generate statement.
        """
        from pyGHDL.dom._Translate import (
            GetDeclaredItemsFromChainedNodes,
            GetConcurrentStatementsFromChainedNodes,
        )

        body = nodes.Get_Generate_Statement_Body(generateNode)
        alternativeLabel = GetLabelOfNode(body)
        declarationChain = nodes.Get_Declaration_Chain(body)
        declaredItems = GetDeclaredItemsFromChainedNodes(declarationChain, "else-generate branch", alternativeLabel)
        statementChain = nodes.Get_Concurrent_Statement_Chain(body)
        statements = GetConcurrentStatementsFromChainedNodes(statementChain, "else-generate branch", alternativeLabel)

        return cls(generateNode, declaredItems, statements, alternativeLabel)


@export
@InheritDocString(VHDLModel_IfGenerateStatement, strategy=DocStringMergeStrategy.BaseLast)
class IfGenerateStatement(VHDLModel_IfGenerateStatement, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.IfGenerateStatement`.
    """

    def __init__(
        self,
        generateNode: Iir,
        label: str,
        ifBranch: IfGenerateBranch,
        elsifBranches: Iterable[ElsifGenerateBranch] = None,
        elseBranch: ElseGenerateBranch = None,
    ) -> None:
        """
        Initializes an :vhdlkw:`if..generate` statement.

        :param generateNode:  The IIR node of the generate statement.
        :param label:         The label of the :vhdlkw:`if..generate` statement.
        :param ifBranch:      The mandatory :vhdlkw:`if` branch.
        :param elsifBranches: Optional, list of all :vhdlkw:`elsif` branches, in the order they were written.
        :param elseBranch:    Optional, the :vhdlkw:`else` branch, or ``None`` if none was given.
        """
        super().__init__(label, ifBranch, elsifBranches, elseBranch)
        DOMMixin.__init__(self, generateNode)

    @classmethod
    def parse(cls, generateNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the generate statement to an :class:`IfGenerateStatement`.

        :param generateNode: The IIR node of the generate statement.
        :param label:        The statement's label, or ``None`` if it has none.
        :returns:            The translated generate statement.
        """
        ifBranch = IfGenerateBranch.parse(generateNode)
        elsifBranches = []
        elseBranch = None
        # WORKAROUND: Python 3.8 syntax
        # elseClause = generateNode
        # while (elseClause := nodes.Get_Generate_Else_Clause(elseClause)) != nodes.Null_Iir:
        elseClause = nodes.Get_Generate_Else_Clause(generateNode)
        while elseClause != nodes.Null_Iir:
            condition = nodes.Get_Condition(elseClause)
            if condition != nodes.Null_Iir:
                elsifBranches.append(ElsifGenerateBranch.parse(elseClause, condition))
            else:
                elseBranch = ElseGenerateBranch.parse(elseClause)
                break

            elseClause = nodes.Get_Generate_Else_Clause(elseClause)

        return cls(generateNode, label, ifBranch, elsifBranches, elseBranch)


@export
@InheritDocString(VHDLModel_IndexedGenerateChoice, strategy=DocStringMergeStrategy.BaseLast)
class IndexedGenerateChoice(VHDLModel_IndexedGenerateChoice, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.IndexedGenerateChoice`.
    """

    def __init__(self, node: Iir, expression: ExpressionUnion) -> None:
        """
        Initializes a case-generate choice given by a single value.

        :param node:       The IIR node this object was translated from.
        :param expression: The expression this choice selects on.
        """
        super().__init__(expression)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_RangedGenerateChoice, strategy=DocStringMergeStrategy.BaseLast)
class RangedGenerateChoice(VHDLModel_RangedGenerateChoice, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.RangedGenerateChoice`.
    """

    def __init__(self, node: Iir, rng: Range) -> None:
        """
        Initializes a case-generate choice given by a range.

        :param node: The IIR node this object was translated from.
        :param rng:  The range this choice selects on.
        """
        super().__init__(rng)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_GenerateCase, strategy=DocStringMergeStrategy.BaseLast)
class GenerateCase(VHDLModel_GenerateCase, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.GenerateCase`.
    """

    def __init__(
        self,
        node: Iir,
        choices: Iterable[ConcurrentChoice],
        declaredItems: Iterable = None,
        statements: Iterable[ConcurrentStatement] = None,
        alternativeLabel: str = None,
    ) -> None:
        """
        Initializes a generate case.

        :param node:             The IIR node this object was translated from.
        :param choices:          List of all choices selecting this alternative.
        :param declaredItems:    Optional, list of all declared items in this concurrent declaration region.
        :param statements:       Optional, list of all concurrent statements in this construct.
        :param alternativeLabel: Optional, the alternative's label.
        """
        super().__init__(choices, declaredItems, statements, alternativeLabel)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, caseNode: Iir, choices: Iterable[ConcurrentChoice]) -> Self:
        """
        Translates the IIR node of the alternative to a :class:`GenerateCase`.

        :param caseNode: The IIR node of the alternative.
        :param choices:  List of all choices selecting this alternative.
        :returns:        The translated alternative.
        """
        from pyGHDL.dom._Translate import (
            GetDeclaredItemsFromChainedNodes,
            GetConcurrentStatementsFromChainedNodes,
        )

        body = nodes.Get_Associated_Block(caseNode)
        alternativeLabel = GetLabelOfNode(body)
        declarationChain = nodes.Get_Declaration_Chain(body)
        declaredItems = GetDeclaredItemsFromChainedNodes(declarationChain, "generate case", alternativeLabel)
        statementChain = nodes.Get_Concurrent_Statement_Chain(body)
        statements = GetConcurrentStatementsFromChainedNodes(statementChain, "generate case", alternativeLabel)

        return cls(caseNode, choices, declaredItems, statements, alternativeLabel)


@export
@InheritDocString(VHDLModel_OthersGenerateCase, strategy=DocStringMergeStrategy.BaseLast)
class OthersGenerateCase(VHDLModel_OthersGenerateCase, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.OthersGenerateCase`.
    """

    def __init__(
        self,
        caseNode: Iir,
        declaredItems: Iterable = None,
        statements: Iterable[ConcurrentStatement] = None,
        alternativeLabel: str = None,
    ) -> None:
        """
        Initializes an :vhdlkw:`others` generate alternative.

        :param caseNode:         The IIR node of the :vhdlkw:`case` statement.
        :param declaredItems:    Optional, list of all declared items in this concurrent declaration region.
        :param statements:       Optional, list of all concurrent statements in this construct.
        :param alternativeLabel: Optional, the alternative's label.
        """
        super().__init__(declaredItems, statements, alternativeLabel)
        DOMMixin.__init__(self, caseNode)

    @classmethod
    def parse(cls, caseNode: Iir) -> Self:
        """
        Translates the IIR node of the alternative to an :class:`OthersGenerateCase`.

        :param caseNode: The IIR node of the alternative.
        :returns:        The translated alternative.
        """
        from pyGHDL.dom._Translate import (
            GetDeclaredItemsFromChainedNodes,
            GetConcurrentStatementsFromChainedNodes,
        )

        body = nodes.Get_Associated_Block(caseNode)
        alternativeLabel = GetLabelOfNode(body)
        declarationChain = nodes.Get_Declaration_Chain(body)
        declaredItems = GetDeclaredItemsFromChainedNodes(declarationChain, "case-generate others", alternativeLabel)
        statementChain = nodes.Get_Concurrent_Statement_Chain(body)
        statements = GetConcurrentStatementsFromChainedNodes(statementChain, "case-generate others", alternativeLabel)

        return cls(caseNode, declaredItems, statements, alternativeLabel)


@export
@InheritDocString(VHDLModel_CaseGenerateStatement, strategy=DocStringMergeStrategy.BaseLast)
class CaseGenerateStatement(VHDLModel_CaseGenerateStatement, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.CaseGenerateStatement`.
    """

    def __init__(
        self,
        generateNode: Iir,
        label: str,
        expression: ExpressionUnion,
        cases: Iterable[ConcurrentCase],
    ) -> None:
        """
        Initializes a :vhdlkw:`case..generate` statement.

        :param generateNode: The IIR node of the generate statement.
        :param label:        The label of the :vhdlkw:`case..generate` statement.
        :param expression:   The expression selecting the alternative.
        :param cases:        List of all alternatives, in the order they were written.
        """
        super().__init__(label, expression, cases)
        DOMMixin.__init__(self, generateNode)

    @classmethod
    def parse(cls, generateNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the generate statement to a :class:`CaseGenerateStatement`.

        :param generateNode: The IIR node of the generate statement.
        :param label:        The statement's label, or ``None`` if it has none.
        :returns:            The translated generate statement.
        """
        from pyGHDL.dom._Utils import GetIirKindOfNode
        from pyGHDL.dom._Translate import (
            GetExpressionFromNode,
            GetRangeFromNode,
            GetName,
        )

        expression = GetExpressionFromNode(nodes.Get_Expression(generateNode))

        cases = []
        choices = None
        alternative = nodes.Get_Case_Statement_Alternative_Chain(generateNode)
        caseNode = alternative

        while alternative != nodes.Null_Iir:
            choiceKind = GetIirKindOfNode(alternative)
            sameAlternative = nodes.Get_Same_Alternative_Flag(alternative)

            if choiceKind is nodes.Iir_Kind.Choice_By_Name or choiceKind is nodes.Iir_Kind.Choice_By_Expression:
                choiceExpression = GetExpressionFromNode(nodes.Get_Choice_Expression(alternative))

                choice = IndexedGenerateChoice(alternative, choiceExpression)
                if sameAlternative:
                    choices.append(choice)
                    alternative = nodes.Get_Chain(alternative)
                    continue
            elif choiceKind is nodes.Iir_Kind.Choice_By_Range:
                choiceRange = nodes.Get_Choice_Range(alternative)
                choiceRangeKind = GetIirKindOfNode(choiceRange)
                if choiceRangeKind == nodes.Iir_Kind.Range_Expression:
                    rng = GetRangeFromNode(choiceRange)
                elif (
                    choiceRangeKind is nodes.Iir_Kind.Attribute_Name
                    or choiceRangeKind is nodes.Iir_Kind.Parenthesis_Name
                ):
                    rng = GetName(choiceRange)
                else:
                    pos = Position.parse(alternative)
                    raise DOMException(
                        f"Unknown choice range kind '{choiceRangeKind.name}' in case...generate statement at line {pos.Line}."
                    )

                choice = RangedGenerateChoice(alternative, rng)
                if sameAlternative:
                    choices.append(choice)
                    alternative = nodes.Get_Chain(alternative)
                    continue
            elif choiceKind is nodes.Iir_Kind.Choice_By_Others:
                if choices is not None:
                    cases.append(GenerateCase.parse(caseNode, choices))
                    choices = None
                cases.append(OthersGenerateCase.parse(alternative))
                alternative = nodes.Get_Chain(alternative)
                caseNode = alternative
                continue
            else:
                pos = Position.parse(alternative)
                raise DOMException(
                    f"Unknown choice kind '{choiceKind.name}' in case...generate statement at line {pos.Line}."
                )

            if choices is not None:
                cases.append(GenerateCase.parse(caseNode, choices))

            caseNode = alternative
            choices = [choice]

            alternative = nodes.Get_Chain(alternative)

        if choices is not None:
            cases.append(GenerateCase.parse(caseNode, choices))

        return cls(generateNode, label, expression, cases)


@export
@InheritDocString(VHDLModel_ForGenerateStatement, strategy=DocStringMergeStrategy.BaseLast)
class ForGenerateStatement(VHDLModel_ForGenerateStatement, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ForGenerateStatement`.
    """

    def __init__(
        self,
        generateNode: Iir,
        label: str,
        loopIndex: str,
        rng: Range,
        declaredItems: Iterable = None,
        statements: Iterable[ConcurrentStatement] = None,
        parent: Nullable[ModelEntity] = None,
    ) -> None:
        """
        Initializes a :vhdlkw:`for..generate` statement.

        :param generateNode:  The IIR node of the generate statement.
        :param label:         The label of the :vhdlkw:`for..generate` statement.
        :param loopIndex:     The name of the generate loop's index.
        :param rng:           The range the generate loop iterates over.
        :param declaredItems: Optional, list of all declared items in this concurrent declaration region.
        :param statements:    Optional, list of all concurrent statements in this construct.
        :param parent:        Optional, the parent model entity of this entity.
        """
        super().__init__(label, loopIndex, rng, declaredItems, statements, parent=parent)
        DOMMixin.__init__(self, generateNode)

    @classmethod
    def parse(cls, generateNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the generate statement to a :class:`ForGenerateStatement`.

        :param generateNode: The IIR node of the generate statement.
        :param label:        The statement's label, or ``None`` if it has none.
        :returns:            The translated generate statement.
        """
        from pyGHDL.dom._Utils import GetNameOfNode
        from pyGHDL.dom._Translate import (
            GetDeclaredItemsFromChainedNodes,
            GetConcurrentStatementsFromChainedNodes,
            GetDiscreteRangeFromNode,
        )

        spec = nodes.Get_Parameter_Specification(generateNode)
        loopIndex = GetNameOfNode(spec)
        rng = GetDiscreteRangeFromNode(nodes.Get_Discrete_Range(spec), "for...generate statement")
        body = nodes.Get_Generate_Statement_Body(generateNode)
        declarationChain = nodes.Get_Declaration_Chain(body)
        declaredItems = GetDeclaredItemsFromChainedNodes(declarationChain, "for-generate", label)
        statementChain = nodes.Get_Concurrent_Statement_Chain(body)
        statements = GetConcurrentStatementsFromChainedNodes(statementChain, "for-generate", label)

        return cls(generateNode, label, loopIndex, rng, declaredItems, statements)


@export
@InheritDocString(VHDLModel_WaveformElement, strategy=DocStringMergeStrategy.BaseLast)
class WaveformElement(VHDLModel_WaveformElement, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Base.WaveformElement`.
    """

    def __init__(self, waveNode: Iir, expression: ExpressionUnion, after: ExpressionUnion) -> None:
        """
        Initializes a waveform element.

        :param waveNode:   The IIR node of the waveform element.
        :param expression: The value this waveform element assigns.
        :param after:      The delay after which the value is assigned, or ``None`` if none was given.
        """
        super().__init__(expression, after)
        DOMMixin.__init__(self, waveNode)

    @classmethod
    def parse(cls, waveNode: Iir):
        """
        Translates the IIR node of the waveform element to a :class:`WaveformElement`.

        :param waveNode: The IIR node of the waveform element.
        :returns:        The translated waveform element.
        """
        from pyGHDL.dom._Translate import GetExpressionFromNode

        value = GetExpressionFromNode(nodes.Get_We_Value(waveNode))

        timeNode = nodes.Get_Time(waveNode)
        if timeNode is nodes.Null_Iir:
            time = None
        else:
            time = GetExpressionFromNode(timeNode)

        return cls(waveNode, value, time)


def GetWaveformElementsFromChainedNodes(nodeChain: Iir) -> List[WaveformElement]:
    """
    Translates a chain of ``Waveform_Element`` nodes into a list of :class:`WaveformElement`.

    The chain is used at multiple call sites: simple, conditional and selected signal assignments,
    both concurrent and sequential.

    :param nodeChain: The IIR node starting the chain of waveform elements.
    :returns:         List of the translated waveform elements, in source order.
    """
    return [WaveformElement.parse(wave) for wave in utils.chain_iter(nodeChain)]


def GetConditionalWaveformsFromChainedNodes(nodeChain: Iir) -> Iterable[ConditionalWaveform]:
    """
    Translates a chain of ``Conditional_Waveform`` nodes into a sequence of :class:`ConditionalWaveform`.

    The chain is shared by concurrent and sequential conditional signal assignments.

    :param nodeChain: The IIR node starting the chain of conditional waveforms.
    :returns:         The translated conditional waveforms, in source order.
    """
    return [ConditionalWaveform.parse(node) for node in utils.chain_iter(nodeChain)]


def GetSelectedWaveformsFromChainedNodes(nodeChain: Iir) -> Iterable:
    """
    Translates a chain of choices (shared by concurrent and sequential selected signal assignments)
    into a sequence of :class:`SelectedWaveform`/:class:`OthersSelectedWaveform`.

    Mirrors the grouping algorithm already used for case-generate alternatives
    (``Get_Same_Alternative_Flag`` groups e.g. ``when 0 | 1 =>`` into one alternative): the *first*
    choice in a group owns the real content (``Get_Associated_Chain``, ``Same_Alternative_Flag=False``);
    later choices in the same group (``Same_Alternative_Flag=True``) have a null associated chain and
    are just additional choice values for that same, already-established alternative.

    :param nodeChain:     The IIR node starting the chain of choices.
    :returns:             The translated selected waveforms, in source order.
    :raises DOMException: If a choice's kind is not handled.
    """
    from pyGHDL.dom._Utils import GetIirKindOfNode
    from pyGHDL.dom._Translate import GetExpressionFromNode, GetRangeFromNode
    from pyGHDL.dom.Sequential import IndexedChoice, RangedChoice

    alternatives = []
    choices = None
    ownerNode = None
    choice = nodeChain
    while choice != nodes.Null_Iir:
        kind = GetIirKindOfNode(choice)
        sameAlternative = nodes.Get_Same_Alternative_Flag(choice)

        if kind == nodes.Iir_Kind.Choice_By_Expression:
            choiceValue = IndexedChoice(choice, GetExpressionFromNode(nodes.Get_Choice_Expression(choice)))
            if sameAlternative:
                choices.append(choiceValue)
                choice = nodes.Get_Chain(choice)
                continue
        elif kind == nodes.Iir_Kind.Choice_By_Range:
            choiceValue = RangedChoice(choice, GetRangeFromNode(nodes.Get_Choice_Range(choice)))
            if sameAlternative:
                choices.append(choiceValue)
                choice = nodes.Get_Chain(choice)
                continue
        elif kind == nodes.Iir_Kind.Choice_By_Others:
            if choices is not None:
                waveform = GetWaveformElementsFromChainedNodes(nodes.Get_Associated_Chain(ownerNode))
                alternatives.append(SelectedWaveform(ownerNode, choices, waveform))
                choices = None

            othersWaveform = GetWaveformElementsFromChainedNodes(nodes.Get_Associated_Chain(choice))
            alternatives.append(OthersSelectedWaveform(choice, othersWaveform))
            choice = nodes.Get_Chain(choice)
            continue
        else:
            position = Position.parse(choice)
            raise DOMException(f"Unknown choice kind '{kind.name}' in selected waveform at {position}.")

        if choices is not None:
            waveform = GetWaveformElementsFromChainedNodes(nodes.Get_Associated_Chain(ownerNode))
            alternatives.append(SelectedWaveform(ownerNode, choices, waveform))

        ownerNode = choice
        choices = [choiceValue]
        choice = nodes.Get_Chain(choice)

    if choices is not None:
        waveform = GetWaveformElementsFromChainedNodes(nodes.Get_Associated_Chain(ownerNode))
        alternatives.append(SelectedWaveform(ownerNode, choices, waveform))

    return alternatives


@export
@InheritDocString(VHDLModel_ConditionalWaveform, strategy=DocStringMergeStrategy.BaseLast)
class ConditionalWaveform(VHDLModel_ConditionalWaveform, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Common.ConditionalWaveform`.
    """

    def __init__(self, node: Iir, waveform: Iterable[WaveformElement], condition: ExpressionUnion = None) -> None:
        """
        Initializes a conditional waveform.

        :param node:      The IIR node this object was translated from.
        :param waveform:  List of all waveform elements, in the order they were written.
        :param condition: Optional, the condition selecting this alternative.
        """
        super().__init__(waveform, condition)
        DOMMixin.__init__(self, node)

    @classmethod
    def parse(cls, node: Iir) -> Self:
        """
        Translates an IIR node to a :class:`ConditionalWaveform`.

        :param node: The IIR node this object is translated from.
        :returns:    The translated object.
        """
        from pyGHDL.dom._Translate import GetOptionalExpressionFromNode

        waveform = GetWaveformElementsFromChainedNodes(nodes.Get_Waveform_Chain(node))
        condition = GetOptionalExpressionFromNode(nodes.Get_Condition(node))

        return cls(node, waveform, condition)


@export
@InheritDocString(VHDLModel_SelectedWaveform, strategy=DocStringMergeStrategy.BaseLast)
class SelectedWaveform(VHDLModel_SelectedWaveform, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Common.SelectedWaveform`.
    """

    def __init__(self, node: Iir, choices: Iterable, waveform: Iterable[WaveformElement]) -> None:
        """
        Initializes a selected waveform.

        :param node:     The IIR node this object was translated from.
        :param choices:  List of all choices selecting this alternative.
        :param waveform: List of all waveform elements, in the order they were written.
        """
        super().__init__(choices, waveform)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_OthersSelectedWaveform, strategy=DocStringMergeStrategy.BaseLast)
class OthersSelectedWaveform(VHDLModel_OthersSelectedWaveform, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Common.OthersSelectedWaveform`.
    """

    def __init__(self, node: Iir, waveform: Iterable[WaveformElement]) -> None:
        """
        Initializes an :vhdlkw:`others` selected waveform.

        :param node:     The IIR node this object was translated from.
        :param waveform: List of all waveform elements, in the order they were written.
        """
        super().__init__(waveform)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_ConcurrentSimpleSignalAssignment, strategy=DocStringMergeStrategy.BaseLast)
class ConcurrentSimpleSignalAssignment(VHDLModel_ConcurrentSimpleSignalAssignment, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ConcurrentSimpleSignalAssignment`.
    """

    def __init__(
        self,
        assignmentNode: Iir,
        label: str,
        target: SignalSymbol,
        waveform: Iterable[WaveformElement],
        isPostponed: bool = False,
        isGuarded: bool = False,
    ) -> None:
        """
        Initializes a simple concurrent signal assignment.

        :param assignmentNode: The IIR node of the assignment statement.
        :param label:          The label of the concurrent signal assignment, or ``None`` if it has none.
        :param target:         Reference to the assignment's destination.
        :param waveform:       List of all waveform elements, in the order they were written.
        :param isPostponed:    Optional, ``True`` for a :vhdlkw:`postponed` signal assignment.
        :param isGuarded:      Optional, ``True`` for a :vhdlkw:`guarded` signal assignment.
        """
        super().__init__(label, target, waveform, isPostponed, isGuarded)
        DOMMixin.__init__(self, assignmentNode)

    @classmethod
    def parse(cls, assignmentNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the assignment statement to a :class:`ConcurrentSimpleSignalAssignment`.

        :param assignmentNode: The IIR node of the assignment statement.
        :param label:          The statement's label, or ``None`` if it has none.
        :returns:              The translated assignment statement.
        """
        from pyGHDL.dom._Translate import GetTargetFromNode

        targetNode = nodes.Get_Target(assignmentNode)
        targetName = GetTargetFromNode(targetNode, SignalSymbol)

        waveform = GetWaveformElementsFromChainedNodes(nodes.Get_Waveform_Chain(assignmentNode))
        isPostponed = nodes.Get_Postponed_Flag(assignmentNode)
        isGuarded = nodes.Get_Guard(assignmentNode) != nodes.Null_Iir

        return cls(assignmentNode, label, targetName, waveform, isPostponed, isGuarded)


@export
@InheritDocString(VHDLModel_ConcurrentConditionalSignalAssignment, strategy=DocStringMergeStrategy.BaseLast)
class ConcurrentConditionalSignalAssignment(VHDLModel_ConcurrentConditionalSignalAssignment, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ConcurrentConditionalSignalAssignment`.
    """

    def __init__(
        self,
        assignmentNode: Iir,
        label: str,
        target: SignalSymbol,
        conditionalWaveforms: Iterable[ConditionalWaveform],
        isPostponed: bool = False,
        isGuarded: bool = False,
    ) -> None:
        """
        Initializes a conditional concurrent signal assignment.

        :param assignmentNode:       The IIR node of the assignment statement.
        :param label:                The label of the conditional concurrent signal assignment, or ``None`` if it has none.
        :param target:               Reference to the assignment's destination.
        :param conditionalWaveforms: All alternatives, in order.
        :param isPostponed:          Optional, ``True`` for a :vhdlkw:`postponed` signal assignment.
        :param isGuarded:            Optional, ``True`` for a :vhdlkw:`guarded` signal assignment.
        """
        super().__init__(label, target, conditionalWaveforms, isPostponed, isGuarded)
        DOMMixin.__init__(self, assignmentNode)

    @classmethod
    def parse(cls, assignmentNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the assignment statement to a :class:`ConcurrentConditionalSignalAssignment`.

        :param assignmentNode: The IIR node of the assignment statement.
        :param label:          The statement's label, or ``None`` if it has none.
        :returns:              The translated assignment statement.
        """
        from pyGHDL.dom._Translate import GetTargetFromNode

        targetNode = nodes.Get_Target(assignmentNode)
        targetName = GetTargetFromNode(targetNode, SignalSymbol)
        conditionalWaveforms = GetConditionalWaveformsFromChainedNodes(
            nodes.Get_Conditional_Waveform_Chain(assignmentNode)
        )
        isPostponed = nodes.Get_Postponed_Flag(assignmentNode)
        isGuarded = nodes.Get_Guard(assignmentNode) != nodes.Null_Iir

        return cls(assignmentNode, label, targetName, conditionalWaveforms, isPostponed, isGuarded)


@export
@InheritDocString(VHDLModel_ConcurrentSelectedSignalAssignment, strategy=DocStringMergeStrategy.BaseLast)
class ConcurrentSelectedSignalAssignment(VHDLModel_ConcurrentSelectedSignalAssignment, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ConcurrentSelectedSignalAssignment`.
    """

    def __init__(
        self,
        assignmentNode: Iir,
        label: str,
        target: SignalSymbol,
        expression: ExpressionUnion,
        selectedWaveforms: Iterable,
        isMatching: bool = False,
        isPostponed: bool = False,
        isGuarded: bool = False,
    ) -> None:
        """
        Initializes a selected concurrent signal assignment.

        :param assignmentNode:    The IIR node of the assignment statement.
        :param label:             The label of the selected concurrent signal assignment, or ``None`` if it has none.
        :param target:            Reference to the assignment's destination.
        :param expression:        The selector expression.
        :param selectedWaveforms: All alternatives, in order.
        :param isMatching:        Optional, ``True`` for a matching selected assignment (:vhdlkw:`select?`).
        :param isPostponed:       Optional, ``True`` for a :vhdlkw:`postponed` signal assignment.
        :param isGuarded:         Optional, ``True`` for a :vhdlkw:`guarded` signal assignment.
        """
        super().__init__(
            label,
            target,
            expression,
            selectedWaveforms,
            isMatching=isMatching,
            isPostponed=isPostponed,
            isGuarded=isGuarded,
        )
        DOMMixin.__init__(self, assignmentNode)

    @classmethod
    def parse(cls, assignmentNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the assignment statement to a :class:`ConcurrentSelectedSignalAssignment`.

        :param assignmentNode: The IIR node of the assignment statement.
        :param label:          The statement's label, or ``None`` if it has none.
        :returns:              The translated assignment statement.
        """
        from pyGHDL.dom._Translate import GetTargetFromNode, GetExpressionFromNode

        targetNode = nodes.Get_Target(assignmentNode)
        targetName = GetTargetFromNode(targetNode, SignalSymbol)
        expression = GetExpressionFromNode(nodes.Get_Expression(assignmentNode))
        selectedWaveforms = GetSelectedWaveformsFromChainedNodes(nodes.Get_Selected_Waveform_Chain(assignmentNode))
        isMatching = nodes.Get_Matching_Flag(assignmentNode)
        isPostponed = nodes.Get_Postponed_Flag(assignmentNode)
        isGuarded = nodes.Get_Guard(assignmentNode) != nodes.Null_Iir

        return cls(assignmentNode, label, targetName, expression, selectedWaveforms, isMatching, isPostponed, isGuarded)


@export
@InheritDocString(VHDLModel_ConcurrentProcedureCall, strategy=DocStringMergeStrategy.BaseLast)
class ConcurrentProcedureCall(VHDLModel_ConcurrentProcedureCall, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ConcurrentProcedureCall`.
    """

    def __init__(
        self,
        callNode: Iir,
        label: str,
        procedureName: Symbol,
        parameterAssociationItems: Iterable,
        isPostponed: bool = False,
    ) -> None:
        """
        Initializes a concurrent procedure call.

        :param callNode:                  The IIR node of the subprogram call.
        :param label:                     The label of the concurrent procedure call, or ``None`` if it has none.
        :param procedureName:             Reference to the called procedure.
        :param parameterAssociationItems: List of all parameter associations of the call.
        :param isPostponed:               Optional, ``True`` for a :vhdlkw:`postponed` procedure call.
        """
        super().__init__(label, procedureName, parameterAssociationItems, isPostponed)
        DOMMixin.__init__(self, callNode)

    @classmethod
    def parse(cls, concurrentCallNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the concurrent procedure call to a :class:`ConcurrentProcedureCall`.

        :param concurrentCallNode: The IIR node of the concurrent procedure call.
        :param label:              The statement's label, or ``None`` if it has none.
        :returns:                  The translated concurrent procedure call.
        """
        from pyGHDL.dom._Translate import GetName, GetParameterMapAspect

        callNode = nodes.Get_Procedure_Call(concurrentCallNode)

        prefix = nodes.Get_Prefix(callNode)
        procedureName = GetName(prefix)
        parameterAssociations = GetParameterMapAspect(nodes.Get_Parameter_Association_Chain(callNode))
        isPostponed = nodes.Get_Postponed_Flag(concurrentCallNode)

        return cls(concurrentCallNode, label, procedureName, parameterAssociations, isPostponed)


@export
@InheritDocString(VHDLModel_ConcurrentAssertStatement, strategy=DocStringMergeStrategy.BaseLast)
class ConcurrentAssertStatement(VHDLModel_ConcurrentAssertStatement, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Concurrent.ConcurrentAssertStatement`.
    """

    def __init__(
        self,
        assertNode: Iir,
        condition: ExpressionUnion,
        message: ExpressionUnion = None,
        severity: ExpressionUnion = None,
        isPostponed: bool = False,
        label: str = None,
    ) -> None:
        """
        Initializes a concurrent assertion statement.

        :param assertNode:  The IIR node of the assertion.
        :param condition:   The condition that must hold; the report is issued when it is false.
        :param message:     Optional, the reported message, or ``None`` if none was given.
        :param severity:    Optional, the reported severity level, or ``None`` if none was given.
        :param isPostponed: Optional, ``True`` for a :vhdlkw:`postponed` assertion.
        :param label:       Optional, the label of the concurrent assertion statement, or ``None`` if it has none.
        """
        super().__init__(condition, message, severity, isPostponed, label=label)
        DOMMixin.__init__(self, assertNode)

    @classmethod
    def parse(cls, assertNode: Iir, label: str) -> Self:
        """
        Translates the IIR node of the assertion to a :class:`ConcurrentAssertStatement`.

        :param assertNode: The IIR node of the assertion.
        :param label:      The statement's label, or ``None`` if it has none.
        :returns:          The translated assertion.
        """
        from pyGHDL.dom._Translate import GetOptionalExpressionFromNode

        # FIXME: how to get the condition?
        # assertNode is a Psl_Assert_Directive
        condition = None  # GetOptionalExpressionFromNode(nodes.Get_Assertion_Condition(assertNode))
        message = GetOptionalExpressionFromNode(nodes.Get_Report_Expression(assertNode))
        severity = GetOptionalExpressionFromNode(nodes.Get_Severity_Expression(assertNode))
        isPostponed = nodes.Get_Postponed_Flag(assertNode)

        return cls(assertNode, condition, message, severity, isPostponed, label)
