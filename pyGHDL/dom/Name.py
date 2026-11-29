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
This module implements derived name classes from :mod:`pyVHDLModel.Name`.
"""

from __future__ import annotations

from typing import List, Optional as Nullable

from pyTooling.Decorators import export, InheritDocString, DocStringMergeStrategy

from pyVHDLModel.Base import ExpressionUnion, Range
from pyVHDLModel.Name import Name as VHDLModel_Name
from pyVHDLModel.Name import SimpleName as VHDLModel_SimpleName
from pyVHDLModel.Name import ParenthesisName as VHDLModel_ParenthesisName
from pyVHDLModel.Name import IndexedName as VHDLModel_IndexedName
from pyVHDLModel.Name import SlicedName as VHDLModel_SlicedName
from pyVHDLModel.Name import SelectedName as VHDLModel_SelectedName
from pyVHDLModel.Name import AttributeName as VHDLModel_AttributeName
from pyVHDLModel.Name import AllName as VHDLModel_AllName
from pyVHDLModel.Name import OpenName as VHDLModel_OpenName
from pyVHDLModel.Name import PathName as VHDLModel_PathName
from pyVHDLModel.Name import DesignRootPathName as VHDLModel_DesignRootPathName
from pyVHDLModel.Name import LibraryRootPathName as VHDLModel_LibraryRootPathName
from pyVHDLModel.Name import RelativeUpPathName as VHDLModel_RelativeUpPathName
from pyVHDLModel.Name import SimplePathName as VHDLModel_SimplePathName
from pyVHDLModel.Name import IndexedPathName as VHDLModel_IndexedPathName
from pyVHDLModel.Name import ExternalConstantName as VHDLModel_ExternalConstantName
from pyVHDLModel.Name import ExternalSignalName as VHDLModel_ExternalSignalName
from pyVHDLModel.Name import ExternalVariableName as VHDLModel_ExternalVariableName
from pyVHDLModel.Symbol import Symbol as VHDLModel_Symbol
from pyVHDLModel.Base import ExpressionUnion
from pyVHDLModel.Subprogram import SubprogramSignature

from pyGHDL.libghdl._types import Iir
from pyGHDL.dom import DOMMixin


@export
class SimpleName(VHDLModel_SimpleName, DOMMixin):
    """
    Represents a single name (identifier) to a language entity.

    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.SimpleName`.

    .. admonition:: Example

       .. code-block:: VHDL

          ieee
    """

    def __init__(self, node: Iir, identifier: str) -> None:
        """
        Initializes a simple name.

        :param node:       The IIR node this object was translated from.
        :param identifier: The name's identifier.
        """
        super().__init__(identifier)
        DOMMixin.__init__(self, node)


@export
class ParenthesisName(VHDLModel_ParenthesisName, DOMMixin):
    """
    Represents a parenthesis (index access or function call) following a name.

    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.ParenthesisName`.

    .. admonition:: Example

       .. code-block:: VHDL

          arr(0)
          -- ^^^
    """

    def __init__(self, node: Iir, prefix: VHDLModel_Name, associations: List) -> None:
        """
        Initializes a name followed by a parenthesized association list.

        :param node:         The IIR node this object was translated from.
        :param prefix:       Reference to the name's prefix, or ``None`` for a simple name.
        :param associations: List of all associations in the parenthesis.
        """
        super().__init__(prefix, associations)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_IndexedName, strategy=DocStringMergeStrategy.BaseLast)
class IndexedName(VHDLModel_IndexedName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.IndexedName`.
    """

    def __init__(self, node: Iir, identifier: str) -> None:
        """
        Initializes a name indexing an array by one or more values.

        :param node:       The IIR node this object was translated from.
        :param identifier: The identifier of the indexed name.
        """
        super().__init__(identifier)
        DOMMixin.__init__(self, node)


@export
class SlicedName(VHDLModel_SlicedName, DOMMixin):
    """
    Represents a slice following a name.

    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.SlicedName`.

    .. admonition:: Example

       .. code-block:: VHDL

          arr(7 downto 0)
          -- ^^^^^^^^^^^^
    """

    def __init__(self, node: Iir, prefix: VHDLModel_Name, rng: Range) -> None:
        """
        Initializes a name selecting a slice of an array by a discrete range.

        :param node:   The IIR node this object was translated from.
        :param prefix: Reference to the name's prefix, which denotes the array.
        :param rng:    The discrete range selecting the slice.
        """
        super().__init__(prefix, rng)
        DOMMixin.__init__(self, node)


@export
class SelectedName(VHDLModel_SelectedName, DOMMixin):
    """
    Represents a name following a name in dot-notation.

    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.SelectedName`.

    .. admonition:: Example

       .. code-block:: VHDL

          rec.elem
          -- ^^^^^
    """

    def __init__(self, node: Iir, identifier: str, prefix: VHDLModel_Name) -> None:
        """
        Initializes a selected name.

        :param node:       The IIR node this object was translated from.
        :param identifier: The name's identifier.
        :param prefix:     Reference to the name's prefix, or ``None`` for a simple name.
        """
        super().__init__(identifier, prefix)
        DOMMixin.__init__(self, node)


@export
class AttributeName(VHDLModel_AttributeName, DOMMixin):
    """
    Represents a name following a name in tick-notation.

    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.AttributeName`.

    .. admonition:: Example

       .. code-block:: VHDL

          arr'length
          -- ^^^^^^^

          arr'range(2)
          -- ^^^^^^^^^  <- with a parameter

          func[integer return bit]'path_name
          --  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^  <- with a signature
    """

    def __init__(
        self,
        node: Iir,
        identifier: str,
        prefix: VHDLModel_Name,
        *,
        signature: Nullable[SubprogramSignature] = None,
        parameter: Nullable[ExpressionUnion] = None,
    ) -> None:
        """
        Initializes a name selecting an attribute of its prefix.

        :param node:       The IIR node this object was translated from.
        :param identifier: The name's identifier.
        :param prefix:     Reference to the name's prefix, or ``None`` for a simple name.
        :param signature:  Optional, the signature after the prefix, e.g. ``f[integer return bit]'path_name``.
                           Default: ``None``, no signature.
        :param parameter:  Optional, the parameter expression after the attribute designator, e.g. ``m'range(2)``.
                           Default: ``None``, no parameter.
        """
        super().__init__(identifier, prefix, signature=signature, parameter=parameter)
        DOMMixin.__init__(self, node)


@export
class AllName(VHDLModel_AllName, DOMMixin):
    """
    Represents a keyword :vhdlkw:`all` following a name in dot-notation.

    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.AllName`.

    .. admonition:: Example

       .. code-block:: VHDL

          ptr.all
          -- ^^^^
    """

    def __init__(self, node: Iir, prefix: VHDLModel_Name) -> None:
        """
        Initializes an :vhdlkw:`all` name.

        :param node:   The IIR node this object was translated from.
        :param prefix: Reference to the name's prefix, or ``None`` for a simple name.
        """
        super().__init__(prefix)
        DOMMixin.__init__(self, node)


@export
class OpenName(VHDLModel_OpenName, DOMMixin):
    """
    Represents the keyword :vhdlkw:`open` used as a special name.

    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.OpenName`.

    .. admonition:: Example

       .. code-block:: VHDL

          open
    """

    def __init__(self, node: Iir) -> None:
        """
        Initializes an :vhdlkw:`open` name.

        :param node: The IIR node this object was translated from.
        """
        super().__init__()
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_DesignRootPathName, strategy=DocStringMergeStrategy.BaseLast)
class DesignRootPathName(VHDLModel_DesignRootPathName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.DesignRootPathName`.
    """

    def __init__(self, node: Iir) -> None:
        """
        Initializes the root of the design hierarchy (``.``) of an absolute pathname.

        :param node: The IIR node this object was translated from.
        """
        super().__init__()
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_LibraryRootPathName, strategy=DocStringMergeStrategy.BaseLast)
class LibraryRootPathName(VHDLModel_LibraryRootPathName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.LibraryRootPathName`.
    """

    def __init__(self, node: Iir, identifier: str) -> None:
        """
        Initializes the library logical name (``@lib``) of a package pathname.

        :param node:       The IIR node this object was translated from.
        :param identifier: The library logical name.
        """
        super().__init__(identifier)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_RelativeUpPathName, strategy=DocStringMergeStrategy.BaseLast)
class RelativeUpPathName(VHDLModel_RelativeUpPathName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.RelativeUpPathName`.
    """

    def __init__(self, node: Iir, prefix: Nullable[RelativeUpPathName] = None) -> None:
        """
        Initializes a step up (``^.``) of a relative pathname.

        :param node:   The IIR node this object was translated from.
        :param prefix: Optional, the step up left of this one. Default: ``None``, the leftmost path name.
        """
        super().__init__(prefix)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_SimplePathName, strategy=DocStringMergeStrategy.BaseLast)
class SimplePathName(VHDLModel_SimplePathName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.SimplePathName`.
    """

    def __init__(self, node: Iir, identifier: str, prefix: Nullable[VHDLModel_PathName] = None) -> None:
        """
        Initializes a simple name or label of an external pathname.

        :param node:       The IIR node this object was translated from.
        :param identifier: The simple name or label.
        :param prefix:     Optional, the path name left of this one. Default: ``None``, the leftmost path name.
        """
        super().__init__(identifier, prefix)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_IndexedPathName, strategy=DocStringMergeStrategy.BaseLast)
class IndexedPathName(VHDLModel_IndexedPathName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.IndexedPathName`.
    """

    def __init__(
        self, node: Iir, identifier: str, index: ExpressionUnion, prefix: Nullable[VHDLModel_PathName] = None
    ) -> None:
        """
        Initializes a generate statement label with an index (``gen(3)``) of an external pathname.

        :param node:       The IIR node this object was translated from.
        :param identifier: The label of the generate statement.
        :param index:      The index expression.
        :param prefix:     Optional, the path name left of this one. Default: ``None``, the leftmost path name.
        """
        super().__init__(identifier, index, prefix)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_ExternalConstantName, strategy=DocStringMergeStrategy.BaseLast)
class ExternalConstantName(VHDLModel_ExternalConstantName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.ExternalConstantName`.
    """

    def __init__(self, node: Iir, pathname: SimplePathName, subtype: VHDLModel_Symbol) -> None:
        """
        Initializes an external constant name (``<<constant .tb.c : natural>>``).

        :param node:     The IIR node this object was translated from.
        :param pathname: The object simple name, the rightmost path name of the external pathname.
        :param subtype:  The subtype indication.
        """
        super().__init__(pathname, subtype)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_ExternalSignalName, strategy=DocStringMergeStrategy.BaseLast)
class ExternalSignalName(VHDLModel_ExternalSignalName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.ExternalSignalName`.
    """

    def __init__(self, node: Iir, pathname: SimplePathName, subtype: VHDLModel_Symbol) -> None:
        """
        Initializes an external signal name (``<<signal .tb.dut.s : bit>>``).

        :param node:     The IIR node this object was translated from.
        :param pathname: The object simple name, the rightmost path name of the external pathname.
        :param subtype:  The subtype indication.
        """
        super().__init__(pathname, subtype)
        DOMMixin.__init__(self, node)


@export
@InheritDocString(VHDLModel_ExternalVariableName, strategy=DocStringMergeStrategy.BaseLast)
class ExternalVariableName(VHDLModel_ExternalVariableName, DOMMixin):
    """
    This class implements a :mod:`pyGHDL.dom` object derived from :class:`pyVHDLModel.Name.ExternalVariableName`.
    """

    def __init__(self, node: Iir, pathname: SimplePathName, subtype: VHDLModel_Symbol) -> None:
        """
        Initializes an external variable name (``<<variable .tb.v : integer>>``).

        :param node:     The IIR node this object was translated from.
        :param pathname: The object simple name, the rightmost path name of the external pathname.
        :param subtype:  The subtype indication.
        """
        super().__init__(pathname, subtype)
        DOMMixin.__init__(self, node)
