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
# Testsuite:        Check libghdl IIR translation of subprogram declarations.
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
from pyVHDLModel.Subprogram import MethodMixin, Operator

from pyGHDL.dom.NonStandard import Design, Document
from pyGHDL.dom.Subprogram import FunctionDeclaration, FunctionBody, FunctionMethod, FunctionMethodBody
from pyGHDL.dom.Subprogram import FunctionInstantiation, OperatorDeclaration, OperatorBody
from pyGHDL.dom.Subprogram import ProcedureDeclaration, ProcedureBody, ProcedureMethod, ProcedureMethodBody
from pyGHDL.dom.Type import ProtectedType
from pyGHDL.dom.InterfaceItem import GenericFunctionInterfaceItem, GenericProcedureInterfaceItem
from pyGHDL.dom.Name import SelectedName, SimpleName
from pyGHDL.dom.Symbol import SubprogramBoxSymbol, SubprogramReferenceSymbol


if __name__ == "__main__":
    print("ERROR: you called a testcase declaration file as an executable module.")
    print("Use: 'python -m unitest <testcase module>'")
    exit(1)


class Subprograms(TestCase):
    """
    Regression tests: Function.ReturnType previously crashed with AttributeError on every instance
    (pyVHDLModel's Function.__init__ never set self._returnType, and Subprogram.__init__ didn't
    accept genericItems/parameterItems at all - pyGHDL.dom had to reach into private fields
    directly to work around it). Also, Function's IsPure was never read from the source at all
    (always defaulted to True, even for 'impure function').
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/Subprograms.vhdl"

    def test_PureFunction(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["subprograms"]["rtl"]
        function = architecture.DeclaredItems[0]

        self.assertIsInstance(function, FunctionBody)
        self.assertEqual("double", function.Identifier)
        self.assertIsNotNone(function.ReturnType)
        self.assertTrue(function.IsPure)
        self.assertEqual(1, len(function.ParameterItems))

    def test_ImpureFunction(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["subprograms"]["rtl"]
        function = architecture.DeclaredItems[1]

        self.assertIsInstance(function, FunctionBody)
        self.assertEqual("get_random", function.Identifier)
        self.assertIsNotNone(function.ReturnType)
        self.assertFalse(function.IsPure)

    def test_Procedure(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["subprograms"]["rtl"]
        procedure = architecture.DeclaredItems[3]

        self.assertIsInstance(procedure, ProcedureBody)
        self.assertEqual("log", procedure.Identifier)
        self.assertEqual(2, len(procedure.ParameterItems))


class ParameterIdentifierLists(TestCase):
    """
    Regression test: a parameter following an identifier list (``L, R : integer; M : integer``) got the further identifiers
    of the list, too: ``M, R``.
    """

    _root = Path(__file__).resolve().parent

    def test_IdentifierLists(self):
        filename = self._root / f"{self.__class__.__name__}.vhdl"
        sourceCode = dedent("""\
            package p is
              procedure q(L, R : integer; M : integer; variable A, B, C : out bit; signal S : in bit);
              function f(X : integer; Y, Z : bit) return bit;
            end package;
            """)

        design = Design()
        document = Document(filename, sourceCode)
        design.Documents.append(document)

        procedure, function = document.Packages["p"].DeclaredItems

        self.assertEqual(
            [("L", "R"), ("M",), ("A", "B", "C"), ("S",)],
            [parameter.Identifiers for parameter in procedure.ParameterItems],
        )
        self.assertEqual([("X",), ("Y", "Z")], [parameter.Identifiers for parameter in function.ParameterItems])


class SubprogramBodies(TestCase):
    """
    Regression tests: Function/Procedure bodies (local declarations and sequential statements) were
    previously never translated at all - Function.parse()/Procedure.parse() only ever read the
    specification (name, generics, parameters, return type), never the paired
    Function_Body/Procedure_Body node. Every Function/Procedure object always had empty
    DeclaredItems/Statements regardless of what the body actually contained.

    Also covers ReturnStatement, which previously crashed on .ReturnValue access
    (pyVHDLModel's ReturnStatement misused ConditionalMixin, which sets self._condition, not
    self._returnValue) and had no way to carry a label at all.
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/Subprograms.vhdl"

    def test_SimpleReturnStatement(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["subprograms"]["rtl"]
        function = architecture.DeclaredItems[0]

        self.assertEqual(1, len(function.Statements))
        returnStatement = function.Statements[0]
        self.assertIsNotNone(returnStatement.ReturnValue)

    def test_DeclaredItemsAndReturnValue(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["subprograms"]["rtl"]
        function = architecture.DeclaredItems[2]

        self.assertEqual("scale", function.Identifier)
        self.assertEqual(2, len(function.DeclaredItems))
        self.assertEqual(("FACTOR",), function.DeclaredItems[0].Identifiers)
        self.assertEqual(("result",), function.DeclaredItems[1].Identifiers)

        self.assertEqual(1, len(function.Statements))
        self.assertIsNotNone(function.Statements[0].ReturnValue)

    def test_EmptyProcedureBody(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        architecture = document.Architectures["subprograms"]["rtl"]
        procedure = architecture.DeclaredItems[3]

        self.assertEqual(0, len(procedure.DeclaredItems))
        self.assertEqual(0, len(procedure.Statements))


class GenericSubprograms(TestCase):
    """
    Regression test (HIGH PRIORITY, confirmed live): ``GenericFunctionInterfaceItem`` had no
    ``returnType`` parameter of its own in pyVHDLModel, so ``GenericFunctionInterfaceItem.parse()``
    crashed with ``AttributeError`` on any real ``generic (function f return t);`` clause - the most
    common shape of a VHDL-2008 generic subprogram interface item. Fixed on both sides: pyVHDLModel's
    ``GenericFunctionInterfaceItem.__init__`` now accepts ``returnType``, and this class's
    ``.parse()`` now reads it off the IIR node via ``Get_Return_Type_Mark`` (mirroring
    ``Function.parse()``) instead of never fetching it at all.
    """

    _root = Path(__file__).resolve().parent
    _filename: Path = _root / "examples/GenericSubprograms.vhdl"

    def test_GenericFunctionInterfaceItem(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        package = document.Packages["genericsubprograms"]
        generic = package.GenericItems[0]

        self.assertIsInstance(generic, GenericFunctionInterfaceItem)
        self.assertEqual("compare", generic.Identifier)
        self.assertEqual("boolean", generic.ReturnType.Name.Identifier)
        self.assertEqual(1, len(generic.ParameterItems))
        self.assertEqual(("a", "b"), generic.ParameterItems[0].Identifiers)
        self.assertIs(generic, generic.ParameterItems[0].Parent)

    def test_GenericProcedureInterfaceItem(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        package = document.Packages["genericsubprograms"]
        generic = package.GenericItems[1]

        self.assertIsInstance(generic, GenericProcedureInterfaceItem)
        self.assertEqual("log", generic.Identifier)
        self.assertEqual(1, len(generic.ParameterItems))
        self.assertEqual(("msg",), generic.ParameterItems[0].Identifiers)
        self.assertIs(generic, generic.ParameterItems[0].Parent)

    def test_Write(self):
        design = Design()
        document = Document(self._filename)
        design.Documents.append(document)

        package = document.Packages["genericsubprograms"]

        self.assertIn("function compare (constant a, b : integer) return boolean;", VHDLWriter().Format(package))
        self.assertIn("procedure log (constant msg : string)", VHDLWriter().Format(package))

    def test_Documentation(self):
        sourceCode = dedent("""\
            package p is
              generic (
                --! F doc.
                function f (a : bit) return bit;
                --! P doc.
                procedure p (a : bit)
              );
            end package;
            """)
        design = Design()
        document = Document(self._root / "GenericSubprograms_Documentation.vhdl", sourceCode)
        design.Documents.append(document)

        function, procedure = document.Packages["p"].GenericItems

        self.assertEqual("--! F doc.", function.Documentation)
        self.assertEqual(1, len(function.ParameterItems))
        self.assertEqual("--! P doc.", procedure.Documentation)
        self.assertEqual(1, len(procedure.ParameterItems))


class InterfaceSubprogramDefaults(TestCase):
    """
    A generic subprogram can have a default (``Default``): a ``SubprogramBoxSymbol`` for ``is <>``, a
    ``SubprogramReferenceSymbol`` for ``is name``, or ``None``.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        sourceCode = dedent("""\
            package p is
              generic (
                type T;
                function "<" (l, r : T) return boolean is <>;
                function less (l, r : T) return boolean is "<";
                function f (l : T) return boolean is work.q.f;
                procedure p1 (l : T) is <>;
                procedure p2 (l : T) is log;
                procedure p3 (l : T)
              );
            end package;
            """)
        cls._design = Design()
        cls._document = Document(cls._root / "InterfaceSubprogramDefaults.vhdl", sourceCode)
        cls._design.Documents.append(cls._document)
        cls._package = cls._document.Packages["p"]

    def test_Box(self) -> None:
        _, function, _, _, procedure, _, _ = self._package.GenericItems

        self.assertIsInstance(function.Default, SubprogramBoxSymbol)
        self.assertIsNone(function.Default.Name)
        self.assertIsInstance(procedure.Default, SubprogramBoxSymbol)

    def test_Name(self) -> None:
        _, _, operator, selected, _, procedure, _ = self._package.GenericItems

        self.assertIsInstance(operator.Default, SubprogramReferenceSymbol)
        self.assertEqual('"<"', operator.Default.Name.Identifier)
        self.assertIsInstance(selected.Default, SubprogramReferenceSymbol)
        self.assertIsInstance(selected.Default.Name, SelectedName)
        self.assertEqual("work.q.f", str(selected.Default.Name))
        self.assertIsInstance(procedure.Default, SubprogramReferenceSymbol)
        self.assertIsInstance(procedure.Default.Name, SimpleName)
        self.assertEqual("log", procedure.Default.Name.Identifier)

    def test_None(self) -> None:
        procedure = self._package.GenericItems[-1]

        self.assertIsInstance(procedure, GenericProcedureInterfaceItem)
        self.assertIsNone(procedure.Default)

    def test_Write(self) -> None:
        writtenCode = VHDLWriter().Format(self._package)

        self.assertIn('function "<" (constant l, r : T) return boolean is <>;', writtenCode)
        self.assertIn('function less (constant l, r : T) return boolean is "<";', writtenCode)
        self.assertIn("function f (constant l : T) return boolean is work.q.f;", writtenCode)
        self.assertIn("procedure p1 (constant l : T) is <>;", writtenCode)
        self.assertIn("procedure p2 (constant l : T) is log;", writtenCode)
        self.assertIn("procedure p3 (constant l : T)\n", writtenCode)


class OperatorSymbolDesignators(TestCase):
    """
    A function designated by an operator symbol is an :class:`~pyGHDL.dom.Subprogram.OperatorDeclaration` resp.
    :class:`~pyGHDL.dom.Subprogram.OperatorBody`, whose identifier is the operator symbol without quotation marks
    (``+``). It was a function named ``"+"``,
    which the analysis didn't find for the operator symbol ``"+"`` (looked up as ``+``). A generic function and a
    function instantiation are named the same way.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, sourceCode: str) -> Document:
        testName = currentframe().f_back.f_code.co_name[5:]
        filename = self._root / f"{self.__class__.__name__}_{testName}.vhdl"

        document = Document(filename, dedent(sourceCode))
        self._design.Documents.append(document)

        return document

    def test_Function(self) -> None:
        document = self.parse("""\
            package p is
              function "+" (a, b : bit) return bit;
              function "AND" (a, b : bit) return bit;
              function "??" (a : bit) return boolean;
              function plus (a, b : bit) return bit;
            end package;
            """)
        plus, andFunction, condition, named = document.Packages["p"].DeclaredItems

        self.assertIsInstance(plus, OperatorDeclaration)
        self.assertEqual("+", plus.Identifier)
        self.assertIsInstance(andFunction, OperatorDeclaration)
        self.assertEqual("AND", andFunction.Identifier)
        self.assertEqual("and", andFunction.NormalizedIdentifier)
        self.assertIsInstance(condition, OperatorDeclaration)
        self.assertEqual("??", condition.Identifier)
        self.assertNotIsInstance(named, Operator)
        self.assertIsInstance(named, FunctionDeclaration)
        self.assertEqual("plus", named.Identifier)
        self.assertEqual('function "+" (constant a, b : bit) return bit;\n', VHDLWriter().Format(plus))
        self.assertEqual('function "AND" (constant a, b : bit) return bit;\n', VHDLWriter().Format(andFunction))

    def test_FunctionBody(self) -> None:
        document = self.parse("""\
            package p is
              function "+" (a, b : bit) return bit;
            end package;

            package body p is
              function "+" (a, b : bit) return bit is
              begin
                return a xor b;
              end function "+";
            end package body;
            """)
        (plus,) = document.PackageBodies["p"].DeclaredItems

        self.assertIsInstance(plus, OperatorBody)
        self.assertEqual("+", plus.Identifier)
        self.assertEqual(1, len(plus.Statements))
        self.assertIn('end function "+";', VHDLWriter().Format(plus))

    def test_Lookup(self) -> None:
        sourceCode = dedent("""\
            package p is
              type t is (a, b);
              function "+" (l, r : t) return t;
            end package;
            """)
        design = Design()
        design.LoadDefaultLibraries()
        document = Document(self._root / "OperatorSymbolDesignators_Lookup.vhdl", sourceCode)
        design.AddDocument(document, design.GetLibrary("work"))
        design.Analyze()

        package = document.Packages["p"]
        plus = package.DeclaredItems[1]

        self.assertIn(plus, package.FindMemberDeclarations("+"))

    def test_GenericFunction(self) -> None:
        document = self.parse("""\
            package p is
              generic (
                type T;
                function "<" (l, r : T) return boolean is <>;
                function less (l, r : T) return boolean is "<"
              );
            end package;
            """)
        _, operator, named = document.Packages["p"].GenericItems

        self.assertIsInstance(operator, GenericFunctionInterfaceItem)
        self.assertEqual("<", operator.Identifier)
        self.assertEqual("less", named.Identifier)
        self.assertIn('function "<" (constant l, r : T) return boolean', VHDLWriter().Format(document.Packages["p"]))

    def test_FunctionInstantiation(self) -> None:
        document = self.parse("""\
            package p is
              function add_g generic (type T) parameter (l, r : T) return T;
              function "+" is new add_g generic map (T => bit);
            end package;
            """)
        _, plus = document.Packages["p"].DeclaredItems

        self.assertIsInstance(plus, FunctionInstantiation)
        self.assertEqual("+", plus.Identifier)
        self.assertTrue(VHDLWriter().Format(plus).startswith('function "+" is new add_g\n'))


class ProtectedTypeMethods(TestCase):
    """
    The subprograms declared by a protected type are its methods: ``ProcedureMethod`` and ``FunctionMethod``, not
    ``ProcedureDeclaration`` and ``FunctionDeclaration``. The subprogram bodies of a protected type body are
    ``ProcedureMethodBody`` and ``FunctionMethodBody``.
    """

    _root = Path(__file__).resolve().parent

    @classmethod
    def setUpClass(cls) -> None:
        cls._design = Design()

    def parse(self, declarations: str) -> list:
        testName = currentframe().f_back.f_code.co_name[5:]
        filename = self._root / f"{self.__class__.__name__}_{testName}.vhdl"
        sourceCode = dedent("""\
            package p is
            {declarations}
            end package;
            """).format(declarations=declarations)

        document = Document(filename, sourceCode)
        self._design.Documents.append(document)

        return document.Packages["p"].DeclaredItems

    def test_Methods(self) -> None:
        (protectedType,) = self.parse(
            "\n".join(
                [
                    "  type counter is protected",
                    "    --! Increment doc.",
                    "    procedure increment (step : in natural);",
                    "    impure function value return natural;",
                    "  end protected;",
                ]
            )
        )

        self.assertIsInstance(protectedType, ProtectedType)
        procedure, function = protectedType.Methods

        self.assertIsInstance(procedure, ProcedureMethod)
        self.assertIsInstance(procedure, MethodMixin)
        self.assertEqual("increment", procedure.Identifier)
        self.assertEqual(1, len(procedure.ParameterItems))
        self.assertEqual("--! Increment doc.", procedure.Documentation)
        self.assertIs(protectedType, procedure.Parent)

        self.assertIsInstance(function, FunctionMethod)
        self.assertIsInstance(function, MethodMixin)
        self.assertEqual("value", function.Identifier)
        self.assertFalse(function.IsPure)
        self.assertEqual("natural", str(function.ReturnType.Name))
        self.assertIs(protectedType, function.Parent)

    def test_SubprogramsOutsideAProtectedType(self) -> None:
        """A subprogram declared in a package is no method."""
        procedure, function = self.parse(
            "\n".join(
                [
                    "  procedure increment (step : in natural);",
                    "  impure function value return natural;",
                ]
            )
        )

        self.assertIsInstance(procedure, ProcedureDeclaration)
        self.assertNotIsInstance(procedure, MethodMixin)
        self.assertIsInstance(function, FunctionDeclaration)
        self.assertNotIsInstance(function, MethodMixin)

    def test_MethodBodies(self) -> None:
        """The subprogram bodies of a protected type body are method bodies."""
        design = Design()
        document = Document(
            self._root / "ProtectedTypeMethods_MethodBodies.vhdl",
            dedent("""\
                package p is
                  type counter is protected
                    procedure increment;
                    impure function value return natural;
                  end protected;
                end package;

                package body p is
                  type counter is protected body
                    variable count : natural := 0;

                    procedure increment is
                    begin
                      count := count + 1;
                    end procedure;

                    impure function value return natural is
                    begin
                      return count;
                    end function;
                  end protected body;
                end package body;
                """),
        )
        design.Documents.append(document)

        (protectedTypeBody,) = document.PackageBodies["p"].DeclaredItems
        variable, procedure, function = protectedTypeBody.DeclaredItems

        self.assertEqual([procedure, function], protectedTypeBody.Methods)
        self.assertIsInstance(procedure, ProcedureMethodBody)
        self.assertIsInstance(procedure, MethodMixin)
        self.assertEqual("increment", procedure.Identifier)
        self.assertEqual(1, len(procedure.Statements))
        self.assertIsInstance(function, FunctionMethodBody)
        self.assertIsInstance(function, MethodMixin)
        self.assertEqual("value", function.Identifier)
        self.assertFalse(function.IsPure)
        self.assertEqual(1, len(function.Statements))

        writtenCode = VHDLWriter().Format(protectedTypeBody)
        self.assertIn("procedure increment is\n", writtenCode)
        self.assertIn("impure function value return natural is\n", writtenCode)

    def test_SubprogramBodiesOutsideAProtectedTypeBody(self) -> None:
        """A subprogram body in a package body is no method body."""
        design = Design()
        document = Document(
            self._root / "ProtectedTypeMethods_SubprogramBodiesOutsideAProtectedTypeBody.vhdl",
            dedent("""\
                package body p is
                  procedure increment is
                  begin
                  end procedure;

                  impure function value return natural is
                  begin
                    return 0;
                  end function;
                end package body;
                """),
        )
        design.Documents.append(document)

        procedure, function = document.PackageBodies["p"].DeclaredItems

        self.assertIsInstance(procedure, ProcedureBody)
        self.assertNotIsInstance(procedure, MethodMixin)
        self.assertIsInstance(function, FunctionBody)
        self.assertNotIsInstance(function, MethodMixin)
