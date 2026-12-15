------------------------------------------------------------------------------
--                                                                          --
--                               GNATcoverage                               --
--                                                                          --
--                     Copyright (C) 2008-2024, AdaCore                     --
--                                                                          --
-- GNATcoverage is free software; you can redistribute it and/or modify it  --
-- under terms of the GNU General Public License as published by the  Free  --
-- Software  Foundation;  either version 3,  or (at your option) any later  --
-- version. This software is distributed in the hope that it will be useful --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
------------------------------------------------------------------------------

--  Instrumentation of a C source file

with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Finalization;

with Namet; use Namet;

with GNATCOLL.VFS; use GNATCOLL.VFS;

with Clang.CX_Source_Location; use Clang.CX_Source_Location;
with Clang.Index;              use Clang.Index;
with Clang.Rewrite;            use Clang.Rewrite;

with Diagnostics;        use Diagnostics;
with Files_Handling;     use Files_Handling;
with Files_Table;        use Files_Table;
with Instrument.C_Utils; use Instrument.C_Utils;
with Instrument.Common;  use Instrument.Common;
with Logging;
with System;

package Instrument.C is

   Clang_Trace : constant Logging.GNATCOLL_Trace :=
     Logging.Create_Trace ("CLANG_DIAGNOSTICS");
   --  Trace meant to output diagnostics emitted by clang, for which we don't
   --  necessarily want to generate a warning / error.

   type C_Family_Instrumenter_Type is abstract new Language_Instrumenter
   with record
      Instr_Mode : Instrumentation_Mode;

      RTS_Source_Dirs : File_Vectors.Vector;
      --  List of source directories in the coverage project. Used to give
      --  access to its C headers from the C/C++ instrumenter.
   end record;
   --  Common instrumentation primitives for C/C++

   overriding
   procedure Instrument_Unit
     (Self               : in out C_Family_Instrumenter_Type;
      Unit_Name          : String;
      Prj                : in out Prj_Desc;
      Files_Of_Interest  : File_Sets.Set;
      Instrumented_Files : File_Sets.Set);

   overriding
   procedure Auto_Dump_Buffers_In_Main
     (Self        : in out C_Family_Instrumenter_Type;
      Filename    : GNATCOLL.VFS.Virtual_File;
      Dump_Config : Any_Dump_Config;
      Prj         : in out Prj_Desc);

   overriding
   procedure Replace_Manual_Indications
     (Self                 : in out C_Family_Instrumenter_Type;
      Prj                  : in out Prj_Desc;
      Source               : GNATCOLL.VFS.Virtual_File;
      Has_Dump_Indication  : out Boolean;
      Has_Reset_Indication : out Boolean);
   --  Preprocess Source and look through the text content of the preprocessed
   --  file looking for manual dump/reset indications. For C-like languages,
   --  the expected indication are comments alone on their line:
   --
   --  /* GNATCOV_DUMP_BUFFERS */
   --
   --  or
   --
   --  /* GNATOV_RESET_BUFFERS */
   --
   --  When one is found the text of the file is modified: the line is replaced
   --  by a call to the manual dump/reset procedure and an extern declaration
   --  for the procedure is put at the beginning of the file.
   --
   --  Is_Main has no effect for C-like languages.

   overriding
   procedure Emit_Dump_Helper_Unit_Manual
     (Self        : in out C_Family_Instrumenter_Type;
      Dump_Config : Any_Dump_Config;
      Prj         : in out Prj_Desc);
   --  Emit the dump helper unit

   overriding
   procedure Emit_Buffers_List_Unit
     (Self        : C_Family_Instrumenter_Type;
      Instr_Units : Unit_Project_Maps.Map;
      Prj         : in out Prj_Desc);

   overriding
   function Emit_Buffers_List_Unit
     (Self           : C_Family_Instrumenter_Type;
      Buffer_Symbols : String_Sets.Set;
      Prj            : in out Prj_Desc) return Compilation_Unit;

   overriding
   function Buffer_Unit
     (Self : C_Family_Instrumenter_Type; CU : Compilation_Unit; Prj : Prj_Desc)
      return Compilation_Unit;

   overriding
   function Dump_Manual_Helper_Unit
     (Self : C_Family_Instrumenter_Type; Prj : Prj_Desc)
      return Compilation_Unit;

   overriding
   function Dump_Helper_Unit
     (Self : C_Family_Instrumenter_Type; CU : Compilation_Unit; Prj : Prj_Desc)
      return Compilation_Unit;

   overriding
   function Has_Main
     (Self     : in out C_Family_Instrumenter_Type;
      Filename : Virtual_File;
      Prj      : in out Prj_Desc) return Boolean;

   function Get_Main_File
     (Self : C_Family_Instrumenter_Type; Unit_Name : String)
      return Virtual_File;

   overriding
   procedure For_All_Part
     (Self      : in out C_Family_Instrumenter_Type;
      Unit_Name : String;
      Process   : access procedure (Filename : Virtual_File));

   function Extern_Prefix (Self : C_Family_Instrumenter_Type) return String
   is ("extern ");
   --  Return the prefix for declarations and definitions so have C linkage

   type C_Instrumenter_Type is new C_Family_Instrumenter_Type with null record;
   --  Instrumentation primitives for C

   overriding
   function Language (Self : C_Instrumenter_Type) return Src_Supported_Language
   is (Switches.C_Language);

   function Create_C_Instrumenter
     (Instr_Mode : Instrumentation_Mode; RTS_Source_Dirs : File_Vectors.Vector)
      return C_Instrumenter_Type
   is (C_Instrumenter_Type'
         (Instr_Mode => Instr_Mode, RTS_Source_Dirs => RTS_Source_Dirs));
   --  Create a C instrumenter. See the definition of the
   --  Language_Instrumenter type for the arguments semantic.

   type CPP_Instrumenter_Type is new C_Family_Instrumenter_Type
   with null record;
   --  Instrumentation primitives for C++

   overriding
   function Language
     (Self : CPP_Instrumenter_Type) return Src_Supported_Language
   is (Switches.CPP_Language);

   overriding
   function Extern_Prefix (Self : CPP_Instrumenter_Type) return String
   is ("extern ""C"" ");

   function Create_CPP_Instrumenter
     (Instr_Mode : Instrumentation_Mode; RTS_Source_Dirs : File_Vectors.Vector)
      return CPP_Instrumenter_Type
   is (CPP_Instrumenter_Type'
         (Instr_Mode => Instr_Mode, RTS_Source_Dirs => RTS_Source_Dirs));
   --  Create a C++ instrumenter. See the definition of the
   --  Language_Instrumenter type for the arguments semantic.

   type Instr_Scheme_Type is
     (Instr_Stmt,
      Instr_After_For_Init,
      Instr_Expr,
      Instr_In_Compound,
      Instr_Prefixed_CXXMemberCallExpr,
      Instr_StructField_CallExpr,
      Instr_CallInit_ConstructExpr);
   --  Depending on the statement construct, we can instrument it either with
   --  another statement right before (Instr_Stmt), which is the case for most
   --  statements:
   --
   --    int a = 1;
   --
   --  will become:
   --
   --    witness;
   --    int a = 1;
   --
   --  Instr_After_For_Init places the range witness after the init-statement
   --  so it runs only if initialization completes. After Fix_CXX_For_Ranges,
   --
   --    for (auto xs = f(); auto x : xs) {}
   --
   --  becomes
   --
   --    {
   --      witness_init();
   --      auto xs = f();
   --      witness_range();
   --      for (auto x : xs) {}
   --    }
   --
   --  Sometimes we have to augment instead the underlying expression
   --  (Instr_Expr, when it is a statement expression):
   --
   --    while (a = 2) {}
   --
   --  will become:
   --
   --    while (witness, a = 2) {}
   --
   --  Here, we can't have the witness call go before the while, as there could
   --  very well be a goto pointing inside the loop, making it skip the
   --  execution of the witness statement, but we would still be executing the
   --  condition of the loop on the second iteration.
   --
   --  Instr_In_Compound:
   --    shall be used with a Compound Statement only. The specificity of a
   --    compound statement is that it is delimited by brackets. Using this
   --    scheme, the instrumentation will insert a witness statement *just*
   --    after the opening bracket. This is used for Function coverage, and
   --    particularly useful for functions with empty bodies in which it is not
   --    possible to refer to the body's first statement to insert a witness
   --    statement before it.
   --
   --  Instr_Prefixed_CXXMemberCallExpr:
   --    is expected to be used on C++ prefixed method calls like `foo.bar()`
   --    or `foo->bar()`. It will be instrumented using a generic templated
   --    witness to conserve the execution order of witnesses in method call
   --    chains. Note that NON-prefixed method calls are handled like simple
   --    functions.
   --
   --  Instr_CallInit_ConstructExpr:
   --    expected to be used on C++ ConstructExprs that are in CallInit
   --    VarDecls (i.e. `Foo foo(args)`). The instrumentation will add a
   --    pointer declaration before it.
   --
   --    Example:
   --
   --    Foo a(args);
   --
   --    becomes
   --
   --    Foo *witness_x(witness_call(...) ? nullptr : nullptr), a(args);

   type C_Source_Statement is record
      LL_SCO : Nat;
      --  Low-level SCO id of statement

      Kind : SCO_Kind := Statement;

      Instr_Scheme : Instr_Scheme_Type;
      --  How should the statement be instrumented. See documentation of
      --  Instr_Scheme_Type.

      Statement : Cursor_T;
      --  Statement node
   end record;

   type C_Source_Decision is record
      LL_SCO : Nat;
      --  Low-level SCO id of decision

      Decision : Cursor_T;
      --  Decision expression

      State : Unbounded_String;
      --  Name of MC/DC state local variable
   end record;

   type C_Source_Condition is record
      LL_SCO : Nat;
      --  Low-level SCO id of condition

      Condition : Cursor_T;
      --  Condition expression

      State : Unbounded_String;
      --  Name of MC/DC state local variable

      First : Boolean;
      --  True if this condition is the first one in its decision
   end record;

   package Source_Statement_Vectors is new
     Ada.Containers.Vectors (Natural, C_Source_Statement);
   package Source_Decision_Vectors is new
     Ada.Containers.Vectors (Natural, C_Source_Decision);
   package Source_Condition_Vectors is new
     Ada.Containers.Vectors (Natural, C_Source_Condition);

   package Block_Vectors is new
     Ada.Containers.Vectors
       (Index_Type   => Positive,
        Element_Type => Source_Statement_Vectors.Vector,
        "="          => Source_Statement_Vectors."=");

   type C_Instrumented_Entities is record
      Buffers_Index : Natural := 0;
      --  1-based index of the set of coverage buffers for this source file. We
      --  allow 0 while it is uninitialized. Once all instrumented entities are
      --  known, we allocate coverage buffers (UIC.Allocated_Bits) and
      --  initialize Buffers_Index at the same time.

      Blocks     : Block_Vectors.Vector;
      Decisions  : Source_Decision_Vectors.Vector;
      Conditions : Source_Condition_Vectors.Vector;
      --  Statements, decisions and conditions (for MC/DC) to be instrumented
   end record;
   --  Coverage buffer information for a given source file

   package C_Instrumented_Entities_Maps is new
     Ada.Containers.Ordered_Maps
       (Key_Type     => Valid_Source_File_Index,
        Element_Type => C_Instrumented_Entities);
   --  Mapping from source files to all the entities to be instrumented in that
   --  source file.

   type Pass_Kind is abstract tagged private;
   type Pass_Kind_Acc is access all Pass_Kind'Class;
   --  As we want to keep some information about coverage obligations inside
   --  macro expansions (mainly to make the reporting of such coverage
   --  obligations clearer), the instrumentation of a C source file is done in
   --  2 passes:
   --
   --    * The first pass consists in recording preprocessing information. We
   --      will be able to record when a macro expansion occurs (and save the
   --      adequate information, e.g. the name of the expanded macro) and save
   --      actual source locations (we lose the column numbering when working
   --      with unpreprocessed code). Still, we are unable to instrument code
   --      in this pass (we would not be able to instrument expanded code).
   --      This leads to the second pass...
   --
   --    * The second pass consists in emitting SCOs and instrumenting the
   --      source (and works on the preprocessed source code). The SCOs
   --      designates presumed preprocessed source locations (i.e. preprocessed
   --      slocs that account for line directives). This pass also complete
   --      the preprocessing information with actual preprocessed source
   --      locations (to get an actual text of the obligation when producing a
   --      coverage report).
   --
   --  The two "passes" are intrisincally related: as we map preprocessing
   --  information over SCO ids, we need them to be consistent and identical in
   --  both passes, and thus to traverse the AST in the exact same way.
   --
   --  They thus run the same code with a few tweaks:
   --
   --     * The first pass only records preprocessing information and does not
   --       implement any of the instrumentation code.
   --
   --     * The second pass instruments the code.
   --
   --  Note that both passes fill the SCO_Table, but in the first pass, it is
   --  just done to track SCO ids. All of its content is discarded at the end
   --  of the first pass.
   --
   --  Also note that the first pass preprocesses the code internally with
   --  clang, but the second pass uses a preprocessed version of the code
   --  produced by the user's preprocessor. To have the same AST in the end, we
   --  make the assumption that we can emulate the user's preprocessor with
   --  clang (with the right set of flags, to override clang's preprocessor
   --  defaults). If this assumption does not hold, then we will probably get a
   --  different AST for both passes. For that reason, we make a consistency
   --  check after having ran both passes: if it does not hold, we will simply
   --  discard the preprocessed information recorded by the first pass, and
   --  produce a degraded report.

   package LL_SCO_PP_Info_Maps is new
     Ada.Containers.Ordered_Maps (Key_Type => Nat, Element_Type => PP_Info);

   function Split_Args (Args : Unbounded_String) return String_Vectors.Vector;
   --  Split a comma-separated list of arguments

   procedure Import_Options
     (Self         : in out Analysis_Options;
      Instrumenter : C_Family_Instrumenter_Type'Class;
      Prj          : Prj_Desc;
      Filename     : String);
   --  Shortcut to call Import_From_Project, and Import_From_Args on the
   --  --c-opts/--c++-opts option.

   --  In data structures holding ``Source_File_Index`` values before,
   --  ``No_Source_File`` means that a source file is not of interest (we
   --  should not compute its code covearge).

   package Source_Of_Interest_Maps is new
     Ada.Containers.Ordered_Maps
       (Key_Type     => Virtual_File,
        Element_Type => Source_File_Index,
        "<"          => GNATCOLL.VFS."<",
        "="          => "=");

   type File_Scope_Type is record
      Scope_Entities       : Scope_Entities_Tree;
      File_Scope_Entity    : Scope_Entities_Trees.Cursor;
      Current_Scope_Entity : Scope_Entities_Trees.Cursor;
   end record;
   --  Store scope entities and the currently traversed scope

   package Scopes_In_Files_Map is new
     Ada.Containers.Ordered_Maps
       (Key_Type     => Source_File_Index,
        Element_Type => File_Scope_Type);
   --  Mapping from a source file to the tree of scopes opened within it. The
   --  root of each tree is the scope corresponding to the file itself in which
   --  all its scopes are stored.

   type Relocated_SCO_Info is record
      LL_SCO : Nat;
      --  Low level SCO that was relocated

      Start_Loc, End_Loc : Source_Location_T;
      --  Clang locations for the first and last tokens of the SCO, in the
      --  included file.

      SFI : Source_File_Index;
      --  File containing the parent scope, to which the SCO was relocated

      Line : Natural;
      --  Line, in SFI, of the inclusion directive through which the SCO was
      --  relocated.
   end record;
   --  Information about a low level SCO relocated to the inclusion point of
   --  its parent scope, pending the deferred column assignment. See the
   --  documentation of Instrument.C.Relocate_SCO for the rationale, and
   --  Squash_Relocated_SCO_Columns for the column assignment logic.

   package Relocated_SCO_Info_Vectors is new
     Ada.Containers.Vectors (Positive, Relocated_SCO_Info);

   type C_Unit_Inst_Context is new Instrument.Common.Unit_Inst_Context
   with record
      TU       : Translation_Unit_T;
      CIdx     : Index_T;
      Rewriter : Rewriter_T;

      Instrumented_Entities : C_Instrumented_Entities_Maps.Map;
      --  Statements, decisions and (for MC/DC) conditions to be
      --  instrumented.

      MCDC_State_Declaration_Node : Cursor_T;
      --  Where should MCDC state declaration be inserted (the beginning of
      --  the procedure).

      Options : Analysis_Options;
      --  Configuration for the preprocessor/parser when working on this
      --  source file.

      Pass : Pass_Kind_Acc;
      --  Current pass. See the Pass_Kind documentation for more details.

      LL_Macro_Info_Map : LL_SCO_PP_Info_Maps.Map;
      --  Macro information for low level SCOs

      LL_Include_Info_Map : LL_SCO_PP_Info_Maps.Map;
      --  Inclusion information for low level SCOs

      Relocated_SCOs : Relocated_SCO_Info_Vectors.Vector;
      --  Low level SCOs relocated to the inclusion point of their parent
      --  scope, for which columns are assigned after the traversal, see
      --  Squash_Relocated_SCO_Columns.

      Files_Of_Interest        : File_Sets.Set;
      Sources_Of_Interest_Info : Source_Of_Interest_Maps.Map;
      --  Records for each source file processed during the instrumentation
      --  whether it is a source of interest, and some properties if it is.

      Allocated_Bits : Allocated_Bits_Vectors.Vector;
      --  Allocated bits in coverage buffers for low-level SCOs. We allocate
      --  one set of coverage buffers per source file, i.e. one per entry in
      --  Instrumented_Entities.

      CUs : Created_Unit_Maps.Map;
      --  Compilation units created while instrumenting this source file.
      --  Initialized when calling Process_Low_Level_SCOs in
      --  Instrument_Source_File.

      Scopes : Scopes_In_Files_Map.Map := Scopes_In_Files_Map.Empty_Map;
      --  Mapping between a file's SFI and the scopes containing SCOs
      --  defined within that file. The SCOs located in imported files
      --  are traversed during the instrumentation of the importing file
      --  after preprocessing. This is needed in order to keep track of
      --  which scope was originally opened in which file.

      Current_File_Scope : Source_File_Index;
      --  Source file in which the last scope encountered was opened

      Instrumented_CXX_For_Ranges : Cursor_Vectors.Vector;
      --  List of instrumented for ranges. For an explanation of why we need
      --  to store these, see the documentation of the Fix_CXX_For_Ranges
      --  subprogram.

      Block_Stack : Block_Vectors.Vector;
      --  Currently processed blocks (blocks can nest in the source,
      --  when e.g. we have a lambda expression).

   end record;

   type C_Source_Rewriter is tagged limited private;
   --  Helper object to instrument a source file

   function Is_Source_Of_Interest
     (UIC : in out C_Unit_Inst_Context; Sloc : Source_Location_T)
      return Boolean;
   --  Track the source file that Sloc references in UIC.Sources_Of_Interest.
   --  Return whether this source file is a source of interest.

   function C_String_Literal (Str : String) return String;
   --  Turn Str into the corresponding C string literal. For instance:
   --
   --    C_String_Literal ("foo") = """foo"""
   --    C_String_Literal ("a\b") = """a\\b"""
   --    C_String_Literal ("a\b") = """a\\b"""
   --    C_String_Literal ("a""b") = """a\""b"""

   procedure Iterate_Comments
     (Filename : String;
      Lang     : Some_Language;
      Process  :
        not null access procedure
          (Comment : Unbounded_String; First, Last : Source_Location));
   --  Call Process on every comment that Filename contains, in source order.
   --  Comment is the full spelling of the comment, including its delimiters,
   --  and First .. Last is its extent, Last designating the first character
   --  past it.
   --
   --  Filename is analyzed as Lang, on its own: clang's single-file mode
   --  inhibits the processing of #include directives, so this needs none of
   --  the compiler switches of the project and stays cheap.
   --
   --  We only ever tokenize the result, and clang_tokenize re-lexes the raw
   --  source range rather than replaying the preprocessor. Two things follow:
   --  an incomplete parse is harmless (missing headers included), and comments
   --  are reported wherever they sit, including in the blocks that conditional
   --  directives exclude.

   procedure Iterate_Source_Annotations
     (Filename : String;
      Lang     : Some_Language;
      Process  :
        access procedure
          (Annot : ALI_Annotation; Span : Slocs.Local_Source_Location_Range));
   --  Call Process for each in-source GNATCOV_* annotation comment that
   --  Filename contains, in source order. Lang is the language to analyze
   --  Filename as.
   --
   --  Span designates the comment itself, i.e. the very text that materializes
   --  the annotation. Note that its Last_Sloc is exclusive: it designates the
   --  first character past the comment.
   --
   --  Unlike Populate_Annotations above, this parses Filename on its own, with
   --  clang's single-file mode: it needs none of the compiler switches of the
   --  project, it reports locations in the original file rather than in a
   --  preprocessed one, and, because tokenization re-lexes the raw source, it
   --  also sees annotations sitting in code that conditional preprocessor
   --  directives would exclude. Comments are still found by clang's own lexer,
   --  so what we extract is exactly what the instrumenter would honour.
   --
   --  Comments that are not valid Xcov annotations are skipped, with a
   --  warning.

   function Clang_Target_Switches
     (Lang             : C_Family_Language;
      Compiler_Driver  : String;
      Compiler_Options : String_Vectors.Vector;
      Output_Dir       : String) return String_Vectors.Vector;
   --  Return the switches that make libclang parse code with the data model
   --  of Compiler_Driver when it compiles Lang sources with Compiler_Options.
   --  Output_Dir is used to store a temporary file. Return an empty vector,
   --  and warn once per process, if the target cannot be determined or if
   --  libclang does not support it.

private

   function Find_Instrumented_Entities
     (UIC : aliased in out C_Unit_Inst_Context'Class;
      SFI : Valid_Source_File_Index)
      return C_Instrumented_Entities_Maps.Reference_Type
   with Pre => UIC.Instrumented_Entities.Contains (SFI);
   --  Return a reference to the UIC.Instrumented_Entities entry
   --  corresponding to the source file that SFI designates.

   type Pass_Kind is abstract tagged null record;

   procedure Append_SCO
     (Pass               : Pass_Kind;
      UIC                : in out C_Unit_Inst_Context'Class;
      N                  : Cursor_T;
      C1, C2             : Character;
      From, To           : Source_Location;
      Last               : Boolean;
      Pragma_Aspect_Name : Name_Id := Namet.No_Name)
   is null;

   procedure Enter_Scope
     (Pass : Pass_Kind; UIC : in out C_Unit_Inst_Context'Class; N : Cursor_T)
   is null;

   procedure Exit_Scope
     (Pass : Pass_Kind; UIC : in out C_Unit_Inst_Context'Class)
   is null;

   procedure Instrument_Statement
     (Pass         : Pass_Kind;
      UIC          : in out C_Unit_Inst_Context'Class;
      LL_SCO       : Nat;
      Insertion_N  : Cursor_T;
      Instr_Scheme : Instr_Scheme_Type;
      Kind         : SCO_Kind := Statement)
   is null;

   procedure Instrument_Decision
     (Pass     : Pass_Kind;
      UIC      : in out C_Unit_Inst_Context'Class;
      LL_SCO   : Nat;
      Decision : Cursor_T;
      State    : Unbounded_String)
   is null;

   procedure Instrument_Condition
     (Pass      : Pass_Kind;
      UIC       : in out C_Unit_Inst_Context'Class;
      LL_SCO    : Nat;
      Condition : Cursor_T;
      State     : Unbounded_String;
      First     : Boolean)
   is null;

   procedure Insert_MCDC_State
     (Pass       : Pass_Kind;
      UIC        : in out C_Unit_Inst_Context'Class;
      Name       : String;
      MCDC_State : out Unbounded_String)
   is null;

   procedure Insert_Text_Before_Token
     (Pass : Pass_Kind;
      UIC  : C_Unit_Inst_Context'Class;
      Loc  : Source_Location_T;
      Text : String)
   is null;

   procedure Insert_Text_Before
     (Pass : Pass_Kind;
      UIC  : C_Unit_Inst_Context'Class;
      Loc  : Source_Location_T;
      Text : String)
   is null;

   procedure Insert_Text_After
     (Pass : Pass_Kind;
      UIC  : C_Unit_Inst_Context'Class;
      Loc  : Source_Location_T;
      Text : String)
   is null;

   procedure Report
     (Pass : Pass_Kind;
      Node : Cursor_T;
      Msg  : String;
      Kind : Report_Kind := Diagnostics.Warning)
   is null;

   procedure Register_CXX_For_Range
     (Pass : Pass_Kind; UIC : in out C_Unit_Inst_Context'Class; N : Cursor_T)
   is null;
   --  See the documentation of Fix_CXX_For_Ranges

   procedure Start_Statement_Block
     (Pass : Pass_Kind; UIC : in out C_Unit_Inst_Context'Class)
   is null;

   procedure End_Statement_Block
     (Pass : Pass_Kind; UIC : in out C_Unit_Inst_Context'Class)
   is null;

   type C_Source_Rewriter is limited new Ada.Finalization.Limited_Controlled
   with record
      CIdx     : Index_T := Index_T (System.Null_Address);
      TU       : Translation_Unit_T := null;
      Rewriter : Rewriter_T := Rewriter_T (System.Null_Address);
      --  Structures that should be freed after rewriting

      Extern_Insertion_Location : Source_Location_T;
      --  Where we can insert extern declarations in the file being rewritten.
      --  Such declarations must go before being used, so this should
      --  correspond to the first rewritable location.

      Output_Filename : GNATCOLL.VFS.Virtual_File;
   end record;

   overriding
   procedure Initialize (Self : in out C_Source_Rewriter);
   overriding
   procedure Finalize (Self : in out C_Source_Rewriter);

end Instrument.C;
