pragma Assertion_Policy (Check);
pragma Ada_2022;

with Ada.Assertions;

procedure Postcond
is
    function A (I : Integer) return Integer
        with Pre  => I /= 0,                              -- # pre_asp
             Post => A'Result /= 0;                       -- # post_asp

    function A (I : Integer) return Integer is
    begin
        return I;                                         -- # ko
    end A;

    --  Same contracts, expressed as pragmas rather than as aspects

    function B (I : Integer) return Integer;
    pragma Precondition (I /= 0);                         -- # pre_prag
    pragma Postcondition (B'Result /= 0 or else I = 0);   -- # post_prag

    function B (I : Integer) return Integer is
    begin
        return I;                                         -- # b_ret
    end B;

    package Pkg is
       type Rec_Root is tagged record I : Integer; end record; -- # stmt

       function Primitive (Self : Rec_Root) return Integer
       with Pre'Class  => Self.I /= 0,                    -- # pre_asp
            Post'Class => Primitive'Result /= 0;          -- # post_asp
    end Pkg;

    package body Pkg is
       function Primitive (Self : Rec_Root) return Integer is
       begin
           return Self.I;                                 -- # ko
       end Primitive;
    end Pkg;

    package Pkg2 is
       function C (I : Integer) return Integer
       with Post => C'Result in -1 .. 1;                          -- # c_post
    end Pkg2;

    package body Pkg2 is
       function C (I : Integer) return Integer
       with Refined_Post =>
         C'Result = -1 or else C'Result = 0 or else C'Result = 1  -- # c_rpost
       is
       begin
          return (if I < 0 then -1 elsif I = 0 then 0 else 1);    -- # c_ret
       end C;
    end Pkg2;

    F     : Boolean := False;                             -- # stmt
    Dummy : Integer := 0;                                 -- # stmt
    Res   : Integer := 0;                                 -- # stmt
    Rec   : Pkg.Rec_Root := (I => 0);                     -- # stmt
begin
    --  Evaluate B's postcondition to True through its first condition, so
    --  that the second one is left uncovered for ATCC.

    Res := B (1);                                         -- # stmt

    begin
        Dummy := B (0);                                   -- # stmt
    exception
        when Ada.Assertions.Assertion_Error => null;      -- # stmt
    end;

    --  Likewise for C

    Res := Pkg2.C (-1);
    Res := Pkg2.C (0);

    begin
        Res := Rec.Primitive;
    exception
        when Ada.Assertions.Assertion_Error => null;      -- # stmt
    end;

    begin
        pragma Assert (Dummy /= 0);                       -- # assert
        Dummy := A (0);                                   -- # ko
    exception
        when Ada.Assertions.Assertion_Error => null;      -- # stmt
    end;
end Postcond;
