pragma Ada_2022;
pragma Assertion_Policy (Check);

package Pkg is

   type Rec1 is private;                                     -- # rec_decl
   type Rec2 is private;                                     -- # rec_decl

   function Make_Rec (B : Boolean) return Rec1;
   function Make_Rec (B : Boolean) return Rec2;

   procedure Dummy;

private

   type Rec1 is record                                       -- # rec_def
      B : Boolean := True;                                   -- # rec_b
   end record                                                -- # rec_end
   with Type_Invariant => B;                                 -- # type_inv
   --  Record with a type invariant expressed as an aspect

   type Rec2 is record                                       -- # rec_def
      B : Boolean := True;                                   -- # rec_b
   end record                                                -- # rec_end
   with Invariant => B;                                      -- # type_inv

   function Make_Rec (B : Boolean) return Rec1 is ((B => B)); -- # return
   function Make_Rec (B : Boolean) return Rec2 is ((B => B)); -- # return

end Pkg;
