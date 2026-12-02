with Silent_Last_Chance;
with Ada.Assertions;

with Pkg;

--  See cons_false.txt

procedure Test_False2
is
   use Pkg;
begin
   begin
      declare
         Dummy : constant Rec2 := Make_Rec (False);
      begin
         null;
      end;
   exception
      when Ada.Assertions.Assertion_Error => null;
   end;
end Test_False2;

--# pkg.adb
-- /dummy/ l- ## s-
