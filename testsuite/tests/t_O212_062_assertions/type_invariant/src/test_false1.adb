with Silent_Last_Chance;
with Ada.Assertions;

with Pkg;

--  See cons_false.txt

procedure Test_False1
is
   use Pkg;
begin
   begin
      declare
         Dummy : constant Rec1 := Make_Rec (False);
      begin
         null;
      end;
   exception
      when Ada.Assertions.Assertion_Error => null;
   end;
end Test_False1;

--# pkg.adb
-- /dummy/ l- ## s-
