with Ada.Text_IO; use Ada.Text_IO;
with Interfaces.C; use Interfaces.C;

procedure Main is
   function C_Check (I : int) return int;
   pragma Import (C, C_Check, "c_check");
   function CPP_Check (I : int) return int;
   pragma Import (C, CPP_Check, "cpp_check");
begin
   if C_Check (1) = 1 and then CPP_Check (0) = 0 then
      Put_Line ("OK");
   else
      Put_Line ("unexpected");
   end if;
end Main;
