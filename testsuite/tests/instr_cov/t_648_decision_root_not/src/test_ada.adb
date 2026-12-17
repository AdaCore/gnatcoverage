with Ada.Text_IO; use Ada.Text_IO;

procedure Test_Ada is
   procedure Root_Not (A, B : Boolean) is
   begin
      --! format off
      if not (             -- # not-start
         A and then B)     -- # decision
      then
         Put_Line ("Root_Not");
      end if;
      --! format on
   end Root_Not;

   procedure Root_Par (A, B : Boolean) is
   begin
      --! format off
      if (                 -- # nothing
         A and then B)     -- # par-start
      then
         Put_Line ("Root_Not");
      end if;
      --! format on
   end Root_Par;
begin
   Root_Not (True, False);
   Root_Par (True, True);
end Test_Ada;

--# test_ada.adb
-- /not-start/    l! ## dF-
-- /decision/     l! ## 0
--
-- /nothing/      l+ ## 0
-- /par-start/    l! ## dF-
