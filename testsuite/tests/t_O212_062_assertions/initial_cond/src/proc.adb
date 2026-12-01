pragma Ada_2012;
pragma Assertion_Policy (Check);

procedure Proc (N : Natural; P : access procedure) is

   package Pkg
      with Initial_Condition => Count = 1 -- # initial_cond
   is
      Count : Natural := 0;               -- # stmt
   end Pkg;

begin
   while Pkg.Count < N loop               -- # stmt
      P.all;                              -- # stmt
      Pkg.Count := Pkg.Count + 1;         -- # stmt
   end loop;
end Proc;
