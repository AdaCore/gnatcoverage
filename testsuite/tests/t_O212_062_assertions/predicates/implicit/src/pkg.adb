package body Pkg is

   function Is_Valid (I : Integer) return Boolean is
   begin
      return I mod 2 = 0; -- # is_valid
   end Is_Valid;

end Pkg;
