pragma Ada_2012;
pragma Assertion_Policy (Check);

package body Pkg is

   function F (I : Integer) return Integer
     with Refined_Post => F'Result >= -1 and then F'Result <= 1  -- # post
   is
   begin
      return
        (if I in Integer'First .. -1                             -- # cond-1
         then -1
         elsif I = 0                                             -- # cond-2
         then 0
         else 1);
   end F;

end Pkg;
