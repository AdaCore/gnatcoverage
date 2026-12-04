pragma Ada_2022;
pragma Assertion_Policy (Check);
pragma Unsuppress (All_Checks);

package Pkg is

   function Is_Valid (I : Integer) return Boolean
   is (I in Integer) -- # is_valid
   with Ghost;

   type T1 is new Integer
   with
     Static_Predicate => T1 >= -10 and then T1 <= 10; -- # static_pred

   type T2 is record
      X, Y : Integer;
   end record
   with
     Ghost_Predicate =>
       Is_Valid (Integer (T2.X)) and then Is_Valid (T2.Y); -- # ghost_pred

   type T3 is record
      X, Y : Integer;
   end record
   with
     Dynamic_Predicate =>
       T3.X <= T3.Y; -- # dynamic_pred

end Pkg;
