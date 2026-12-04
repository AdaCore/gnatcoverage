pragma Ada_2022;
pragma Assertion_Policy (Check);
pragma Unsuppress (All_Checks);

package Pkg is

   function Is_Valid (I : Integer) return Boolean;

   subtype T1 is Integer
      with Predicate => T1 >= -10 and then T1 <= 10; -- # static_pred

   subtype T2 is Integer
      with Predicate => Is_Valid (Integer (T2));     -- # dynamic_pred

   --  Check that the dynamic predicate of T3 is correctly instrumented even
   --  T3 also has a static predicate (from T1).

   type T3 is new T1
      with Predicate => Is_Valid (Integer (T3));     -- # dynamic_pred

end Pkg;
