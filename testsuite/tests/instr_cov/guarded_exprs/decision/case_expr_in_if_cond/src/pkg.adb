pragma Ada_2022;

with Pkg_Support; use Pkg_Support;

package body Pkg is
   function Foo (A : Animal) return String is
   begin
      if To_Boolean                                -- # if
        (case A is                                 -- # case
            when Dog | Cat => To_Integer (True),   -- # when_dog_cat
            when Cow       => To_Integer (False))  -- # when_cow
      then
         return "pet";                             -- # return_pet
      else
         return "cattle";                          -- # return_cattle
      end if;
   end Foo;
end Pkg;
