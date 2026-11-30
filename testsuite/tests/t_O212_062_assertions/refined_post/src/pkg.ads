pragma Ada_2012;

package Pkg is
   function F (I : Integer) return Integer
   with Post => F'Result in -1 .. 1;
end Pkg;
