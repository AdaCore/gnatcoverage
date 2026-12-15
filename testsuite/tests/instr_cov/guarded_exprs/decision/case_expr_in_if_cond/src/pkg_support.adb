pragma Ada_2012;

package body Pkg_Support is
   function To_Boolean (I : Integer) return Boolean is (I /= 0);
   function To_Integer (B : Boolean) return Integer is (Boolean'Pos (B));
end Pkg_Support;
