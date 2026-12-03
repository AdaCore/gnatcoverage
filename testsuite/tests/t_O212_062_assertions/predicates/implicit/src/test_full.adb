pragma Assertion_Policy (Check);
pragma Unsuppress (All_Checks);

with Pkg; use Pkg;

procedure Test_Full is
   I  : Integer := 0;
   V1 : T1 := I;
   V2 : T2 := I;
   V3 : T3 := T3 (I);
begin
   case I is

      --  The following ensures that, after instrumentation, T1 still has a
      --  Predicate that is treated as a Static_Predicate.

      when T1 =>
         I := I + 1;
      when others =>
         null;
   end case;
end Test_Full;

--# pkg.ads
-- /is_valid/     l+ ## 0
-- /static_pred/  l+ ## 0
-- /dynamic_pred/ l+ ## 0
