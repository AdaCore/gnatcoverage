pragma Assertion_Policy (Check);
pragma Unsuppress (All_Checks);

with Pkg; use Pkg;

procedure Test_Full is
   V1 : T1 := 0;
   V2 : T2 := (1, 2);
   V3 : T3 := (1, 2);
begin
   null;
end Test_Full;

--# pkg.ads
-- /static_pred/  l+ ## 0
-- /dynamic_pred/ l+ ## 0
--
--%opts: !--instrument-ghost
-- /is_valid/   l. ## 0
-- /ghost_pred/ l+ ## 0
--
--%opts: --instrument-ghost
-- /is_valid/   l+ ## 0
-- /ghost_pred/ l+ ## 0
