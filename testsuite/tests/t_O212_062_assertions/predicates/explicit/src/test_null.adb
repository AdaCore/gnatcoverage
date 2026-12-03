pragma Assertion_Policy (Check);
pragma Unsuppress (All_Checks);

with Pkg;

procedure Test_Null is
begin
   null;
end Test_Null;

--# pkg.ads
-- /static_pred/  l+ ## 0
-- /dynamic_pred/ l! ## a-
--
--%opts: !--instrument-ghost
-- /is_valid/   l. ## 0
-- /ghost_pred/ l+ ## 0
--
--%opts: --instrument-ghost
-- /is_valid/   l- ## s-
-- /ghost_pred/ l! ## a-
