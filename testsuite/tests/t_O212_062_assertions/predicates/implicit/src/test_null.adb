pragma Assertion_Policy (Check);
pragma Unsuppress (All_Checks);

with Pkg;

procedure Test_Null is
begin
   null;
end Test_Null;

--# pkg.ads
-- /is_valid/     l- ## s-
-- /static_pred/  l+ ## 0
-- /dynamic_pred/ l! ## a-
