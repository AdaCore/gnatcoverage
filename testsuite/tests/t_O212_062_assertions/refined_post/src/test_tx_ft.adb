with Pkg;     use Pkg;
with Support; use Support;

procedure Test_TX_FT is
begin
   Assert (F (-25) = -1);
   Assert (F (0) = 0);
end Test_TX_FT;

--# pkg.adb
--  /cond-1/ l+ ## 0
--  /cond-2/ l! ## dF-
--
--%cov: --level=stmt\+decision$
--  /post/ l. ## 0
--
--%cov: --level=stmt\+decision\+atc
--  /post/ l+ ## 0
