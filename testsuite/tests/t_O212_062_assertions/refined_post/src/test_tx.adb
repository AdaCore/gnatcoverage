with Pkg;     use Pkg;
with Support; use Support;

procedure Test_TX is
begin
   Assert (F (-25) = -1);
end Test_TX;

--# pkg.adb
--  /cond-1/ l! ## dF-
--  /cond-2/ l! ## d-
--
--%cov: --level=stmt\+decision$
--  /post/ l. ## 0
--
--%cov: --level=stmt\+decision\+atc
--  /post/ l+ ## 0
