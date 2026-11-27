with Pkg;     use Pkg;
with Support; use Support;

procedure Test_All is
begin
   Assert (F (-25) = -1);
   Assert (F (0) = 0);
   Assert (F (42) = 1);
end Test_All;

--# pkg.adb
--  /cond-1/ l+ ## 0
--  /cond-2/ l+ ## 0
--
--%cov: --level=stmt\+decision$
--  /post/ l. ## 0
--
--%cov: --level=stmt\+decision\+atc
--  /post/ l+ ## 0
