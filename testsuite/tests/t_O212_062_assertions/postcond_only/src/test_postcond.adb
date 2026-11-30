with Postcond;
with Postcond2012;

--  Test that the only coverage information that is reported for assertions
--  is that concerning the postcondition.

procedure Test_Postcond is
begin
   Postcond;
   Postcond2012;
end Test_Postcond;

--# postcond.adb
-- /pre_asp/   l. ## 0
-- /post_asp/  l- ## a-
-- /post_prag/ a=>l+, c=>l! ## a=>0, c=>ac!:"I = 0"
-- /pre_prag/  l. ## 0
-- /b_ret/     l+ ## 0
-- /c_post/    l+ ## 0
-- /c_rpost/   a=>l+, c=>l! ## a=>0, c=>ac!:"C'Result = 1"
-- /assert/    l. ## 0
-- /ko/        l- ## s-
-- /stmt/      l+ ## 0
--
--%cov: --level=stmt --postcond-only
-- /c_ret/  l+ ## 0
--%cov: --level=stmt\+atc --postcond-only
-- /c_ret/  l+ ## 0
--%cov: --level=stmt\+atcc --postcond-only
-- /c_ret/  l+ ## 0
--
--%cov: --level=stmt\+decision\+atc --postcond-only
-- /c_ret/  l! ## dF-
--%cov: --level=stmt\+decision\+atcc --postcond-only
-- /c_ret/  l! ## dF-
--
--%cov: --level=stmt\+(uc_)?mcdc\+atcc --postcond-only
-- /c_ret/  l! ## dF-

--# postcond2012.adb
-- /post_a/  a=>l+, c=>l? ## a=>0, c=>a?
-- /a_body/  l+ ## 0
-- /stmt/    l+ ## 0
