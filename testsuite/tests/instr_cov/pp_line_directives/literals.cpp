// Comment delimiters in ordinary literals must not affect lexical state.
const char *opening = "/*";
const char *closing = "*/";
const char *escaped = "\" /* \\";
const char quote = '\'';
const char slash = '/', double_quote = '"', backslash = '\\';
const char *identifierR = "/*";
// /* does not open a block comment.
/*
# 410 "not-a-source.c" 2
# 410 "not-a-source.c" 3
*/
// Quotes and /* inside a comment have no significance.
/* " /* */ const char *after = "*/"; /* another */ /* last
# 410 "not-a-source.c"
*/
const char *raw = R"(
/*
# 410 "not-a-source.c" 3
*/
)";
const char *custom = u8R"tag(
)wrong"
# 410 "not-a-source.c" 3
" /* */
)tag";
const int separated = 1'000;
/*
# 410 "not-a-source.c" 3
*/
int
main ()
{
  int a = 0;
  int b = 0;
  return a + b;
}
