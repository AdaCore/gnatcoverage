const char *s = R"tag(
/*
# 409 "fake.cpp"
)wrong"
)tag";
int
main ()
{
  int a = 0;
  int b = 0;
  return a + b;
}
