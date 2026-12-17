int
main (void)
{
  int values[] = { 1, 2, 3 };
  int total = 0;
  for (int &sum = total; auto value : values)
    sum += value;
  return total != 6;
}
