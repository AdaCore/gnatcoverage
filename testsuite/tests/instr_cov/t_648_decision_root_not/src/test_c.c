#include <stdbool.h>
#include <stdio.h>

void
root_not (bool a, bool b)
{
  if (!(         // # not-start
        a && b)) // # decision
    {
      puts ("root_not");
    }
}

void
root_par (bool a, bool b)
{
  if ((          // # nothing
        a && b)) // # par-start
    {
      puts ("root_par");
    }
}

int
main (void)
{
  root_not (true, false);
  root_par (true, true);

  return 0;
}

//# test_c.c
// /not-start/    l! ## dF-
// /decision/     l! ## 0
//
// /nothing/      l+ ## 0
// /par-start/    l! ## dF-
