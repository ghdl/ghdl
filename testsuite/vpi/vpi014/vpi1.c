#include <stdio.h>
#include <string.h>
#include <vpi_user.h>

/* File and line of every object.  */

static void
show (vpiHandle h, int depth)
{
  int is_mod = vpi_get (vpiType, h) == vpiModule;
  char *s;

  printf ("%*s", depth, "");
  s = vpi_get_str (vpiFullName, h);
  printf ("%s", s);
  s = vpi_get_str (vpiFile, h);
  printf (" %s:%d", s, (int)vpi_get (vpiLineNo, h));
  if (is_mod)
    {
      s = vpi_get_str (vpiDefFile, h);
      printf (" def %s:%d", s, (int)vpi_get (vpiDefLineNo, h));
      s = vpi_get_str (vpiDefName, h);
      if (s != NULL)
        printf (" %s", s);
    }
  printf ("\n");
}

static void
walk (vpiHandle scope, int depth)
{
  static const int kinds[] =
    { vpiParameter, vpiNet, vpiReg, vpiInternalScope };
  int i;

  for (i = 0; i < 4; i++)
    {
      vpiHandle it = vpi_iterate (kinds[i], scope);
      vpiHandle h;

      if (it == NULL)
        continue;
      while ((h = vpi_scan (it)) != NULL)
        {
          show (h, depth);
          if (kinds[i] == vpiInternalScope)
            walk (h, depth + 1);
        }
    }
}

static PLI_INT32
start (p_cb_data cb)
{
  vpiHandle it = vpi_iterate (vpiModule, NULL);
  vpiHandle h;

  while ((h = vpi_scan (it)) != NULL)
    {
      show (h, 0);
      walk (h, 1);
    }
  return 0;
}

static void
my_register (void)
{
  s_cb_data cb;

  memset (&cb, 0, sizeof (cb));
  cb.reason = cbStartOfSimulation;
  cb.cb_rtn = start;
  vpi_register_cb (&cb);
}

void (*vlog_startup_routines[]) (void) =
{
  my_register,
  0
};
