#include <stdio.h>
#include <vpi_user.h>

static vpiHandle
by_name (const char *name)
{
  vpiHandle h = vpi_handle_by_name ((char *)name, NULL);
  if (h == NULL)
    vpi_printf ("cannot find %s\n", name);
  return h;
}

static void
disp_value (const char *msg, vpiHandle h)
{
  s_vpi_value v;

  v.format = vpiBinStrVal;
  vpi_get_value (h, &v);
  vpi_printf ("%s: type=%d value=%s\n", msg, (int) vpi_get (vpiType, h),
	      v.value.str ? v.value.str : "(null)");
}

static void
disp_array (const char *name, int left, int right)
{
  vpiHandle arr = by_name (name);
  int i;

  if (arr == NULL)
    return;
  vpi_printf ("%s: type=%d size=%d\n", name,
	      (int) vpi_get (vpiType, arr), (int) vpi_get (vpiSize, arr));
  for (i = left; i <= right; i++)
    disp_value (" element", vpi_handle_by_index (arr, i));
}

static void
put_element (const char *name, int idx, const char *val)
{
  vpiHandle h = vpi_handle_by_index (by_name (name), idx);
  s_vpi_value v;

  v.format = vpiBinStrVal;
  v.value.str = (char *)val;
  vpi_put_value (h, &v, NULL, vpiNoDelay);
}

static PLI_INT32
start_cb (p_cb_data cb)
{
  vpiHandle it, h;
  const char *def;

  disp_array ("myentity.mem", 0, 2);
  disp_array ("myentity.mem_c", 0, 2);
  disp_array ("myentity.int_c", 1, 2);
  disp_value ("vec_c", by_name ("myentity.vec_c"));

  it = vpi_iterate (vpiNetArray, by_name ("myentity"));
  while (it != NULL && (h = vpi_scan (it)) != NULL)
    vpi_printf ("array %s\n", vpi_get_str (vpiName, h));

  it = vpi_iterate (vpiConstant, by_name ("myentity"));
  while (it != NULL && (h = vpi_scan (it)) != NULL)
    vpi_printf ("constant %s\n", vpi_get_str (vpiName, h));

  def = vpi_get_str (vpiDefName, by_name ("myentity"));
  vpi_printf ("def name: %s\n", def ? def : "(null)");
  def = vpi_get_str (vpiDefName, by_name ("myentity.inst"));
  vpi_printf ("def name: %s\n", def ? def : "(null)");

  put_element ("myentity.mem", 1, "01000010");
  /* No effect. */
  put_element ("myentity.mem_c", 1, "01000010");
  return 0;
}

static void
startup (void)
{
  s_cb_data cb = { 0 };

  cb.reason = cbStartOfSimulation;
  cb.cb_rtn = start_cb;
  vpi_register_cb (&cb);
}

void (*vlog_startup_routines[]) (void) = { startup, 0 };
