#include <vpi_user.h>

static s_vpi_value val = { vpiIntVal };
static s_vpi_time tim = { vpiSimTime };

static PLI_INT32
change_cb (p_cb_data cb)
{
  vpi_printf ("clk changed, finish\n");
  vpi_control (vpiFinish, 1);
  return 0;
}

static PLI_INT32
start_cb (p_cb_data arg)
{
  s_cb_data cb = { 0 };

  cb.reason = cbValueChange;
  cb.cb_rtn = change_cb;
  cb.obj = vpi_handle_by_name ("myentity.clk", 0);
  cb.time = &tim;
  cb.value = &val;
  if (vpi_register_cb (&cb) == 0)
    vpi_printf ("cannot register callback\n");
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
