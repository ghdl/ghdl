#include <stddef.h>
#include <vpi_user.h>

/* Issue #1526: synchronization callbacks must be called at time 0 even when
   there is no simulation cycle at that time.  */

static PLI_INT32
sync_cb (p_cb_data cb)
{
  s_vpi_time t;

  t.type = vpiSimTime;
  vpi_get_time (NULL, &t);
  vpi_printf ("%s at %u\n",
	      cb->reason == cbReadOnlySynch ? "ReadOnly" : "ReadWrite",
	      (unsigned) t.low);
  return 0;
}

static void
reg (int reason, PLI_INT32 (*rtn) (p_cb_data))
{
  s_cb_data cb = { 0 };
  s_vpi_time t = { vpiSimTime };

  cb.reason = reason;
  cb.cb_rtn = rtn;
  cb.time = &t;
  if (vpi_register_cb (&cb) == NULL)
    vpi_printf ("cannot register callback\n");
}

static PLI_INT32
start_cb (p_cb_data cb)
{
  reg (cbReadOnlySynch, sync_cb);
  reg (cbReadWriteSynch, sync_cb);
  return 0;
}

static void
startup (void)
{
  reg (cbStartOfSimulation, start_cb);
}

void (*vlog_startup_routines[]) (void) = { startup, 0 };
