--  Several drivers on the unresolved element of a record with also a
--  resolved element: an error.
library ieee; use ieee.std_logic_1164.all;
package rec_err_pkg is
  type rec is record a : std_logic; b : std_ulogic; end record; type st is array (0 to 1) of rec;
end;
library ieee; use ieee.std_logic_1164.all; use work.rec_err_pkg.all;
entity rec_err_drv is port (o : out std_ulogic; i : in std_ulogic); end;
architecture a of rec_err_drv is begin o <= i; end;
library ieee; use ieee.std_logic_1164.all; use work.rec_err_pkg.all;
entity rec_err is port (x, y : in std_ulogic; z : out std_ulogic); end;
architecture a of rec_err is
  signal s : st;
begin
  i1 : entity work.rec_err_drv port map (o => s(1).b, i => x);
  i2 : entity work.rec_err_drv port map (o => s(1).b, i => y);
  z <= s(1).b;
end;
