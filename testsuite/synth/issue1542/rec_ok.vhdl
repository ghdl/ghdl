--  Several drivers on the resolved element of a record with also an
--  unresolved element.
library ieee; use ieee.std_logic_1164.all;
package rec_ok_pkg is
  type rec is record a : std_logic; b : std_ulogic; end record; subtype st is rec;
end;
library ieee; use ieee.std_logic_1164.all; use work.rec_ok_pkg.all;
entity rec_ok_drv is port (o : out std_ulogic; i : in std_ulogic); end;
architecture a of rec_ok_drv is begin o <= i; end;
library ieee; use ieee.std_logic_1164.all; use work.rec_ok_pkg.all;
entity rec_ok is port (x, y : in std_ulogic; z : out std_ulogic); end;
architecture a of rec_ok is
  signal s : st;
begin
  i1 : entity work.rec_ok_drv port map (o => s.a, i => x);
  i2 : entity work.rec_ok_drv port map (o => s.a, i => y);
  z <= s.a;
end;
