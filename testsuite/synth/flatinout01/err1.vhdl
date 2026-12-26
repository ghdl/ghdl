library ieee;
use ieee.std_logic_1164.all;

entity err1_drv is
  port (d : std_logic;
        p : inout std_logic);
end err1_drv;

architecture behav of err1_drv is
begin
  p <= d;
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity err1 is
  port (a, b : std_logic;
        p : inout std_logic);
end err1;

--  The drivers are not tri-state buffers.
architecture behav of err1 is
begin
  i0 : entity work.err1_drv port map (a, p);
  i1 : entity work.err1_drv port map (b, p);
end behav;
