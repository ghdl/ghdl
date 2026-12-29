library ieee;
use ieee.std_logic_1164.all;

package lane_pkg is
  generic (bits : positive);
  subtype lane_t is std_logic_vector (bits - 1 downto 0);
  function flip (v : lane_t) return lane_t;
end lane_pkg;

package body lane_pkg is
  function flip (v : lane_t) return lane_t is
  begin
    return not v;
  end flip;
end lane_pkg;

library ieee;
use ieee.std_logic_1164.all;

package lane6 is new work.lane_pkg generic map (bits => 6);

library ieee;
use ieee.std_logic_1164.all;

entity lane_inv is
  generic (w : positive;
           package lane is new work.lane_pkg generic map (bits => w));
  port (i : lane.lane_t;
        o : out lane.lane_t);
end lane_inv;

architecture behav of lane_inv is
begin
  o <= lane.flip (i);
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity genpkgmap01 is
  port (i : std_logic_vector (5 downto 0);
        o : out std_logic_vector (5 downto 0));
end genpkgmap01;

architecture behav of genpkgmap01 is
begin
  inst : entity work.lane_inv
    generic map (w => 6, lane => work.lane6)
    port map (i, o);
end behav;
