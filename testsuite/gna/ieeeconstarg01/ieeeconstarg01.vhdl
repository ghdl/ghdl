--  Calls of std_logic_1164 functions with constant actuals.
library ieee;
use ieee.std_logic_1164.all;

entity ieeeconstarg01 is
end ieeeconstarg01;

architecture behav of ieeeconstarg01 is
  constant drivers : std_ulogic_vector := "ZZ1Z";
  constant bits : bit_vector := "0110";
  signal s : std_ulogic;
  signal t, u, w : std_ulogic_vector (3 downto 0);
begin
  s <= resolved (drivers);
  t <= to_01 (bits);
  u <= to_x01z (bits);
  w <= to_ux01 (bits);

  process
  begin
    wait for 1 ns;
    assert s = '1' severity failure;
    assert t = "0110" and u = "0110" and w = "0110" severity failure;
    report "done";
    wait;
  end process;
end behav;
