library ieee;
use ieee.std_logic_1164.all;

--  Assertions may use a clock edge.
entity assertclk is
  port (clk, en, d : std_logic;
        q : out std_logic);
end;

architecture behav of assertclk is
begin
  process (clk)
  begin
    if rising_edge (clk) then
      q <= d;
    end if;
  end process;

  assert not (rising_edge (clk) and en = '1') or d = '0';
end;
