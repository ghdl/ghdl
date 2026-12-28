library ieee;
use ieee.std_logic_1164.all;

--  A clock edge used as a value: no hardware for it.
entity edgedata is
  port (clk : std_logic;
        q : out std_logic);
end;

architecture behav of edgedata is
begin
  q <= '1' when rising_edge (clk) else '0';
end;
