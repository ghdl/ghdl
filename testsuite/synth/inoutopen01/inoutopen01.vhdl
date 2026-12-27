library ieee;
use ieee.std_logic_1164.all;

entity pad is
  port (x : in std_logic;
        q : out std_logic;
        io : inout std_logic_vector (1 downto 0));
end;

architecture behav of pad is
begin
  q <= x and io (0);
  io <= (others => x) when x = '1' else "ZZ";
end;

library ieee;
use ieee.std_logic_1164.all;

entity inoutopen01 is
  port (x : in std_logic;
        q : out std_logic);
end;

architecture behav of inoutopen01 is
begin
  i : entity work.pad
    port map (x => x, q => q, io => open);
end;
