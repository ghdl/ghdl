library ieee;
use ieee.std_logic_1164.all;

entity sub is
  port (clk, i : in std_logic;
        o : out std_logic);
  attribute mark : string;
  attribute mark of i : signal is "port";
end;

architecture behav of sub is
  signal s : std_logic;
  attribute mark of s : signal is "signal";
begin
  process (clk)
  begin
    if rising_edge (clk) then
      s <= i;
    end if;
  end process;
  o <= s;
end;

library ieee;
use ieee.std_logic_1164.all;

entity attr_sub is
  port (clk, i : in std_logic;
        o : out std_logic);
  attribute mark : string;
  --  Declared in the entity, but used only in the architecture.
  attribute other : string;
  attribute mark of i : signal is "port";
end;

architecture behav of attr_sub is
  signal s, t : std_logic;
  attribute mark of s : signal is "signal";
  attribute other of s : signal is "other";
begin
  u : entity work.sub port map (clk => clk, i => s, o => t);
  s <= i;
  o <= t;
end;
