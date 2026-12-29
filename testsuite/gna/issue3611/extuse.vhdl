package extuse_pkg is
  subtype level_t is natural range 0 to 15;
end package;

library ieee;
use ieee.std_logic_1164.all;

entity extuse_leaf is
  port (clk : std_logic; o : out std_logic);
end entity;

architecture a of extuse_leaf is
  --  Items without a name before the declaration which is looked for.
  use work.extuse_pkg.all;
  default clock is rising_edge (clk);
  attribute mark : boolean;
  signal state : std_logic := '0';
  attribute mark of state : signal is true;
  use work.extuse_pkg.level_t;
  signal level : level_t := 0;
begin
  process (clk)
  begin
    if rising_edge (clk) then
      state <= not state;
      level <= (level + 3) mod 16;
    end if;
  end process;
  o <= state;
end architecture;

library ieee;
use ieee.std_logic_1164.all;
use work.extuse_pkg.all;

entity extuse is
  port (clk : std_logic; o : out std_logic; l : out level_t);
end entity;

architecture a of extuse is
begin
  leaf : entity work.extuse_leaf port map (clk, o);
  l <= << signal leaf.level : level_t >>;
end architecture;
