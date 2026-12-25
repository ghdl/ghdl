--  Two ports of an instance are connected to the same signal, and one of
--  them has no driver: its default value is still a source of the signal.
library ieee;
use ieee.std_logic_1164.all;

entity collapse01_sub is
  port (i : in std_logic;
        a : out std_logic;
        b : out std_logic := '1';       --  No driver.
        c : out std_logic_vector (1 downto 0);
        d : out std_logic_vector (1 downto 0) := "10");
end;

architecture behav of collapse01_sub is
begin
  a <= i;
  c <= i & i;
end;

library ieee;
use ieee.std_logic_1164.all;

entity collapse01 is
end;

architecture behav of collapse01 is
  signal i : std_logic := '0';
  signal s : std_logic;
  signal v : std_logic_vector (3 downto 0);
begin
  --  The same signal.
  u1 : entity work.collapse01_sub
    port map (i => i, a => s, b => s, c => v (1 downto 0),
              d => v (1 downto 0));

  --  Distinct elements.
  u2 : entity work.collapse01_sub
    port map (i => i, a => v (3), b => v (2), c => open, d => open);

  process
  begin
    wait for 1 ns;
    assert s = 'X' severity failure;
    assert v = "01X0" severity failure;
    i <= '1';
    wait for 1 ns;
    assert s = '1' severity failure;
    assert v = "111X" severity failure;
    i <= 'Z';
    wait for 1 ns;
    assert s = '1' severity failure;
    assert v = "Z110" severity failure;
    wait;
  end process;
end;
