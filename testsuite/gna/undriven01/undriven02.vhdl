--  Several ports of an instance connected to the same signal.
library ieee;
use ieee.std_logic_1164.all;

entity undriven02_leaf is
  port (a : out std_logic;
        b : out std_logic := 'L';
        v : inout std_logic_vector (0 to 3);
        w : out std_logic_vector (0 to 1);
        x, y : buffer std_logic := '1');
end;

architecture behav of undriven02_leaf is
begin
  a <= '1';
  v (0) <= '0';
  w <= "01";
  y <= '0';
end;

library ieee;
use ieee.std_logic_1164.all;

entity undriven02 is
end;

architecture behav of undriven02 is
  signal s, a, b, x1, x2, x3, y : std_logic;
  signal v1, v2, v3 : std_logic_vector (0 to 3);
  signal n : std_logic_vector (0 to 7);
begin
  --  Whole signals
  u1 : entity work.undriven02_leaf
    port map (a => s, b => s, v => v1, w => open, x => x1, y => y);
  --  Sub-elements.
  u2 : entity work.undriven02_leaf
    port map (a => v2 (3), b => b, v => v2, w => v2 (0 to 1),
              x => x2, y => x2);
  --  Distinct elements.
  u3 : entity work.undriven02_leaf
    port map (a => n (0), b => n (1), v => n (2 to 5), w => n (6 to 7),
              x => x3, y => open);
  a <= 'Z';
  x3 <= 'Z';
  v3 <= n (2 to 5);

  process
  begin
    wait for 1 ns;
    assert s = '1' severity failure;
    assert v1 = "0UUU" severity failure;
    assert v2 = "0UUU" severity failure;
    assert b = 'L' severity failure;
    assert x1 = '1' and x2 = 'X' and x3 = '1' severity failure;
    assert y = '0' severity failure;
    assert n = "1L0UUU01" severity failure;
    wait;
  end process;
end;
