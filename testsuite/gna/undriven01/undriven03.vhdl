--  Undriven ports of blocks.
library ieee;
use ieee.std_logic_1164.all;

entity undriven03 is
end;

architecture behav of undriven03 is
  signal s1, s2, s3, s4 : std_logic;
  signal v : std_logic_vector (0 to 3);
begin
  s1 <= 'Z';
  s2 <= 'Z';
  s3 <= 'Z';
  s4 <= 'L';
  v <= "ZZZZ";

  b : block
    port (p : out std_logic := '1';
          q : inout std_logic := '0';
          r : buffer std_logic := 'H';
          i : in std_logic;
          w : out std_logic_vector (0 to 3) := "0011");
    port map (p => s1, q => s2, r => s3, i => s4, w => v);
  begin
    w (0) <= '1';

    inner : block
      port (z : out std_logic := 'H');
      port map (z => w (2));
    begin
    end block;

    process
    begin
      wait for 1 ns;
      assert q = '0' and i = 'L' severity failure;
      wait;
    end process;
  end block;

  process
  begin
    wait for 1 ns;
    assert s1 = '1' and s2 = '0' and s3 = 'H' severity failure;
    assert v = "10H1" severity failure;
    wait;
  end process;
end;
