library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_nullcmp01 is
end tb_nullcmp01;

architecture behav of tb_nullcmp01 is
  signal a : std_logic_vector (3 downto 0) := x"0";
  signal i : integer range -8 to 7 := 0;
  signal o : std_logic_vector (0 to 14);
begin
  dut : entity work.nullcmp01
    port map (a, i, o);

  process
  begin
    for k in -8 to 7 loop
      a <= std_logic_vector (to_signed (k, 4));
      i <= k;
      wait for 1 ns;
      assert o = "010000010000010" severity failure;
    end loop;
    wait;
  end process;
end behav;
