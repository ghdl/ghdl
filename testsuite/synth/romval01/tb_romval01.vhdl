library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_romval01 is
end;

architecture behav of tb_romval01 is
  signal i : natural range 0 to 3;
  signal o1, o2, o3 : std_logic_vector (3 downto 0);
begin
  dut : entity work.romval01
    port map (i, o1, o2, o3);

  process
  begin
    for k in 0 to 3 loop
      i <= k;
      wait for 1 ns;
      assert o1 = std_logic_vector (to_unsigned (1 + k, 4)) severity failure;
      assert o2 = std_logic_vector (to_unsigned (5 + k, 4)) severity failure;
      assert o3 = std_logic_vector (to_unsigned (12 - k, 4)) severity failure;
    end loop;
    wait;
  end process;
end;
