library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_romdepth01 is
end;

architecture behav of tb_romdepth01 is
  signal i : natural range 0 to 1;
  signal j : natural range 0 to 3;
  signal o, p : std_logic_vector (3 downto 0);
begin
  dut : entity work.romdepth01
    port map (i, j, o, p);

  process
  begin
    for k in 0 to 7 loop
      i <= k / 4;
      j <= k mod 4;
      wait for 1 ns;
      assert o = std_logic_vector (to_unsigned (k + 1, 4)) severity failure;
      assert p = std_logic_vector (to_unsigned (8 - k mod 4, 4))
        severity failure;
    end loop;
    wait;
  end process;
end;
