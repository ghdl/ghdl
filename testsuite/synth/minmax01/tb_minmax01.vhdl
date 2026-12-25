library ieee;
use ieee.std_logic_1164.all;

entity tb_minmax01 is
end;

architecture behav of tb_minmax01 is
  signal i1, i2, i3 : integer range -5 to 9;
  signal mx, mn : integer;
  signal v : std_logic_vector (3 downto 0);
  signal vm, vn : std_logic;
begin
  dut : entity work.minmax01 port map (i1, i2, i3, mx, mn, v, vm, vn);

  process
  begin
    for i in 0 to 127 loop
      i1 <= i mod 13 - 4;
      i2 <= i * 5 mod 14 - 5;
      i3 <= i * 11 mod 15 - 5;
      for j in v'range loop
        v (j) <= '1' when i / 2**j mod 2 = 1 else '0';
      end loop;
      wait for 1 ns;
      assert mx = maximum (maximum (i1, i2), i3) severity failure;
      assert mn = minimum (minimum (i1, i2), i3) severity failure;
      assert vm = or v and vn = and v severity failure;
    end loop;
    wait;
  end process;
end;
