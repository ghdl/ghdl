library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_inertial02 is
end tb_inertial02;

architecture behav of tb_inertial02 is
  signal n : natural range 0 to 63 := 0;
  signal s : unsigned (3 downto 0) := x"0";
  signal v : std_logic_vector (3 downto 0) := x"0";
  signal o1, o2, o3, o4, o5, o6 : natural range 0 to 1023;
begin
  dut : entity work.inertial02
    port map (n, s, v, o1, o2, o3, o4, o5, o6);

  process
  begin
    for i in 0 to 63 loop
      n <= i;
      s <= to_unsigned (i mod 16, 4);
      v <= std_logic_vector (to_unsigned (i / 4, 4));
      wait for 1 ns;
      assert o1 = 400 + i / 4 and o2 = o1 severity failure;
      assert o3 = 500 + i / 4 severity failure;
      assert o4 = 400 + i mod 16 and o5 = o4 severity failure;
      assert o6 = 400 + to_integer (s and unsigned (v)) severity failure;
    end loop;
    wait;
  end process;
end behav;
