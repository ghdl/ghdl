library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_dynsl01 is
end tb_dynsl01;

architecture behav of tb_dynsl01 is
  signal v : std_logic_vector (7 downto 0);
  signal w : std_logic_vector (0 to 7);
  signal k : natural range 0 to 3;
  signal o0, o1, o2, o3, o4, o5 : std_logic_vector (7 downto 0);
begin
  dut: entity work.dynsl01
    port map (v, w, k, o0, o1, o2, o3, o4, o5);

  process
    variable x : std_logic_vector (7 downto 0);
  begin
    for i in 0 to 255 loop
      for j in 0 to 3 loop
        v <= std_logic_vector (to_unsigned (i, 8));
        w <= std_logic_vector (to_unsigned ((i * 73 + 41) mod 256, 8));
        k <= j;
        wait for 1 ns;
        for n in 0 to 3 loop
          assert o0 (4 + n) = v (j + 3 - n) severity failure;
          assert o0 (n) = w (j + 1 + n) severity failure;
        end loop;

        x := v;
        x (j + 2 downto j) := not x (j + 2 downto j);
        assert o1 = x severity failure;

        x := v;
        x (j + 1) := w (0);
        x (j + 4) := w (1);
        x (j + 3) := w (2);
        assert o2 = x severity failure;

        assert o3 (0) = v (j + 1) severity failure;
        assert o3 (1) = w (4) severity failure;
        assert o4 = x (7 downto 4) & v (j + 4 downto j + 1) severity failure;
        assert o5 = "0000" & v (j + 1) & w (j + 1) & v (j + 4) & w (j + 4)
          severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
