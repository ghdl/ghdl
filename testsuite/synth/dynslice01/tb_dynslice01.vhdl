entity tb_dynslice01 is
end;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

architecture behav of tb_dynslice01 is
  signal clk : std_logic := '0';
  signal a, b : unsigned (1 downto 0);
  signal d : std_logic_vector (31 downto 0) := x"89_67_45_23";
  signal o : std_logic_vector (7 downto 0);
  signal r : std_logic_vector (31 downto 0);
begin
  dut: entity work.dynslice01
    port map (clk, a, b, d, o, r);

  process
    variable exp : std_logic_vector (31 downto 0) := (others => '0');
    variable k, s : natural;
  begin
    for i in 0 to 3 loop
      for j in 0 to 3 loop
        a <= to_unsigned (i, 2);
        b <= to_unsigned (j, 2);
        wait for 1 ns;
        k := to_integer (to_unsigned (i, 2) xor to_unsigned (j, 2));
        assert o = std_logic_vector (shift_right (unsigned (d), k * 8)
                                     (7 downto 0))
          severity failure;
        clk <= '1';
        wait for 1 ns;
        clk <= '0';
        if i mod 2 = 0 then
          k := i;
        else
          k := j;
        end if;
        s := (i + j) / 2;
        exp (k * 8 + 3 downto k * 8) :=
          std_logic_vector (shift_right (unsigned (d), s * 4) (3 downto 0));
        assert r = exp severity failure;
      end loop;
    end loop;
    wait;
  end process;
end;
