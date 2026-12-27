library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_ramslice01 is
end;

architecture behav of tb_ramslice01 is
  signal clk : std_logic := '0';
  signal d, o, p : std_logic_vector (7 downto 0);
  signal wpos, rpos : natural range 0 to 8;
begin
  dut : entity work.ramslice01
    port map (clk, d, wpos, rpos, o, p);

  process
    variable ref : std_logic_vector (15 downto 0) := (others => '0');
  begin
    for k in 0 to 99 loop
      d <= std_logic_vector (to_unsigned ((k * 77 + 13) mod 256, 8));
      wpos <= (k * 5) mod 9;
      rpos <= (k * 7 + 3) mod 9;
      wait for 1 ns;
      assert o = ref (rpos + 7 downto rpos) report "o" severity failure;
      assert p = ref (11 downto 4) report "p" severity failure;
      clk <= '1';
      wait for 1 ns;
      ref (wpos + 7 downto wpos) := d;
      clk <= '0';
      wait for 1 ns;
    end loop;
    wait;
  end process;
end;
