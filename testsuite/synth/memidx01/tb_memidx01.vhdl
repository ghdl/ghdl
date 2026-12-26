library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_memidx01 is
end tb_memidx01;

architecture behav of tb_memidx01 is
  signal clk : std_logic := '0';
  signal a : unsigned (2 downto 0) := "111";
  signal o1, o2 : std_logic_vector (7 downto 0);
begin
  dut : entity work.memidx01
    port map (clk, a, o1, o2);

  process
    type res_t is array (0 to 7) of std_logic_vector (7 downto 0);
    constant r1 : res_t :=
      (x"13", x"57", x"9b", x"df", x"24", others => x"00");
    constant r2 : res_t :=
      (x"01", x"02", x"04", x"08", x"10", others => x"ff");
  begin
    wait for 1 ns;
    for i in 0 to 7 loop
      a <= to_unsigned (i, 3);
      wait for 1 ns;
      assert o1 = r1 (i) severity failure;
      assert o2 = r2 (i) severity failure;
      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      wait for 1 ns;
      if i < 5 then
        assert o2 = x"80" severity failure;
      end if;
    end loop;
    wait;
  end process;
end behav;
