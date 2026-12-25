library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_mem_async01 is
end tb_mem_async01;

architecture behav of tb_mem_async01 is
  signal clk, we : std_logic := '0';
  signal a, b : unsigned (1 downto 0);
  signal d, qa, qb : std_logic_vector (7 downto 0);
begin
  dut: entity work.mem_async01
    port map (clk, we, a, b, d, qa, qb);

  process
    variable old : std_logic_vector (7 downto 0);
  begin
    for k in 0 to 15 loop
      a <= to_unsigned (k mod 4, 2);
      b <= to_unsigned (k / 4, 2);
      d <= std_logic_vector (to_unsigned (k * 13 + 100, 8));
      we <= '1' when k mod 3 /= 1 else '0';
      wait for 1 ns;
      old := qa;
      clk <= '1';
      wait for 1 ns;
      if we = '1' then
        assert qa = d severity failure;
      else
        assert qa = old severity failure;
      end if;
      assert a /= b or qa = qb severity failure;
      clk <= '0';
      wait for 1 ns;
    end loop;
    wait;
  end process;
end behav;
