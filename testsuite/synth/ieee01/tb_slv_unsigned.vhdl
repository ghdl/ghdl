entity tb_slv_unsigned is
end tb_slv_unsigned;

library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_unsigned.all;

architecture behav of tb_slv_unsigned is
  signal a : std_logic_vector (2 downto 0);
  signal m : integer range -16 to 15;
  signal o, r : std_logic_vector (0 to 12);
begin
  dut: entity work.slv_unsigned
    port map (a, m, o);

  --  Reference.
  r (0) <= '1' when a = m else '0';
  r (1) <= '1' when a /= m else '0';
  r (2) <= '1' when a < m else '0';
  r (3) <= '1' when a <= m else '0';
  r (4) <= '1' when a > m else '0';
  r (5) <= '1' when a >= m else '0';
  r (6) <= '1' when m = a else '0';
  r (7) <= '1' when m /= a else '0';
  r (8) <= '1' when m < a else '0';
  r (9) <= '1' when m <= a else '0';
  r (10) <= '1' when m > a else '0';
  r (11) <= '1' when m >= a else '0';
  r (12) <= '1' when a + m = 3 else '0';

  process
  begin
    for i in 0 to 255 loop
      a <= ieee.std_logic_arith.conv_std_logic_vector (i, 3);
      m <= i / 8 - 16;
      wait for 1 ns;
      assert o = r report "error for " & integer'image (i) severity failure;
    end loop;
    wait;
  end process;
end behav;
