library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_unsigned.all;

entity slv_unsigned is
  port (a : in std_logic_vector (2 downto 0);
        m : in integer range -16 to 15;
        o : out std_logic_vector (0 to 12));
end slv_unsigned;

architecture behav of slv_unsigned is
begin
  o (0) <= '1' when a = m else '0';
  o (1) <= '1' when a /= m else '0';
  o (2) <= '1' when a < m else '0';
  o (3) <= '1' when a <= m else '0';
  o (4) <= '1' when a > m else '0';
  o (5) <= '1' when a >= m else '0';
  o (6) <= '1' when m = a else '0';
  o (7) <= '1' when m /= a else '0';
  o (8) <= '1' when m < a else '0';
  o (9) <= '1' when m <= a else '0';
  o (10) <= '1' when m > a else '0';
  o (11) <= '1' when m >= a else '0';
  o (12) <= '1' when a + m = 3 else '0';
end behav;
