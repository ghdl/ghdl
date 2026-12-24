library ieee;
use ieee.std_logic_1164.all;

entity board is
  port (btn1, btn2 : in std_logic;
        led : out std_logic);
end entity;

architecture behav of board is
  signal tmp : std_logic := '0';
begin
  process (btn1, btn2)
  begin
    if rising_edge (btn1) then
      tmp <= '1';
    elsif rising_edge (btn2) then
      tmp <= '0';
    end if;
  end process;
  led <= tmp;
end architecture;
