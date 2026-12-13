library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity minimal is
  port (
    a : in unsigned(32 downto 0);
    b : in unsigned(33 downto 0);
    q : out std_logic
  );
end entity;

architecture rtl of minimal is
begin
  q <= '1' when a >= b + to_unsigned(1, 33) else '0';
end architecture;
