library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity rs is
  port (a  : in  std_logic_vector(7 downto 0);
        sn : out std_logic_vector(4 downto 0));
end entity;

architecture rtl of rs is
begin
  sn <= std_logic_vector(resize(signed(a), 5));
end architecture;

