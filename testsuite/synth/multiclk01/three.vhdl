library ieee;
use ieee.std_logic_1164.all;

entity three is
  port (c1, c2, c3, en : in std_logic;
        d1, d2, d3 : in std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0));
end;

architecture a of three is
  signal r : std_logic_vector (3 downto 0);
begin
  process (c1, c2, c3)
  begin
    if rising_edge (c1) then
      r <= d1;
    elsif falling_edge (c2) then
      if en = '1' then
        r <= d2;
      end if;
    elsif rising_edge (c3) then
      r <= d3 xor r;
    end if;
  end process;
  q <= r;
end;
