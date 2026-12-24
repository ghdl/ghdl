library ieee;
use ieee.std_logic_1164.all;

entity test is
  port (
    clk_in : in std_logic;
    a : out std_logic);
end;

architecture formal of test is
  signal b : std_logic;
begin
  default clock is rising_edge(clk_in);

  cover_a: cover {a[*3]};
  cover_b: cover {b[*3]};
end;
