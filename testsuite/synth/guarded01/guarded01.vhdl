library ieee;
use ieee.std_logic_1164.all;

entity guarded01 is
  port (en, d : std_logic;
        q, r : out std_logic);
end guarded01;

--  The assignment is not executed when the guard is false.
architecture behav of guarded01 is
  signal s : std_logic bus;
  disconnect s : std_logic after 0 ns;
begin
  b : block (en = '1')
  begin
    s <= guarded d;
    --  This one is OK.
    r <= d when guard else '0';
  end block b;

  q <= s;
end behav;
