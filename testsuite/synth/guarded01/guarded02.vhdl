library ieee;
use ieee.std_logic_1164.all;

entity guarded02 is
  port (en, d : std_logic;
        q : out std_logic);
end guarded02;

architecture behav of guarded02 is
  signal s : std_logic bus;
begin
  process (en, d)
  begin
    if en = '1' then
      s <= d;
    else
      s <= null;
    end if;
  end process;

  q <= s;
end behav;
