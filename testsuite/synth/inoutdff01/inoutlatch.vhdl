library ieee;
use ieee.std_logic_1164.all;

entity inoutlatch is
  port (en, d : std_logic;
        io : inout std_logic);
end;

architecture behav of inoutlatch is
begin
  process (en, d)
  begin
    if en = '1' then
      io <= d;
    end if;
  end process;
end;
