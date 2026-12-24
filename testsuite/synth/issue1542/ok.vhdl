library ieee;
use ieee.std_logic_1164.all;

entity drv is
  port (en, i : in std_logic; o : out std_logic);
end;

architecture a of drv is
begin
  o <= i when en = '1' else 'Z';
end;

library ieee;
use ieee.std_logic_1164.all;

entity ok is
  port (en, i : in std_logic_vector (2 downto 0); o : out std_logic);
end;

architecture a of ok is
begin
  d1 : entity work.drv port map (en (0), i (0), o);
  d2 : entity work.drv port map (en (1), i (1), o);
  o <= i (2) when en (2) = '1' else 'Z';
end;
