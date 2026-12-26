library ieee;
use ieee.std_logic_1164.all;

entity flatinout01_drv is
  port (en : std_logic;
        d : std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0);
        p : inout std_logic_vector (3 downto 0));
end flatinout01_drv;

architecture behav of flatinout01_drv is
begin
  p <= d when en = '1' else (others => 'Z');
  q <= p;
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity flatinout01_wrap is
  port (en : std_logic;
        d : std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0);
        p : inout std_logic_vector (3 downto 0));
end flatinout01_wrap;

architecture behav of flatinout01_wrap is
begin
  inst : entity work.flatinout01_drv port map (en, d, q, p);
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity flatinout01 is
  port (en : std_logic_vector (2 downto 0);
        d0, d1, d2 : std_logic_vector (3 downto 0);
        q0, q1 : out std_logic_vector (3 downto 0);
        p : inout std_logic_vector (3 downto 0));
end flatinout01;

--  A bus with several drivers, within and outside of the instances.
architecture behav of flatinout01 is
begin
  i0 : entity work.flatinout01_drv port map (en (0), d0, q0, p);
  i1 : entity work.flatinout01_wrap port map (en (1), d1, q1, p);
  p <= d2 when en (2) = '1' else (others => 'Z');
end behav;
