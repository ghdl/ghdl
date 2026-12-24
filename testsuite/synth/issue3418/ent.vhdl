library ieee;
use ieee.std_logic_1164.all;

entity sub is
  port (en : in std_logic;
        d : in std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0);
        io : inout std_logic_vector (3 downto 0));
end sub;

architecture a of sub is
begin
  io <= d when en = '1' else "ZZZZ";
  q <= io;
end a;

library ieee;
use ieee.std_logic_1164.all;
use work.pkg.all;

entity ent is
  port (en : in std_logic;
        io : inout rec;
        arr : inout vec_array (0 to 1);
        q : out std_logic_vector (3 downto 0);
        q2 : out std_logic_vector (3 downto 0);
        q3 : out std_logic_vector (1 downto 0));
end entity;

architecture a of ent is
begin
  io.a(0) <= "1010" when en = '1' else "ZZZZ";
  io.a(1) <= "0100" when en = '1' else "ZZZZ";
  io.p(0).x <= '1' when en = '1' else 'Z';
  io.p(0).y <= "01" when en = '1' else "ZZ";
  io.p(1).x <= '0' when en = '1' else 'Z';
  io.p(1).y <= "10" when en = '1' else "ZZ";
  io.s <= '1' when en = '1' else 'Z';
  io.v <= "110" when en = '1' else "ZZZ";
  q <= io.a(1);
  q3 <= io.p(1).y;

  s0 : entity work.sub port map (en, "0010", q2, arr (0));
  s1 : entity work.sub port map (en, "0111", open, arr (1));
end architecture;
