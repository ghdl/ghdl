library ieee;
use ieee.std_logic_1164.all;

entity ramslice01 is
  port (clk : in std_logic;
        d : in std_logic_vector (7 downto 0);
        wpos, rpos : in natural range 0 to 8;
        o, p : out std_logic_vector (7 downto 0));
end;

--  Slices at any bit position are not the words of a RAM.
architecture behav of ramslice01 is
  signal s, t : std_logic_vector (15 downto 0) := (others => '0');
begin
  process (clk)
  begin
    if rising_edge (clk) then
      s (wpos + 7 downto wpos) <= d;
      t (wpos + 7 downto wpos) <= d;
    end if;
  end process;

  --  Read at any position, and at a fixed one.
  o <= s (rpos + 7 downto rpos);
  p <= t (11 downto 4);
end;
