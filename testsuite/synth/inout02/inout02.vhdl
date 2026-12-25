library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

--  Counter on an inout port.
entity inout02_cnt is
  port (clk, rst : in std_logic;
        cnt : inout unsigned (3 downto 0));
end inout02_cnt;

architecture behav of inout02_cnt is
begin
  process (clk)
  begin
    if rising_edge (clk) then
      if rst = '1' then
        cnt <= x"5";
      else
        cnt <= cnt + 3;
      end if;
    end if;
  end process;
end behav;

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity inout02 is
  port (clk, rst : in std_logic;
        o, p, q : out std_logic_vector (3 downto 0));
end inout02;

architecture behav of inout02 is
  signal c1 : unsigned (3 downto 0);
  --  The initial value has no effect.
  signal c2 : unsigned (3 downto 0) := x"2";
  --  By parts.
  signal lo, hi : unsigned (1 downto 0);
begin
  u1 : entity work.inout02_cnt
    port map (clk, rst, c1);
  u2 : entity work.inout02_cnt
    port map (clk, rst, c2);
  u3 : entity work.inout02_cnt
    port map (clk => clk, rst => rst,
              cnt (3 downto 2) => hi, cnt (1 downto 0) => lo);
  o <= std_logic_vector (c1);
  p <= std_logic_vector (c2);
  q <= std_logic_vector (hi & lo);
end behav;
