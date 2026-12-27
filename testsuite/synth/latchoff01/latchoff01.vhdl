library ieee;
use ieee.std_logic_1164.all;

entity latchoff01 is
  port (clk, rst, set : in std_logic;
        d : in std_logic;
        q : out std_logic_vector (7 downto 0));
end;

--  One bit is clocked; the other bits are only written by the asynchronous
--  reset and set, so they are latches.
architecture behav of latchoff01 is
  signal s : std_logic_vector (7 downto 0);
begin
  process (clk, rst, set)
  begin
    if rst = '1' then
      s <= x"41";
    elsif set = '1' then
      s (4 downto 2) <= "110";
    elsif rising_edge (clk) then
      s (7) <= d;
    end if;
  end process;
  q <= s;
end;
