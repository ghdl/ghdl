library ieee;
use ieee.std_logic_1164.all;

--  One bit is set and another one cleared: not supported, must be reported.
entity setclr is
  port (clk, rst, s, en : std_logic;
        d : std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0));
end;

architecture behav of setclr is
begin
  process (clk, rst, s, en)
  begin
    if rst = '1' then
      q <= "0000";
    elsif s = '1' then
      q (0) <= '1';
    elsif en = '1' then
      q (3) <= '0';
    elsif rising_edge (clk) then
      q <= d;
    end if;
  end process;
end;
