library ieee;
use ieee.std_logic_1164.all;

entity setvar is
  port (clk, rst, s, en : std_logic;
        d : std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0));
end;

architecture behav of setvar is
begin
  process (clk, rst, s)
    variable v : std_logic_vector (3 downto 0);
  begin
    if rst = '1' then
      v := "0000";
    elsif s = '1' then
      v (1) := '1';
    elsif rising_edge (clk) then
      v := d;
    end if;
    q <= v;
  end process;
end;
