--  The initial value of a register with an asynchronous reset must appear in
--  the verilog output.
library ieee;
use ieee.std_logic_1164.all;

entity vlog_init01 is
  port (clk, rst : in std_logic;
        d : in std_logic_vector (3 downto 0);
        q : out std_logic_vector (3 downto 0));
end;

architecture behav of vlog_init01 is
  signal r : std_logic_vector (3 downto 0) := "1010";
begin
  process (clk, rst)
  begin
    if rst = '1' then
      r <= "0011";
    elsif rising_edge (clk) then
      r <= d;
    end if;
  end process;
  q <= r;
end;
