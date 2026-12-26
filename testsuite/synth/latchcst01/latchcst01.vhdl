--  Bits of a register that are assigned only by the asynchronous reset.
library ieee;
use ieee.std_logic_1164.all;

entity latchcst01 is
  port (clk, rst : in std_logic;
        d : in std_logic_vector (7 downto 0);
        q1 : out std_logic_vector (31 downto 0);
        q2 : out std_logic_vector (7 downto 0));
end latchcst01;

architecture rtl of latchcst01 is
  type word_arr is array (natural range <>) of std_logic_vector (15 downto 0);
  signal w : word_arr (0 to 1);
  signal v : std_logic_vector (7 downto 0) := x"3c";
begin
  process (clk, rst)
  begin
    if rst = '1' then
      w <= (w'range => x"0000");
      w (1) (15 downto 8) <= x"45";
    elsif rising_edge (clk) then
      w (0) (7 downto 0) <= d;
      w (1) (7 downto 0) <= not d;
    end if;
  end process;

  process (clk, rst)
  begin
    if rst = '1' then
      v <= x"3c";
    elsif rising_edge (clk) then
      v (3 downto 2) <= d (1 downto 0);
    end if;
  end process;

  q1 <= w (0) & w (1);
  q2 <= v;
end rtl;
