--  Dynamic slices whose offset is an expression.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity dynslice01 is
  port (
    clk : in std_logic;
    a, b : in unsigned (1 downto 0);
    d : in std_logic_vector (31 downto 0);
    o : out std_logic_vector (7 downto 0);
    r : out std_logic_vector (31 downto 0));
end;

architecture behav of dynslice01 is
  type idx_arr is array (0 to 1) of unsigned (1 downto 0);
  signal mem : std_logic_vector (31 downto 0) := (others => '0');
  signal idx : idx_arr;
begin
  idx <= (a, b);

  o <= d (to_integer (a xor b) * 8 + 7 downto to_integer (a xor b) * 8);

  process (clk)
  begin
    if rising_edge (clk) then
      mem (to_integer (idx (to_integer (a (0 downto 0)))) * 8 + 3 downto
           to_integer (idx (to_integer (a (0 downto 0)))) * 8)
        <= d ((to_integer (a) + to_integer (b)) / 2 * 4 + 3 downto
              (to_integer (a) + to_integer (b)) / 2 * 4);
    end if;
  end process;
  r <= mem;
end;
