library ieee;
use ieee.std_logic_1164.all;

entity named is
  port (clk : in std_logic;
        a : in std_logic_vector (7 downto 0);
        b : out std_logic_vector (7 downto 0);
        c : out std_logic_vector (2 downto 0);
        d : out std_logic_vector (2 downto 0));
end named;

architecture behav of named is
  subtype idx is natural range 2 downto 0;
  type arr is array (idx) of std_logic;
begin
  (0 => b(7),
   1 => b(6),
   2 => b(5),
   3 => b(4),
   4 => b(3),
   5 => b(2),
   6 => b(1),
   7 => b(0)) <= a when rising_edge(clk);

  --  Any order.
  (2 => c(2), 0 => c(0), 1 => c(1)) <= a (2 downto 0);

  process (a)
    variable v0, v1, v2 : std_logic;
    variable t : arr;
  begin
    t := arr (a (5 downto 3));
    (1 => v1, 2 => v2, 0 => v0) := t;
    d <= v2 & v1 & v0;
  end process;
end behav;
