--  Conversions, comparisons and edge functions of the ieee libraries,
--  computed by the run-time.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity conv is
end;

architecture behav of conv is
  signal clk : std_ulogic := '0';
  signal rises, falls : natural := 0;
begin
  clk <= '1' after 1 ns, 'H' after 2 ns, 'L' after 3 ns, 'H' after 4 ns,
         'X' after 5 ns, '0' after 6 ns;

  mon : process (clk)
  begin
    if rising_edge (clk) then
      rises <= rises + 1;
    end if;
    if falling_edge (clk) then
      falls <= falls + 1;
    end if;
  end process;

  process
    --  Variables, so that nothing is computed during analysis.
    variable s : std_logic_vector (7 downto 0) := "01XZUWLH";
    variable a : unsigned (7 downto 0) := x"c3";
    variable b : unsigned (0 to 3) := "0101";
    variable sa : signed (7 downto 0) := x"c3";
    variable sb : signed (1 to 4) := "1101";
    variable h : unsigned (3 downto 0) := "LH0H";
    variable l : unsigned (39 downto 0) := (0 => '1', others => '0');
    variable i : integer;
    variable n : natural;
  begin
    assert to_x01 (s) = "01XXXX01" report "to_x01" severity failure;
    assert to_x01z (s) = "01XZXX01" report "to_x01z" severity failure;
    assert to_ux01 (s) = "01XXUX01" report "to_ux01" severity failure;

    assert to_integer (a) = 195 and to_integer (sa) = -61
      and to_integer (h) = 5 and to_integer (l) = 1
      report "to_integer" severity failure;

    i := -3;
    n := 195;
    assert to_unsigned (n, 8) = a and to_signed (i, 4) = sb
      report "from integer" severity failure;
    assert resize (b, 6) = "000101" and resize (sb, 6) = "111101"
      and resize (a, 4) = "0011" and resize (sa, 4) = "1011"
      report "resize" severity failure;

    assert a > b and b < a and a >= n and a <= n and a = n and n = a
      and a /= b and h = b report "unsigned" severity failure;
    assert sa < sb and sb > sa and sa = -61 and -61 = sa and sa < i
      and i > sa and sb = i report "signed" severity failure;
    assert l = 1 and l < 2 and 2 > l report "long" severity failure;

    wait for 10 ns;
    assert rises = 2 and falls = 1 report "edges" severity failure;
    report "conv done";
    wait;
  end process;
end;
