--  "+" and "-" of ieee.numeric_std on two vectors, computed by the run-time:
--  values, bounds and metavalues.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb is
end;

architecture behav of tb is
  --  Value and bounds of a result: E is (length - 1 downto 0), or
  --  (0 downto 1) if null.
  procedure check (v : unsigned; e : std_logic_vector) is
  begin
    assert v'length = e'length and not v'ascending
      and std_logic_vector (v) = e
      report "bad unsigned result" severity failure;
    if v'length = 0 then
      assert v'left = 0 and v'right = 1 report "bad null" severity failure;
    else
      assert v'right = 0 report "bad bounds" severity failure;
    end if;
  end;

  procedure check (v : signed; e : std_logic_vector) is
  begin
    check (unsigned (v), e);
  end;
begin
  process
    --  Variables, so that nothing is computed during analysis.
    variable a : unsigned (7 downto 0) := x"c3";
    variable b : unsigned (1 to 4) := x"5";
    variable n : unsigned (0 downto 1);
    variable sa : signed (7 downto 0) := x"c3";
    variable sb : signed (1 to 4) := x"d";
    variable sn : signed (0 downto 1);
    variable weak : unsigned (3 downto 0) := "LHHL";
    constant meta : string := "UXZW-";
    variable m : unsigned (3 downto 0);
    variable acc : unsigned (31 downto 0) := (others => '0');
    variable wide : unsigned (99999 downto 0) := (others => '1');
    variable one : unsigned (99999 downto 0) := (others => '0');
  begin
    --  Every pair of 4 bits values.
    for i in 0 to 15 loop
      for j in 0 to 15 loop
        check (to_unsigned (i, 4) + to_unsigned (j, 4),
               std_logic_vector (to_unsigned ((i + j) mod 16, 4)));
        check (to_unsigned (i, 4) - to_unsigned (j, 4),
               std_logic_vector (to_unsigned ((i - j) mod 16, 4)));
        check (to_signed (i - 8, 4) + to_signed (j - 8, 4),
               std_logic_vector (to_unsigned ((i + j - 16) mod 16, 4)));
        check (to_signed (i - 8, 4) - to_signed (j - 8, 4),
               std_logic_vector (to_unsigned ((i - j) mod 16, 4)));
      end loop;
    end loop;

    --  Different lengths, directions and null operands.
    check (a + b, x"c8");
    check (b - a, x"42");
    check (sa + sb, x"c0");
    check (sb - sa, x"3a");
    check (a + n, "");
    check (n - b, "");
    check (sa - sn, "");
    check (weak + weak, "1100");

    --  Any metavalue in either operand.
    for i in meta'range loop
      m := "0000";
      m (i mod 4) := std_logic'value ("'" & meta (i) & "'");
      check (m + b, "XXXX");
      check (b - m, "XXXX");
      check (signed (m) + sa, "XXXXXXXX");
      check (sa - signed (m), "XXXXXXXX");
    end loop;

    --  Named association, forms using the vector ones, many and wide
    --  operands.
    check ("-" (r => b, l => a), x"be");
    check (a + 1 - b, x"bf");
    one (0) := '1';
    for i in 1 to 100000 loop
      acc := acc + to_unsigned (i mod 1000, 32) + 1;
    end loop;
    assert acc = 50050000 report "bad sum" severity failure;
    for i in 1 to 100 loop
      wide := wide + one - one - one;
    end loop;
    assert wide = unsigned'(99999 downto 0 => '1') - 100
      report "bad wide result" severity failure;

    report "done";
    wait;
  end process;
end behav;
