--  "*" of ieee.numeric_std on two vectors, computed by the run-time: values,
--  bounds and metavalues.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity mul is
end;

architecture behav of mul is
  --  E is the expected value, (length - 1 downto 0).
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
    --  Wider than the words used to compute.
    variable w : unsigned (99 downto 0) := (others => '1');
    variable sw : signed (64 downto 0) := (others => '0');
    variable e : unsigned (199 downto 0) := (others => '0');
    variable se : signed (129 downto 0) := (others => '0');
  begin
    --  Every pair of 4 bits values.
    for i in 0 to 15 loop
      for j in 0 to 15 loop
        check (to_unsigned (i, 4) * to_unsigned (j, 4),
               std_logic_vector (to_unsigned (i * j, 8)));
        check (to_signed (i - 8, 4) * to_signed (j - 8, 4),
               std_logic_vector (to_signed ((i - 8) * (j - 8), 8)));
      end loop;
    end loop;

    --  Different lengths, directions and null operands.
    check (a * b, x"3cf");
    check (sa * sb, x"0b7");
    check (a * n, "");
    check (n * b, "");
    check (sa * sn, "");
    check (weak * weak, "00100100");

    --  Any metavalue in either operand.
    for i in meta'range loop
      m := "0000";
      m (i mod 4) := std_logic'value ("'" & meta (i) & "'");
      check (m * b, "XXXXXXXX");
      check (signed (m) * sa, "XXXXXXXXXXXX");
    end loop;

    --  (2 ** 100 - 1) squared is 2 ** 200 - 2 ** 101 + 1, and the square of
    --  the most negative value is positive.
    e (199 downto 101) := (others => '1');
    e (0) := '1';
    check (w * w, std_logic_vector (e));
    sw (64) := '1';
    se (128) := '1';
    check (sw * sw, std_logic_vector (se));

    --  Named association and forms using the vector ones.
    check ("*" (r => b, l => a), x"3cf");
    check (a * 3, x"0249");
    check (2 * sa, x"ff86");

    report "done";
    wait;
  end process;
end behav;
