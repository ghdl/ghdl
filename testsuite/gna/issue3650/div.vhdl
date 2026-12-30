--  "/", "rem" and "mod" of ieee.numeric_std on two vectors, computed by the
--  run-time: values, bounds and metavalues.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity div is
end;

architecture behav of div is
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

  --  The value of V on 6 bits, wrapped.
  function s6 (v : integer) return std_logic_vector is
  begin
    return std_logic_vector (to_unsigned (v mod 64, 6));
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
    constant meta : string := "UXZW-";
    variable m : unsigned (3 downto 0);
    variable w : unsigned (99 downto 0) := (others => '1');
    variable d : unsigned (69 downto 0) := (others => '0');
    variable q : unsigned (99 downto 0) := (others => '0');
    variable min : signed (64 downto 0) := (others => '0');
    variable m1 : signed (64 downto 0) := (others => '1');
  begin
    --  Every pair of 6 bits values, except a division by zero.  This includes
    --  -32 / -1.
    for i in 0 to 63 loop
      for j in 1 to 63 loop
        check (to_unsigned (i, 6) / to_unsigned (j, 6), s6 (i / j));
        check (to_unsigned (i, 6) rem to_unsigned (j, 6), s6 (i rem j));
        check (to_unsigned (i, 6) mod to_unsigned (j, 6), s6 (i mod j));
      end loop;
    end loop;
    for i in integer range -32 to 31 loop
      for j in integer range -32 to 31 loop
        next when j = 0;
        check (to_signed (i, 6) / to_signed (j, 6), s6 (i / j));
        check (to_signed (i, 6) rem to_signed (j, 6), s6 (i rem j));
        check (to_signed (i, 6) mod to_signed (j, 6), s6 (i mod j));
      end loop;
    end loop;

    --  Different lengths, directions and null operands.
    check (a / b, x"27");
    check (a rem b, x"0");
    check (b mod a, x"05");
    check (sa / sb, x"14");
    check (sa rem sb, x"f");
    check (sa mod sb, x"f");
    check (a / n, "");
    check (n rem b, "");
    check (sa mod sn, "");

    --  Any metavalue in either operand.
    for i in meta'range loop
      m := "0001";
      m (i mod 4) := std_logic'value ("'" & meta (i) & "'");
      check (a / m, "XXXXXXXX");
      check (a rem m, "XXXX");
      check (signed (m) mod sa, "XXXXXXXX");
    end loop;

    --  (2 ** 100 - 1) / (2 ** 69 + 1) is 2 ** 31 - 1, and the remainder is
    --  2 ** 69 - 2 ** 31.
    d (69) := '1';
    d (0) := '1';
    q (30 downto 0) := (others => '1');
    check (w / d, std_logic_vector (q));
    q := (others => '0');
    q (68 downto 31) := (others => '1');
    check (w rem d, std_logic_vector (q (69 downto 0)));
    min (64) := '1';
    check (min / m1, std_logic_vector (min));
    check (min rem m1, (64 downto 0 => '0'));

    --  Forms using the vector ones.
    check ("/" (r => b, l => a), x"27");
    check (a mod 7, x"06");
    check (sa / 2, x"e2");

    report "done";
    wait;
  end process;
end behav;
