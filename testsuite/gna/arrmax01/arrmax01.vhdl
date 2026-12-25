--  Maximum and minimum of two locally static arrays.
entity arrmax01 is
end arrmax01;

architecture behav of arrmax01 is
  constant a : bit_vector (7 downto 0) := x"a5";
  constant b : bit_vector (0 to 7) := x"b0";
  constant c : bit_vector (0 to 3) := "1011";

  type int_arr is array (natural range <>) of integer;
  constant i1 : int_arr (0 to 2) := (1, 2, 3);
  constant i2 : int_arr (2 to 4) := (1, 3, 0);

  constant m1 : bit_vector := maximum (a, b);
  constant m2 : bit_vector := minimum (a, b);
  constant m3 : bit_vector := minimum (b, c);
  constant m4 : int_arr := maximum (i1, i2);
  constant m5 : string := maximum ("abc", "abd") & minimum ("x", "wz");
begin
  process
  begin
    assert m1 = x"b0" and m1'left = 0 severity failure;
    assert m2 = x"a5" and m2'left = 7 severity failure;
    assert m3 = "1011" severity failure;
    assert m4 = (1, 3, 0) and m4'left = 2 severity failure;
    assert m5 = "abdwz" severity failure;
    case a is
      when maximum (a, x"a4") =>
        null;
      when others =>
        assert false severity failure;
    end case;
    wait;
  end process;
end behav;
