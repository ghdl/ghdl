entity rec_aggr01 is end;
architecture behav of rec_aggr01 is
  type my_rec is record
    a : bit;
    w : bit_vector;
    n : natural;
    s : string;
  end record;
  subtype rec2 is my_rec (w (1 downto 0), s (1 to 3));
  signal cnt : natural := 0;

  function img (v : my_rec) return string is
  begin
    return bit'image (v.a) & to_string (v.w) & integer'image (v.n) & v.s
      & integer'image (v.w'length) & integer'image (v.s'length);
  end;
  function is_eq (v : my_rec) return boolean is
  begin
    return v = ('0', "10", 5, "abc");
  end;
  procedure check (v : my_rec; r : boolean) is
  begin
    assert (v = ('0', "10", 5, "abc")) = r severity failure;
    assert (v /= ('0', "10", 5, "abc")) = not r severity failure;
  end check;
  procedure pack (a : bit; w : bit_vector; n : natural; s : string; r : boolean) is
  begin
    check (v.a => a, v.w => w, v.n => n, v.s => s, r => r);
  end pack;
  constant c : my_rec := ('0', "10", 5, "abc");
begin
  process
    variable v : rec2 := ('0', "10", 5, "abc");
    variable k : natural := 5;
  begin
    pack ('0', "10", 5, "abc", true);
    pack ('0', "11", 5, "abc", false);
    pack ('0', "10", 5, "abcd", false);
    pack ('0', "101", 5, "abc", false);
    pack ('0', "10", 4, "abc", false);
    assert v = c and is_eq (v) and is_eq (c) severity failure;
    assert img (('1', "1101", 7, "xy")) = "'1'11017xy42" severity failure;
    assert img (('1', "1101", k, "xy")) = "'1'11015xy42" severity failure;
    assert img (c) = "'0'105abc23" severity failure;
    v := ('1', "01", 6, "xyz");
    assert v = my_rec'('1', "01", 6, "xyz") severity failure;
    assert not is_eq (v) severity failure;
    report "ok";
    wait;
  end process;
end;
