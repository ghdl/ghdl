--  Aggregates of signals as targets: the values are within the ranges.
entity aggrtarg04 is
end aggrtarg04;

architecture behav of aggrtarg04 is
  subtype small is integer range 0 to 9;
  type int_arr is array (natural range <>) of integer;
  type int_mat is array (natural range <>, natural range <>) of integer;
  type rec_in is record
    a : integer;
    b : int_arr (0 to 1);
  end record;
  type rec is record
    r : rec_in;
    i : integer;
  end record;
  signal src : rec := ((1, (2, 3)), 4);
  signal s1, s2, s3, s4 : small;
  signal a, b, c, d : small;
  signal sl : int_arr (1 to 2);
  signal m1, m2, m3, m4 : small;
  signal n1, n2 : small;
  signal nb : int_arr (0 to 1);
begin
  ((s1, (s2, s3)), s4) <= src;

  (i => n1, r => (a => n2, b => nb)) <= src;

  process
  begin
    (a, b) <= int_arr'(5, 6);
    wait for 1 ns;
    assert a = 5 and b = 6 severity failure;
    assert s1 = 1 and s2 = 2 and s3 = 3 and s4 = 4 severity failure;
    assert n1 = 4 and n2 = 1 severity failure;

    --  A slice may have any value.
    (a, sl, b) <= int_arr'(7, 100, -100, 8);
    wait for 1 ns;
    assert a = 7 and b = 8 and sl = (100, -100) severity failure;

    (a, b) <= int_arr'(1, 2), int_arr'(3, 4) after 2 ns;
    wait for 1 ns;
    assert a = 1 and b = 2 severity failure;
    wait for 2 ns;
    assert a = 3 and b = 4 severity failure;

    ((m1, m2), (m3, m4)) <= int_mat'((1, 2), (3, 4));
    wait for 1 ns;
    assert m1 = 1 and m2 = 2 and m3 = 3 and m4 = 4 severity failure;
    report "end of test";
    wait;
  end process;
end behav;
