entity rangeattr01 is
end;

architecture behav of rangeattr01 is
  signal up : bit_vector (2 to 5);
  signal down : bit_vector (9 downto 3);

  procedure check (v : bit_vector; l, r, lo, hi : integer; asc : boolean) is
  begin
    assert v'range'left = l and v'range'right = r severity failure;
    assert v'range'low = lo and v'range'high = hi severity failure;
    assert v'range'ascending = asc severity failure;
    assert v'reverse_range'left = r and v'reverse_range'right = l
      severity failure;
    assert v'reverse_range'low = lo and v'reverse_range'high = hi
      severity failure;
    assert v'reverse_range'ascending = not asc severity failure;
  end;

  --  The element subtype, with a range known only at run time.
  procedure check_element (n : natural) is
    subtype sub_t is integer range n downto 2;
    type arr_t is array (0 to 1) of sub_t;
    variable v : arr_t;
  begin
    assert arr_t'element'left = n and arr_t'element'right = 2
      severity failure;
    assert arr_t'element'low = 2 and arr_t'element'high = n severity failure;
    assert not arr_t'element'ascending severity failure;
  end;
begin
  process
  begin
    check_element (up'right);
    check (up, 2, 5, 2, 5, true);
    check (down, 9, 3, 3, 9, false);
    report "ok";
    wait;
  end process;
end;
