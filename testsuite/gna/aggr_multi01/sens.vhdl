--  A signal read in an aggregate of a multi-dimensional array is in the
--  sensitivity list.
entity sens is
end sens;

architecture behav of sens is
  type mat is array (1 to 2, 0 to 2) of bit;
  type cube is array (1 to 2, 1 to 2, 0 to 1) of bit;
  signal s, s2 : bit;
  signal m1, m2, m3 : mat;
  signal c1 : cube;
begin
  m1 <= (others => (others => s));
  m2 <= (1 => "010", 2 => ('1', s, '0'));
  c1 <= (1 => ("01", "10"), 2 => (1 => (others => '0'), 2 => ('1', s2)));

  process (all)
    variable v : mat;
  begin
    v := (1 => (0 => s, others => '1'), others => (others => '0'));
    m3 <= v;
  end process;

  process
  begin
    for i in bit loop
      s <= i;
      s2 <= not i;
      wait for 1 ns;
      assert m1 = ((i, i, i), (i, i, i)) severity failure;
      assert m2 = (('0', '1', '0'), ('1', i, '0')) severity failure;
      assert m3 = ((i, '1', '1'), ('0', '0', '0')) severity failure;
      assert c1 (2, 2, 1) = not i severity failure;
    end loop;
    report "end of test";
    wait;
  end process;
end behav;
