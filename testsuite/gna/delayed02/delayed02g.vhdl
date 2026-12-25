entity delayed02g is end;
architecture a of delayed02g is
  signal s, t : bit; signal x, y : boolean;
begin
  b1 : block (s'stable (1 ns) and t = '1') begin x <= guard; end block;
  b2 : block (t'stable (1 ns) and s = '1') begin y <= guard; end block;
  process begin
    s <= '1' after 1 ns; t <= '1' after 2 ns; wait for 2500 ps;
    assert x and not y severity failure;
    wait for 1 ns;
    assert x and y severity failure;
    s <= '0', '1' after 1 ns; t <= '0', '1' after 1 ns; wait for 100 ps;
    assert not x and not y severity failure;
    wait for 1 ns; assert not x and not y severity failure;
    wait for 1 ns; assert x and y severity failure;
    report "done"; wait;
  end process;
end;
