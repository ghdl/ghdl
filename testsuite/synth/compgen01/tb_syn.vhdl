entity tb_syn is
end tb_syn;

architecture behav of tb_syn is
  signal i : integer range 0 to 15 := 4;
  signal b, bo : bit;
  signal o1, o2, o3, o4, o5, o6 : integer;
begin
  dut : entity work.syn
    port map (i => i, b => b, o1 => o1, o2 => o2, o3 => o3, o4 => o4,
              o5 => o5, o6 => o6, bo => bo);

  process
  begin
    for v in 0 to 15 loop
      i <= v;
      b <= bit'val (v mod 2);
      wait for 1 ns;
      assert o1 = v + 1 report "o1" severity failure;
      assert o2 = v - 1 report "o2" severity failure;
      assert o3 = v * v report "o3" severity failure;
      assert o4 = v + 1 report "o4" severity failure;
      assert o5 = v * 2 report "o5" severity failure;
      assert o6 = v + 100 report "o6" severity failure;
      assert bo = not b report "bo" severity failure;
    end loop;
    wait;
  end process;
end behav;
