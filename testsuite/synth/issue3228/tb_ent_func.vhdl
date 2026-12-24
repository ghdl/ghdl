entity tb_ent_func is
end;

architecture behav of tb_ent_func is
  signal a, b, o1, o2, o3 : bit;
  signal v, w, vo : bit_vector (3 downto 0);
begin
  dut : entity work.ent_func port map (a, b, o1, o2, o3, v, w, vo);

  process
  begin
    v <= "0011";
    w <= "0101";
    for i in bit loop
      for j in bit loop
        a <= i;
        b <= j;
        wait for 1 ns;
        assert o1 = (i and not j) severity failure;
        assert o2 = (i or not j) severity failure;
        assert o3 = (i and not j) severity failure;
        assert vo = "0110" severity failure;
      end loop;
    end loop;
    wait;
  end process;
end;
