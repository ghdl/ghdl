entity tb_aggrtarg05 is
end tb_aggrtarg05;

architecture behav of tb_aggrtarg05 is
  signal a, o1, o2, o3, o4, o5 : bit_vector (7 downto 0);
  signal n : natural range 0 to 3;

  function to_bv (v : natural) return bit_vector is
    variable res : bit_vector (7 downto 0);
  begin
    for i in res'reverse_range loop
      res (i) := bit'val ((v / 2**i) mod 2);
    end loop;
    return res;
  end to_bv;
begin
  dut : entity work.aggrtarg05
    port map (a => a, n => n, o1 => o1, o2 => o2, o3 => o3, o4 => o4,
              o5 => o5);

  process
    variable x, y : bit_vector (7 downto 0);
  begin
    for i in 0 to 255 loop
      for j in 0 to 3 loop
        a <= to_bv (i);
        n <= j;
        wait for 1 ns;
        assert o1 = a report "o1" severity failure;

        x := a;
        x (1 downto 0) := a (4 downto 3);
        x (5 downto 4) := a (2 downto 1);
        y := x;
        x (0) := y (j + 2);
        x (1) := y (j + 1);
        x (2) := y (j);
        assert o2 = x report "o2" severity failure;

        x := a (3 downto 0) & a (7 downto 4);
        assert o3 = x report "o3" severity failure;
        y := x (7) & x (5 downto 0) & x (0);
        assert o4 = y (7 downto 5) & y (6 downto 2) report "o4" severity failure;

        assert o5 = "10101100" report "o5" severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
