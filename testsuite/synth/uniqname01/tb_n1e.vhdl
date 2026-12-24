entity tb_n1e is
end tb_n1e;

architecture behav of tb_n1e is
  signal i, n2, o : bit;
begin
  dut : entity work.n1e port map (i, n2, o);

  process
  begin
    --  o <= not ((not i and n2) xor i)
    for a in bit loop
      for b in bit loop
        i <= a;
        n2 <= b;
        wait for 1 ns;
        assert o = (not ((not a and b) xor a)) severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
