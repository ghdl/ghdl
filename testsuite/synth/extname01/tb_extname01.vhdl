entity tb_extname01 is
end tb_extname01;

architecture behav of tb_extname01 is
  signal a, b, r : bit;
begin
  dut : entity work.extname01
    port map (a, b, r);

  process
  begin
    for i in bit loop
      for j in bit loop
        a <= i;
        b <= j;
        wait for 1 ns;
        assert r = (i and not (i xor j)) severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
