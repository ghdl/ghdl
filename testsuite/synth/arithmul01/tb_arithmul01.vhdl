entity tb_arithmul01 is
end tb_arithmul01;

architecture behav of tb_arithmul01 is
  signal us, su, ss, uu : integer;
begin
  dut : entity work.arithmul01
    port map (us => us, su => su, ss => ss, uu => uu);

  process
  begin
    wait for 1 ns;
    assert us = 0 report "unsigned * signed" severity failure;
    assert su = 0 report "signed * unsigned" severity failure;
    assert ss = 0 report "signed * signed" severity failure;
    assert uu = 0 report "unsigned * unsigned" severity failure;
    wait;
  end process;
end behav;
