entity tb_val is
end tb_val;

architecture behav of tb_val is
  signal o : boolean;
begin
  dut : entity work.val port map (o);

  process
  begin
    wait for 1 ns;
    assert o severity failure;
    wait;
  end process;
end behav;
