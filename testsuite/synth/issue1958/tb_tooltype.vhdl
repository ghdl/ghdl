entity tb_tooltype is
  generic (expected : bit_vector := "01");
end tb_tooltype;

architecture behav of tb_tooltype is
  signal o : bit_vector (1 downto 0);
begin
  dut : entity work.tooltype
    port map (o => o);

  process
  begin
    wait for 1 ns;
    assert o = expected report "bad value" severity failure;
    wait;
  end process;
end behav;
