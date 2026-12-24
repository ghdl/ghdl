entity tb_bug1 is
end tb_bug1;

architecture behav of tb_bug1 is
  signal a, y : bit_vector (7 downto 0);
begin
  dut : entity work.bug1 port map (a, y);

  process
  begin
    a <= x"a5";
    wait for 1 ns;
    assert y = x"4b" severity failure;
    wait;
  end process;
end behav;
