entity tb_bb1 is
end;

architecture behav of tb_bb1 is
  signal a : bit;
  signal b : bit_vector (0 to 1);
begin
  dut : entity work.bb1 port map (a, b);

  process
  begin
    a <= '1';
    wait for 1 ns;
    assert b = "10" severity failure;
    a <= '0';
    wait for 1 ns;
    assert b = "11" severity failure;
    wait;
  end process;
end;
