entity tb_rangeattr01 is
end;

architecture behav of tb_rangeattr01 is
  signal up : bit_vector (2 to 5);
  signal down : bit_vector (9 downto 3);
  signal r1, r2 : bit_vector (7 downto 0);
begin
  dut: entity work.rangeattr01
    port map (up, down, r1, r2);

  process
  begin
    wait for 1 ns;
    --  2 + 16 * 5 + 1 + (5 - 2) + (5 - 2)
    assert r1 = x"59" severity failure;
    --  9 + 16 * 3 + 2 + (9 - 3) + (3 - 9)
    assert r2 = x"3b" severity failure;
    wait;
  end process;
end;
