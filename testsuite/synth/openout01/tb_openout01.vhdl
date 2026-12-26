entity tb_openout01 is end;
architecture behav of tb_openout01 is
  signal i : bit_vector (3 downto 0); signal o : bit_vector (1 downto 0); signal p : bit;
begin
  dut : entity work.openout01 port map (i, o, p);
  process begin
    for k in 0 to 3 loop
      i <= "01" & bit'val (k / 2) & bit'val (k mod 2); wait for 1 ns;
      assert o = not i (1 downto 0) and p = not i (1) severity failure;
    end loop;
    wait;
  end process;
end;
