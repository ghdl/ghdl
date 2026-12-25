library ieee; use ieee.std_logic_1164.all;
entity tb_attrpos01 is end;
architecture behav of tb_attrpos01 is
  signal a, b, c : std_logic := '0'; signal k : natural range 2 to 3; signal o : natural range 0 to 15;
  signal d : bit; signal e : natural range 0 to 1;
begin
  dut : entity work.attrpos01 port map (a, b, k, o, c, d, e);
  process begin
    for i in 0 to 3 loop
      a <= '1' when i mod 2 = 1 else '0'; b <= '1' when i / 2 = 1 else '0'; k <= 2 + i mod 2;
      wait for 1 ns;
      assert o = 2 + i mod 2 + 4 * (i / 2) severity failure;
      assert c = a and d = to_bit (a) severity failure;
      assert (e = 1) = (i = 3) severity failure;
    end loop;
    wait;
  end process;
end;
