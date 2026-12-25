library ieee; use ieee.std_logic_1164.all;
entity tb_conv_arr01 is end;
architecture behav of tb_conv_arr01 is
  signal a, b, c, x, y, z : std_logic_vector (7 downto 0);
begin
  dut : entity work.conv_arr01 port map (a, b, c, x, y, z);
  process
  begin
    a <= x"12"; b <= x"34"; c <= x"56";
    wait for 1 ns;
    assert x = x"12" and y = x"cb" and z = x"56" severity failure;
    wait;
  end process;
end;
