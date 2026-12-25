entity tb_buffer01 is
end;

architecture behav of tb_buffer01 is
  signal a, b : integer range 0 to 7;
  signal c : bit_vector (1 downto 0);
begin
  dut : entity work.buffer01 port map (a, b, c);

  process
  begin
    for i in 0 to 7 loop
      a <= i;
      wait for 1 ns;
      assert b = i severity failure;
      assert (c = "10") = (i = 3) and (c = "01") = (i /= 3) severity failure;
    end loop;
    wait;
  end process;
end;
