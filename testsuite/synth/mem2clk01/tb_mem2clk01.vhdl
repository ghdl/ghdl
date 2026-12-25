library ieee; use ieee.std_logic_1164.all; use ieee.numeric_std.all;
entity tb_mem2clk01 is end;
architecture behav of tb_mem2clk01 is
  signal clk_a, clk_b, read_a, read_b, write_a, write_b : std_logic := '0';
  signal addr_a, addr_b : std_logic_vector (2 downto 0) := "000";
  signal data_read_a, data_write_a, data_read_b, data_write_b : std_logic_vector (3 downto 0) := "0000";
begin
  dut : entity work.mem2clk01
    port map (clk_a => clk_a, read_a => read_a, write_a => write_a, addr_a => addr_a,
              data_read_a => data_read_a, data_write_a => data_write_a,
              clk_b => clk_b, read_b => read_b, write_b => write_b, addr_b => addr_b,
              data_read_b => data_read_b, data_write_b => data_write_b);
  process
    type mem_t is array (0 to 7) of std_logic_vector (3 downto 0);
    variable mem : mem_t := (others => "0000");
    variable r : unsigned (11 downto 0) := x"5a3";
    variable ra, rb : std_logic_vector (3 downto 0);
    variable va, vb : boolean := false;
  begin
    for i in 0 to 999 loop
      r := r (10 downto 0) & (r (11) xor r (5) xor r (3) xor r (0));
      read_a <= r (0); write_a <= r (1); addr_a <= std_logic_vector (r (4 downto 2));
      read_b <= r (0); write_b <= r (1); addr_b <= std_logic_vector (r (4 downto 2));
      data_write_a <= std_logic_vector (r (8 downto 5)); data_write_b <= std_logic_vector (r (8 downto 5));
      wait for 1 ns;
      if r (9) = '1' then
        clk_a <= '1';
        if r (0) = '1' then ra := mem (to_integer (r (4 downto 2))); va := true; end if;
      else
        clk_b <= '1';
        if r (0) = '1' then rb := mem (to_integer (r (4 downto 2))); vb := true; end if;
      end if;
      if r (1) = '1' then mem (to_integer (r (4 downto 2))) := std_logic_vector (r (8 downto 5)); end if;
      wait for 1 ns;
      assert not va or data_read_a = ra severity failure;
      assert not vb or data_read_b = rb severity failure;
      clk_a <= '0'; clk_b <= '0';
      wait for 1 ns;
    end loop;
    wait;
  end process;
end;
