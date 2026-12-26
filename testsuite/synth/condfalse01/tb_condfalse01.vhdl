entity tb_condfalse01 is
end tb_condfalse01;

architecture behav of tb_condfalse01 is
  signal a : bit_vector (3 downto 0);
  signal n : natural range 0 to 3;
  signal o1, o2 : bit_vector (3 downto 0);
  signal o3 : bit;
begin
  dut : entity work.condfalse01
    port map (a, n, o1, o2, o3);

  process
    variable r : bit;
  begin
    for i in 0 to 15 loop
      for j in a'range loop
        if (i / 2**j) mod 2 = 1 then
          a (j) <= '1';
        else
          a (j) <= '0';
        end if;
      end loop;
      for j in 0 to 3 loop
        n <= j;
        wait for 1 ns;
        assert o1 = a (2 downto 0) & a (j) severity failure;
        assert o2 = '0' & a (3 downto 1) severity failure;
        if a (1) = '1' then
          r := a (0);
        else
          r := a (j);
        end if;
        assert o3 = r severity failure;
      end loop;
    end loop;
    wait;
  end process;
end behav;
