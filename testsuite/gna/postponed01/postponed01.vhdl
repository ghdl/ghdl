entity postponed01 is end;
architecture a of postponed01 is
  signal s : bit;
begin
  postponed process
    variable n : natural := 0;
  begin
    wait on s for 1 ns;
    n := n + 1;
    assert now = n * 1 ns severity failure;
    if n = 5 then
      report "p1 done";
      wait;
    end if;
  end process;
  postponed process
    variable n : natural := 0;
  begin
    wait for 1 ns;
    n := n + 1;
    assert now = n * 1 ns severity failure;
    if n = 5 then
      report "p2 done";
      wait;
    end if;
  end process;
  process begin
    --  Several delta cycles after the timeouts of the postponed processes.
    for i in 1 to 6 loop
      wait for 1 ns;
      wait for 0 ns;
      wait for 0 ns;
    end loop;
    wait;
  end process;
end;
