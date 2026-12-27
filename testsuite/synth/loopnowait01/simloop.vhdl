entity simloop is
end;

architecture behav of simloop is
  --  Loops longer than the synthesis limit, evaluated during simulation.
  function count (m : natural) return natural is
    variable n : natural := 0;
  begin
    while n < m loop
      n := n + 1;
    end loop;
    return n;
  end;

  constant c : natural := count (1_500_000);
  signal s : natural := 2_000_000;
begin
  process
  begin
    wait for 1 ns;
    assert c = 1_500_000 severity failure;
    assert count (s) = 2_000_000 severity failure;
    wait;
  end process;
end;
