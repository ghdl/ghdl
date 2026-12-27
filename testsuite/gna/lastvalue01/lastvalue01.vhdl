entity lastvalue01 is
end;

architecture behav of lastvalue01 is
  type rec is record
    a : natural;
    b : bit_vector (1 downto 0);
  end record;

  signal v : bit_vector (1 downto 0) := "00";
  signal r : rec := (1, "00");
  signal n : bit_vector (1 downto 0) := "10";
begin
  process
  begin
    --  No event yet.
    assert v'last_value = "00" severity failure;
    assert n'last_value = "10" severity failure;

    wait for 1 ns;
    v (0) <= '1';
    r.a <= 2;
    wait for 0 ns;
    assert v = "01" and v'last_value = "00" severity failure;
    assert r = (2, "00") and r'last_value = (1, "00") severity failure;

    --  Same time, but the next delta cycle.
    v (1) <= '1';
    r.b (0) <= '1';
    wait for 0 ns;
    assert v = "11" and v'last_value = "01" severity failure;
    assert r = (2, "01") and r'last_value = (2, "00") severity failure;

    --  No event in this delta cycle: no change.
    wait for 0 ns;
    assert v'last_value = "01" severity failure;

    --  Both elements in one cycle.
    v <= "00";
    wait for 0 ns;
    assert v = "00" and v'last_value = "11" severity failure;

    --  At different times.
    v (0) <= '1' after 1 ns;
    v (1) <= '1' after 2 ns;
    wait for 3 ns;
    assert v = "11" and v'last_value = "01" severity failure;
    assert v'last_event = 1 ns severity failure;

    assert n'last_value = "10" severity failure;
    report "test ok";
    wait;
  end process;
end behav;
