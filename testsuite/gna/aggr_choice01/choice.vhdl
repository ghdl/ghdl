--  An expression that creates a subtype (the slice) and that is associated
--  with several choices.
entity choice is
end choice;

architecture behav of choice is
  function par (v : bit_vector) return bit
  is
    variable r : bit := '0';
  begin
    for i in v'range loop
      r := r xor v (i);
    end loop;
    return r;
  end par;

  function cnt (v : bit_vector) return natural is
  begin
    return v'length * 100 + v'left;
  end cnt;

  type int_array is array (natural range <>) of natural;

  type mat is array (natural range <>) of bit_vector (0 to 7);

  procedure check (m : mat; i, k : natural)
  is
    variable n : int_array (0 to 5);
    variable y : bit_vector (0 to 4);
  begin
    n := (5 | 1 => cnt (m (i)(k to k + 2)),
          4 | 0 => cnt (m (i)(k + 1 to k + 1)),
          others => cnt (m (i)(0 to k)));
    assert n = (100 + k + 1, 300 + k, 100 * (k + 1), 100 * (k + 1),
                100 + k + 1, 300 + k) severity failure;

    y := (4 | 1 => par (m (i)(k to k + 3)), others => par (m (i)(k to k)));
    assert y (4) = (m (i)(k) xor m (i)(k + 1) xor m (i)(k + 2)
                    xor m (i)(k + 3)) severity failure;
    assert y = (m (i)(k), y (4), m (i)(k), m (i)(k), y (4))
      severity failure;
  end check;
begin
  process
  begin
    for k in 1 to 3 loop
      for i in 0 to 1 loop
        check (("01101011", "10010110"), i, k);
      end loop;
    end loop;
    report "end of test";
    wait;
  end process;
end behav;
