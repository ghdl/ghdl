--  Guard conditions that read elements and slices of signals.
entity blkguard01 is
end;

architecture behav of blkguard01 is
  type rec_t is record
    a : bit;
    v : bit_vector (0 to 3);
  end record;

  signal en : bit_vector (1 to 3) := "000";
  signal r : rec_t;
  signal s1, s2, s3 : bit := '0';
begin
  b1 : block (en (1) = '1')
  begin
    s1 <= guarded en (3);
  end block b1;

  b2 : block (en (1 to 2) = "01" or r.v (2) = '1')
  begin
    s2 <= guarded not s2 after 1 ns;
  end block b2;

  b3 : block (r.v (1 to 3) = "110")
  begin
    process (guard)
    begin
      if guard then
        s3 <= '1';
      end if;
    end process;
  end block b3;

  process
  begin
    en <= "001";
    wait for 1 ns;
    assert s1 = '0' and s2 = '0' and s3 = '0' severity failure;

    en <= "101";
    wait for 1 ns;
    assert s1 = '1' and s2 = '0' and s3 = '0' severity failure;

    en <= "000";
    wait for 1 ns;
    assert s1 = '1' and s2 = '0' and s3 = '0' severity failure;

    en <= "010";
    wait for 1500 ps;
    assert s1 = '1' and s2 = '1' and s3 = '0' severity failure;

    en <= "000";
    wait for 5 ns;
    --  The transaction scheduled before is still applied.
    assert s1 = '1' and s2 = '0' and s3 = '0' severity failure;

    r.v <= "0110";
    wait for 500 ps;
    assert s3 = '1' severity failure;
    report "done";
    wait;
  end process;
end behav;
