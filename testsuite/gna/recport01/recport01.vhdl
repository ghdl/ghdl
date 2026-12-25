--  Direct recursive instantiation with unconstrained ports: the bounds of
--  the formals come from ports of the same entity.
entity recport01_sub is
  generic (n : integer := 2);
  port (i : in bit_vector; o : out bit_vector);
end;

architecture behav of recport01_sub is
begin
  g: if n > 0 generate
    signal m : bit_vector (i'range);
  begin
    u : entity work.recport01_sub
      generic map (n - 1)
      port map (i, m);
    o <= not m;
  end;
  else generate
    assert i'length = 4 and i'left = 3 and o'right = 0 severity failure;
    o <= i;
  end generate;
end;

entity recport01 is
end;

architecture behav of recport01 is
  signal i, o : bit_vector (3 downto 0) := "1011";
begin
  u : entity work.recport01_sub
    generic map (3)
    port map (i, o);

  process
  begin
    wait for 1 ns;
    assert o = "0100" severity failure;
    i <= "0001";
    wait for 1 ns;
    assert o = "1110" severity failure;
    report "done";
    wait;
  end process;
end;
