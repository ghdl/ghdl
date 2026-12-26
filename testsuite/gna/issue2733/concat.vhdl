entity concat is
end;

architecture a of concat is
  signal a : bit_vector (1 downto 0) := "10";
  signal b : bit_vector (2 downto 0) := "011";
  signal s5 : bit_vector (4 downto 0);
  signal s6 : bit_vector (0 to 5);
  type str2_array is array (natural range <>) of string (1 to 2);
  signal t : str2_array (0 to 1);
begin
  --  All lengths match.
  s5 <= a & b;
  s6 <= (a & ('1' & b)) when b (0) = '1' else a & a & '0' & '1';
  t <= "ab" & string'("cd");

  process
    variable v : bit_vector (0 to 3);
  begin
    v := a & "11";
    wait for 1 ns;
    assert v = "1011" severity failure;
    assert s5 = "10011" severity failure;
    assert s6 = "101011" severity failure;
    assert t (1) = "cd" severity failure;
    wait;
  end process;
end;
