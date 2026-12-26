--  Lengths of the slices don't match: a bound check failure at run-time.
entity sliceassoc01 is
end sliceassoc01;

architecture behav of sliceassoc01 is
  signal s : bit_vector (7 downto 0);
  signal a : bit_vector (7 downto 0) := x"33";

  procedure upd (signal x : inout bit_vector (7 downto 0)) is
  begin
    x (6 downto 6) <= a (1 downto 0);
  end upd;
begin
  process
  begin
    upd (s);
    wait;
  end process;
end behav;
