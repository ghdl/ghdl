entity dir is
end dir;

architecture behav of dir is
  signal a : bit_vector (7 downto 0);

  procedure proc (signal v : in bit_vector) is
  begin
    wait for 1 ns;
  end proc;
begin
  process
  begin
    --  The range of V is 0 to 7, so the direction of the slice is wrong.
    proc (v (0 to 3) => a (3 downto 0),
          v (7 downto 4) => a (7 downto 4));
    wait;
  end process;
end behav;
