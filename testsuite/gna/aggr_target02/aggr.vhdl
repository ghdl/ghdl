--  Slices as elements of the target aggregate of a variable assignment.
entity aggr is
end aggr;

architecture behav of aggr is
  type rec is record
    a : bit;
    v : bit_vector (3 downto 0);
  end record;
  type rec_array is array (natural range <>) of rec;
begin
  process
    function f return bit_vector is
    begin
      return x"c3";
    end f;

    variable a, b : bit_vector (7 downto 0) := x"00";
    variable u    : bit_vector (0 to 7) := x"00";
    variable x    : bit_vector (7 downto 0) := x"a5";
    variable c    : bit;
    variable r1, r2 : rec_array (0 to 2);
  begin
    (a (7 downto 4), b (3 downto 0)) := x;
    assert a = x"a0" and b = x"05" severity failure;

    (c, a (2 downto 0), u (4 to 7)) := f;
    assert c = '1' and a = x"a4" and u = x"03" severity failure;

    --  Overlap.
    a := x;
    (a (3 downto 0), a (7 downto 4)) := a;
    assert a = x"5a" severity failure;

    (r1 (0 to 1), r2 (2)) :=
      rec_array'(('1', x"3"), ('0', x"5"), ('1', x"9"));
    assert r1 (0) = ('1', x"3") and r1 (1) = ('0', x"5")
      and r2 (2) = ('1', x"9") severity failure;
    report "ok";
    wait;
  end process;
end behav;
