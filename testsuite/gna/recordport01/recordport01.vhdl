--  Ports of a record type from an interface package, whose elements have a
--  width given by a generic of the package.
package widths is
  generic (bits : positive := 10);
  type frame is record
    tag : bit_vector (1 to bits);
    seq : natural;
    rev : bit_vector (bits downto 1);
  end record;
  type bundle is record head : frame; last : bit; end record;
end package;

entity forward is
  generic (package w is new work.widths generic map (<>));
  port (i : in w.frame; j : in w.bundle; o : out w.frame);
end;

architecture behav of forward is
begin
  o <= i;

  process
  begin
    wait for 1 ns;
    assert i.tag = "101" and i.seq = 5 and i.rev = "011" severity failure;
    assert j.head.tag = "101" and j.head.rev = "011" severity failure;
    assert j.last = '1' severity failure;
    wait;
  end process;
end;

entity recordport01 is
end;

architecture behav of recordport01 is
  package w3 is new work.widths generic map (bits => 3);
  signal src, dst : w3.frame;
  signal grp : w3.bundle;
begin
  src <= (tag => "101", seq => 5, rev => "011");
  grp <= (head => src, last => '1');

  dut : entity work.forward generic map (w => w3)
    port map (i => src, j => grp, o => dst);

  process
  begin
    wait for 2 ns;
    assert dst.tag = "101" and dst.seq = 5 and dst.rev = "011"
      severity failure;
    wait;
  end process;
end;
