--  The value of an assignment to an aggregate is a part of the target: it must
--  be read before any assignment.
entity aggroverlap01 is
end aggroverlap01;

architecture behav of aggroverlap01 is
  type rec is record
    f : bit_vector (3 downto 0);
    g : bit;
  end record;
  type arr is array (0 to 1) of bit_vector (3 downto 0);
begin
  process
    variable v : bit_vector (3 downto 0);
    variable r : rec;
    variable x : arr;
    alias al : bit_vector (3 downto 0) is v;
    alias al2 : bit_vector (0 to 1) is al (3 downto 2);
  begin
    v := "0110";
    (v (0), v (1), v (3), v (2)) := v;
    assert v = "1010" severity failure;

    --  Slices.
    v := "0100";
    (v (2), v (1)) := v (3 downto 2);
    assert v = "0010" severity failure;
    v := "0100";
    (v (2), v (1)) := bit_vector'(v (3 downto 2));
    assert v = "0010" severity failure;

    --  Elements of records and arrays.
    r := ("0100", '0');
    (r.f (2), r.f (1)) := r.f (3 downto 2);
    assert r.f = "0010" severity failure;
    r := ("0110", '0');
    (r.f (3), r.f (2), r.f (0), r.f (1)) := r.f;
    assert r.f = "0101" severity failure;
    x (0) := "0010";
    (x (0)(0), x (0)(1), x (0)(2), x (0)(3)) := x (0);
    assert x (0) = "0100" severity failure;

    --  Aliases.
    v := "0100";
    (v (2), v (1)) := al (3 downto 2);
    assert v = "0010" severity failure;
    v := "0100";
    (al (2), al (1)) := v (3 downto 2);
    assert v = "0010" severity failure;
    v := "0100";
    (v (2), v (1)) := al2;
    assert v = "0010" severity failure;
    wait;
  end process;
end behav;
