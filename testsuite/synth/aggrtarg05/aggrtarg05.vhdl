--  The value assigned to an aggregate is a part of the target: it must be read
--  before any assignment.
entity aggrtarg05 is
  port (a : in bit_vector (7 downto 0);
        n : in natural range 0 to 3;
        o1, o2, o3, o4, o5 : out bit_vector (7 downto 0));
end aggrtarg05;

architecture behav of aggrtarg05 is
  type pair is record
    l, r : bit_vector (3 downto 0);
  end record;
  type arr is array (0 to 1) of bit_vector (3 downto 0);
begin
  process (all)
    variable v, w : bit_vector (7 downto 0);
    variable p : pair;
    variable t : arr;
    variable s : bit_vector (3 downto 0);
    alias al : bit_vector (3 downto 0) is s;
  begin
    --  Whole variable.
    v := a;
    w := x"00";
    (v (3 downto 0), w (3 downto 0)) := v;
    o1 <= v (3 downto 0) & w (3 downto 0);

    --  Slice of a variable, then a slice with a dynamic offset.
    v := a;
    (v (1 downto 0), v (5 downto 4)) := v (4 downto 1);
    (v (0), v (1), v (2)) := bit_vector'(v (n + 2 downto n));
    o2 <= v;

    --  Record and array.
    p := (a (7 downto 4), a (3 downto 0));
    (p.r, p.l) := p;
    o3 <= p.l & p.r;
    t := (a (7 downto 4), a (3 downto 0));
    (t (1), t (0)) := t;
    v (7 downto 4) := t (0);
    v (3 downto 0) := t (1);
    v (6 downto 1) := v (5 downto 0);
    v (4 downto 0) := v (6 downto 2);
    o4 <= v;

    --  Static values.
    s := "0110";
    (s (0), s (1), s (3), s (2)) := s;
    o5 (7 downto 4) <= s;
    (s (1 downto 0), v (1 downto 0)) := al;
    (s (2), s (1)) := s (3 downto 2);
    o5 (3 downto 0) <= s;
  end process;
end behav;
