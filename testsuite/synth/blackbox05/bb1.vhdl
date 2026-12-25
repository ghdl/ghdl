--  Type of the generics of a black box, and of the attributes.
entity bb1 is
  port (a : in bit;
        b : out bit_vector (0 to 1));
end;

architecture behav of bb1 is
  component bb1_box is
    generic (n : integer; p : natural; s : string; b : boolean;
             r : real; t : time);
    port (i : in bit; o : out bit);
  end component;

  attribute n : integer;
  attribute r : real;
  attribute t : time;
  signal q : bit;
  attribute n of q : signal is -3;
  attribute r of q : signal is 1.5;
  attribute t of q : signal is 2 ps;
begin
  q <= not a;
  u1 : bb1_box
    generic map (-5, 7, "ab", true, 2.5, 3 ns)
    port map (q, b (0));
  u2 : bb1_box
    generic map (6, 8, "abc", false, -1.0, 1 us)
    port map (q, b (1));
end;
