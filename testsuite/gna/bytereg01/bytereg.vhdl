--  Boolean expressions that need many byte registers.
entity bytereg is
end bytereg;

architecture behav of bytereg is
  signal a : boolean;
  signal b : boolean;
  signal c : boolean;
  signal d : boolean;
  signal e : boolean;
  signal f : boolean;
  signal g : boolean;
  signal h : boolean;

  procedure check (num : natural; n : natural; res : boolean;
                   ref : bit_vector (0 to 255)) is
  begin
    assert res = (ref (n) = '1')
      report "expression " & natural'image (num) & " is wrong for "
      & natural'image (n) severity failure;
  end check;
begin
  process
    variable res : boolean;
  begin
    for n in 0 to 255 loop
      a <= (n / 1) mod 2 = 1;
      b <= (n / 2) mod 2 = 1;
      c <= (n / 4) mod 2 = 1;
      d <= (n / 8) mod 2 = 1;
      e <= (n / 16) mod 2 = 1;
      f <= (n / 32) mod 2 = 1;
      g <= (n / 64) mod 2 = 1;
      h <= (n / 128) mod 2 = 1;
      wait for 1 ns;

      res := a xor (b xor (c xor (d xor (e xor (f xor (g xor h))))));
      check (0, n, res, x"69969669966969969669699669969669"
             & x"96696996699696696996966996696996");
      res := a = (b = (c = (d = (e = (f = (g = h))))));
      check (1, n, res, x"96696996699696696996966996696996"
             & x"69969669966969969669699669969669");
      res := a /= (b = (c xor (d = (e /= (f xor (g = h))))));
      check (2, n, res, x"96696996699696696996966996696996"
             & x"69969669966969969669699669969669");
      res := h xor (g = (f xor (e = (d xor (c = (b xor a))))));
      check (3, n, res, x"96696996699696696996966996696996"
             & x"69969669966969969669699669969669");
      res := a < (b xor (c > (d = (e <= (f /= (g >= h))))));
      check (4, n, res, x"28222822282222282822282228222228"
             & x"28222228282228222822282228222228");
      res := a = (b < (c xor (d < (e = (f > (g xor h))))));
      check (5, n, res, x"6aa6a6a6a6a66aa66aa6a6a66aa6a6a6"
             & x"6aa6a6a66aa6a6a66aa6a6a6a6a66aa6");
    end loop;
    report "bytereg ok";
    wait;
  end process;
end behav;
