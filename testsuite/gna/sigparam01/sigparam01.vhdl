--  Signal parameters and aliases with a constrained record subtype.
entity sigparam01 is end;
architecture a of sigparam01 is
 type iarr is array (natural range <>) of integer;
 type iaa is array (natural range <>) of iarr;
 type urec is record a : integer; v : bit_vector; b : integer; i : iarr; c : integer; end record;
 type urarr is array (natural range <>) of urec;
 signal x : urec (v (1 to 3), i (0 to 1)) := (1, "101", 5, (6, 7), 8);
 signal y : iaa (0 to 1)(1 to 3) := ((1, 2, 3), (4, 5, 6));
 signal z : urarr (0 to 1)(v (1 to 3), i (0 to 1)) := (others => (1, "101", 5, (6, 7), 8));
 alias xa : urec (v (1 to 3), i (0 to 1)) is x;
 alias ya : iaa (1 to 2)(3 downto 1) is y;
 alias za : urarr (1 downto 0)(v (3 downto 1), i (1 to 2)) is z;
 procedure pr (signal f : inout urec (v (1 to 3), i (0 to 1));
               signal g : inout iaa (0 to 1)(1 to 3);
               signal h : inout urarr (0 to 1)(v (1 to 3), i (0 to 1))) is
 begin
  f.b <= f.c + 1; f.v (2) <= '1'; f.i (1) <= f.b; f.c <= f.i (0);
  g (1)(1) <= g (0)(3); g (0) <= g (1);
  h (1).c <= h (0).b; h (1).v <= "011"; h (0).i (1) <= h (1).c;
 end;
begin process
begin pr (x, y, z); wait for 1 ns;
  assert x = (1, "111", 9, (6, 5), 6) severity failure;
  assert y = ((4, 5, 6), (3, 5, 6)) severity failure;
  assert z (1) = (1, "011", 5, (6, 7), 5) severity failure;
  assert z (0) = (1, "101", 5, (6, 8), 8) severity failure;
  xa.b <= xa.c + 1; xa.c <= xa.i (1); xa.i <= (1, 2);
  ya (2)(2) <= ya (1)(1); ya (1) <= (9, 8, 7);
  za (1).c <= za (0).c; za (0).b <= za (1).v'length; za (1).i (2) <= 77;
  wait for 1 ns;
  assert x = (1, "111", 7, (1, 2), 5) severity failure;
  assert y = ((9, 8, 7), (3, 6, 6)) severity failure;
  assert z (0) = (1, "101", 5, (6, 77), 5) severity failure;
  assert z (1).b = 3 severity failure;
  report "done";
 wait; end process;
end;
