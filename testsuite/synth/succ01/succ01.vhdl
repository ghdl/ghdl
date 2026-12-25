entity succ01 is
  port (n : integer range 0 to 9; m : integer range -5 to 3; a : integer range 4 to 6;
        s, p, l, r, ms, mp, ks, kp : out integer);
end;
architecture behav of succ01 is
  subtype t is integer range 0 to 9;
  subtype d is integer range 3 downto -6;
begin
  s <= t'succ (n); p <= t'pred (n);
  l <= d'leftof (m); r <= d'rightof (m);
  ms <= integer'succ (n); mp <= integer'pred (m);
  ks <= natural'succ (a); kp <= integer'pred (a);
end;
