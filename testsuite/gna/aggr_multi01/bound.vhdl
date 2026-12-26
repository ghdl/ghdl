entity bound is
end bound;

architecture behav of bound is
  type mat is array (natural range <>, natural range <>) of bit;

  --  Error: not the same upper bound.
  constant c : mat := (1 => (1 => '0', 2 => '1'),
                       2 => (1 => '0', 2 => '1', 3 => '0'));
begin
end behav;
