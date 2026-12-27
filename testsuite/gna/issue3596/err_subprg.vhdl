package gp is
  generic (function f (x : integer) return integer);
end package gp;

package inst is new work.gp generic map (f => integer range 0 to 255);
