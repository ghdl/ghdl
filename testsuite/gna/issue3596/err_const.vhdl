package gp is
  generic (c : integer);
end package gp;

package inst is new work.gp generic map (c => integer range 0 to 255);
