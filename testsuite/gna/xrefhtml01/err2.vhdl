--  Nested instance of an unknown package.
package err2_gen is
  generic (g : integer);
  package inst is new work.unknown generic map (g);
end;

entity err2 is
end;

architecture behav of err2 is
  package pkg is new work.err2_gen generic map (4);
begin
end behav;
