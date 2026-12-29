--  Generic packages without a body, instantiated inside generic packages.
package shape is
  generic (last : positive := 10);
  subtype index is natural range 0 to last;
end package;

package frame is
  generic (size : positive := 3);
  package inner is new work.shape generic map (last => size);
end package;

package outer is
  generic (size : positive := 3);
  package mid is new work.frame generic map (size => size);
end package;

package top_frame is new work.frame generic map (size => 4);

entity nobody01 is
end;

architecture behav of nobody01 is
  package deep is new work.outer generic map (size => 5);
begin
  assert work.top_frame.inner.index'high = 4 severity failure;
  assert deep.mid.inner.index'high = 5 severity failure;
end;
