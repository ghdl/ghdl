--  Two instances of this package can be distinguished.
package count_pkg is
  generic (step : positive);
  signal count : natural;
end count_pkg;

package count2 is new work.count_pkg generic map (step => 2);

entity counter is
  generic (package c is new work.count_pkg generic map (step => 2));
end counter;

architecture behav of counter is
begin
end behav;

entity state is
end state;

architecture behav of state is
begin
  inst : entity work.counter generic map (c => work.count2);
end behav;
