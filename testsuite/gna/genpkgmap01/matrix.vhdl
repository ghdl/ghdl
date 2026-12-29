--  Formal generic packages with an explicit generic map aspect.
package shape_pkg is
  generic (cols : positive := 3; name : string := "none");
  type row_t is array (0 to cols - 1) of natural;
  constant title : string := name;
  function total (r : row_t) return natural;
end shape_pkg;

package body shape_pkg is
  function total (r : row_t) return natural
  is
    variable res : natural := 0;
  begin
    for i in r'range loop
      res := res + r (i);
    end loop;
    return res;
  end total;
end shape_pkg;

package shape4 is new work.shape_pkg generic map (cols => 4, name => "four");

entity leaf is
  generic (n : positive;
           package shape is new work.shape_pkg
             generic map (cols => n, name => "four"));
  port (sum : out natural);
end leaf;

architecture behav of leaf is
  constant row : shape.row_t := (others => 2);
begin
  sum <= shape.total (row);
  assert shape.title = "four" report "bad title" severity failure;
end behav;

--  The actual is itself a formal package.
entity middle is
  generic (width : positive;
           package sh is new work.shape_pkg generic map (<>));
  port (sum : out natural);
end middle;

architecture behav of middle is
begin
  inst : entity work.leaf
    generic map (n => width, shape => sh)
    port map (sum);
end behav;

entity matrix is
  generic (size : positive := 4);
end matrix;

architecture behav of matrix is
  signal s1, s2 : natural;
begin
  direct : entity work.leaf
    generic map (n => size, shape => work.shape4)
    port map (s1);

  indirect : entity work.middle
    generic map (width => size, sh => work.shape4)
    port map (s2);

  process
  begin
    wait for 1 ns;
    assert s1 = 8 and s2 = 8 severity failure;
    report "done";
    wait;
  end process;
end behav;
