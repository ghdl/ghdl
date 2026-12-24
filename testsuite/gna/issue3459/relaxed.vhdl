--  With relaxed rules, a function declared pure may read a signal or return
--  an access.
package relaxed_pkg is
  signal s : integer := 0;
  function get (k : integer) return integer;

  function mask (len : natural) return bit_vector;

  type int_ptr is access integer;
  function alloc (v : integer) return int_ptr;
end relaxed_pkg;

package body relaxed_pkg is
  function get (k : integer) return integer is
  begin
    return s + k;
  end get;

  function mask (len : natural) return bit_vector is
    constant res : bit_vector (1 to len) := (others => '1');
  begin
    return res;
  end mask;

  function alloc (v : integer) return int_ptr is
  begin
    return new integer'(v);
  end alloc;
end relaxed_pkg;

use work.relaxed_pkg.all;

entity relaxed is
end relaxed;

architecture behav of relaxed is
begin
  process
    variable p, q : int_ptr;
  begin
    for i in 0 to 3 loop
      s <= i;
      wait for 1 ns;
      assert get (1) = i + 1 severity failure;
      assert work.relaxed_pkg.mask (3)'length = 3 severity failure;

      --  A new object for each call.
      p := q;
      q := alloc (5);
      assert p /= q severity failure;
      assert q.all = 5 severity failure;
      q.all := 6;
    end loop;
    wait;
  end process;
end behav;
