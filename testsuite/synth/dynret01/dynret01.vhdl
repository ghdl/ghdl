--  Constants assigned after a return, exit or next statement which depends
--  on a signal are still used as range bounds.
library ieee;
use ieee.std_logic_1164.all;

entity dynret01 is
  port (v : std_logic_vector (7 downto 0);
        c, d : std_logic;
        o1, o2, o3, o4 : out std_logic_vector (7 downto 0));
end dynret01;

architecture behav of dynret01 is
  --  Invert the W lowest bits.
  function inv (v : std_logic_vector; w : natural) return std_logic_vector
  is
    variable low : std_logic_vector (w - 1 downto 0) := v (w - 1 downto 0);
    variable res : std_logic_vector (7 downto 0) := v;
  begin
    res (w - 1 downto 0) := not low;
    return res;
  end inv;

  function after_return (v : std_logic_vector; c, d : std_logic)
                        return std_logic_vector
  is
    variable w : natural;
    variable res : std_logic_vector (7 downto 0) := v;
  begin
    if c = '1' then
      return v;
    end if;
    w := 3;
    if d = '1' then
      return inv (v, w);
    end if;
    w := w + 2;
    for i in 0 to w - 1 loop
      res (i) := not res (i);
    end loop;
    return res;
  end after_return;

  function after_exit (v : std_logic_vector; c, d : std_logic)
                      return std_logic_vector
  is
    variable w : natural;
    variable res : std_logic_vector (7 downto 0) := v;
  begin
    for i in 1 to 4 loop
      exit when c = '1' and i = 3;
      w := i;
      res := inv (res, w);
      next when d = '1';
      w := i + 4;
      res := inv (res, w);
    end loop;
    return res;
  end after_exit;

  function in_loop (v : std_logic_vector; c, d : std_logic)
                   return std_logic_vector
  is
    variable w : natural;
    variable res : std_logic_vector (7 downto 0) := v;
  begin
    for i in 1 to 6 loop
      if c = '1' and v (i) = '1' then
        return res;
      end if;
      w := i + 1;
      res := inv (res, w);
    end loop;
    return inv (res, 7);
  end in_loop;

  procedure get_width (c : std_logic; w : out natural;
                       x : out std_logic) is
  begin
    x := c;
    w := 5;
  end get_width;
begin
  o1 <= after_return (v, c, d);
  o2 <= after_exit (v, c, d);
  o3 <= in_loop (v, c, d);

  process (v, c, d)
    variable w : natural;
    variable x : std_logic;
  begin
    get_width (c, w, x);
    if x = '1' then
      o4 <= inv (v, w);
    else
      o4 <= v;
    end if;
  end process;
end behav;
