library ieee;
use ieee.std_logic_1164.all;

package pkg is
  type rec is record
    a : integer;
    v : std_logic_vector (3 downto 0);
  end record;
  type num is record
    n : integer;
  end record;

  function eval (id : integer) return integer;
  function mask (k, len : natural) return std_logic_vector;
  function mk (a : integer) return rec;
  function fail (k : natural) return integer;
  function since (t : time := now) return time;
  function sum (v : std_logic_vector (1 downto 0)) return natural;
  function "+" (l, r : num) return num;
end pkg;

package body pkg is
  function eval (id : integer) return integer is
  begin
    report "eval " & integer'image (id);
    return id * 10;
  end eval;

  function mask (k, len : natural) return std_logic_vector is
    variable res : std_logic_vector (len - 1 downto 0) := (others => '0');
  begin
    res (k) := '1';
    return res;
  end mask;

  function mk (a : integer) return rec is
  begin
    return (a, mask (a, 4));
  end mk;

  function fail (k : natural) return integer is
  begin
    assert false report "must not be called" severity failure;
    return k;
  end fail;

  function since (t : time := now) return time is
  begin
    return t;
  end since;

  function sum (v : std_logic_vector (1 downto 0)) return natural is
    variable res : natural := 0;
  begin
    for i in v'range loop
      if v (i) = '1' then
        res := res + 1;
      end if;
    end loop;
    return res;
  end sum;

  function "+" (l, r : num) return num is
  begin
    report "add " & integer'image (l.n);
    return (n => l.n + r.n);
  end "+";
end pkg;
