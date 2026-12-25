--  Evaluation of the equality of static composites.
package compops01_pkg is
  type en is (a0, a1, a2);
  type arr2 is array (natural range <>, natural range <>) of en;
  type arrc is array (natural range <>, natural range <>) of character;
  type arrv is array (natural range <>) of bit_vector (3 downto 0);
  type rec is record
    i : integer;
    e : en;
    v : bit_vector (1 downto 0);
  end record;
  type arrr is array (natural range <>) of rec;

  constant c : integer := 5;
end;

use work.compops01_pkg.all;

entity compops01 is
end;

architecture behav of compops01 is
  subtype arr2c is arr2 (0 to 1, 0 to 2);
  subtype arrcc is arrc (0 to 1, 1 to 3);
  subtype arrvc is arrv (1 to 2);
  subtype arrrc is arrr (0 to 1);

  constant r1 : rec := (c, a1, "10");
  constant r2 : rec := (5, a1, ('1', '0'));
  constant r3 : rec := (e => a1, i => c + 1, v => "10");
  constant v1 : arrvc := ("0001", "0010");
  constant v2 : arrvc := (2 => "0010", others => "0001");
  constant v3 : arrvc := ("0001", "0011");
  constant m1 : arr2c := ((a0, a1, a2), (a1, a1, a1));
  constant m2 : arr2c := (1 => (others => a1), 0 => (a0, a1, a2));
  constant m3 : arr2c := ((a0, a1, a2), (a1, a2, a1));
  constant s1 : arrcc := ("abc", "def");
  constant s2 : arrcc := (('a', 'b', 'c'), "def");
  constant s3 : arrcc := ("abc", "dfe");
  constant k1 : arrrc := (r1, (1, a2, "11"));
  constant k2 : arrrc := (r2, (1, a2, "11"));
  constant k3 : arrrc := (r2, (1, a2, "01"));

  --  Must be evaluated.
  type t is range 0 to 9 * boolean'pos (m1 = m2 and s1 = s2 and v1 = v2);
begin
  process
  begin
    assert r1 = r2 and not (r1 /= r2) and r1 /= r3 severity failure;
    assert v1 = v2 and not (v1 /= v2) and v1 /= v3 severity failure;
    assert m1 = m2 and not (m1 /= m2) and m1 /= m3 severity failure;
    assert s1 = s2 and not (s1 /= s2) and s1 /= s3 severity failure;
    assert k1 = k2 and not (k1 /= k2) and k1 /= k3 severity failure;
    assert v1 /= arrv'(1 => "0001") severity failure;
    assert t'high = 9 severity failure;
    report "done";
    wait;
  end process;
end;
