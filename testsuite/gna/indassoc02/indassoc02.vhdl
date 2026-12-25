--  Parameters associated individually, whose subtype has dynamic bounds.
library ieee;
use ieee.std_logic_1164.all;

entity indassoc02 is
  generic (n : natural := 4);
end;

architecture behav of indassoc02 is
  type urec is record
    a : std_logic_vector;
    c : std_logic;
  end record;
  subtype rec is urec (a (n - 1 downto 0));

  procedure p_out (variable o : out rec) is
  begin
    o.a := "1100";
    o.c := '1';
  end p_out;

  procedure p_inout (variable o : inout rec) is
  begin
    o.a := not o.a;
    wait for 1 ns;
    o.c := not o.c;
  end p_inout;

  procedure p_sig (signal i : in rec; signal o : out rec) is
  begin
    o.a <= not i.a;
    wait for 1 ns;
    o.c <= not i.c;
  end p_sig;

  signal sa, ra : std_logic_vector (n - 1 downto 0) := "0101";
  signal sc, rc : std_logic := '0';
begin
  process
    variable a : std_logic_vector (3 downto 0);
    variable c : std_logic;
  begin
    p_out (o.a => a, o.c => c);
    assert a = "1100" and c = '1' severity failure;

    p_inout (o.a => a, o.c => c);
    assert now = 1 ns severity failure;
    assert a = "0011" and c = '0' severity failure;

    p_sig (i.a => sa, i.c => sc, o.a => ra, o.c => rc);
    wait for 1 ns;
    assert ra = "1010" and rc = '1' severity failure;
    wait;
  end process;
end;
