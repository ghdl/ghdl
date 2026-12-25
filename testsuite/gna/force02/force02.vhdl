--  Force and release without a force mode, on ports designated by an
--  external name.
library ieee;
use ieee.std_logic_1164.all;

entity force02_dut is
  port (clk : in std_logic;
        a : out std_logic;
        b : out std_logic := '0';
        c : inout std_logic;
        d : buffer std_logic;
        v : out std_logic_vector (3 downto 0);
        n : out natural);
end;

architecture behav of force02_dut is
  signal s : std_logic := '0';
begin
  process (clk)
  begin
    if rising_edge (clk) then
      a <= '0';
      b <= '0';
      c <= '0';
      d <= '0';
      v <= "0000";
      n <= 1;
      --  Read the ports.
      assert a /= '1' and b /= '1' and c /= '1' and d /= '1'
        and v /= "1111" and n /= 7
        severity failure;
    end if;
  end process;
end;

library ieee;
use ieee.std_logic_1164.all;

entity force02 is
end;

architecture behav of force02 is
  signal clk : std_logic := '0';
  signal r : std_logic_vector (1 to 4);
  signal v : std_logic_vector (3 downto 0);
  signal n : natural;
begin
  dut : entity work.force02_dut
    port map (clk, r (1), r (2), r (3), r (4), v, n);

  process
    alias a is << signal dut.a : std_logic >>;
    alias b is << signal dut.b : std_logic >>;
    alias s is << signal dut.s : std_logic >>;
  begin
    clk <= '1';
    wait for 1 ns;
    assert r = "0000" and v = "0000" and n = 1 severity failure;

    a <= force not a;
    b <= force not b;
    << signal dut.c : std_logic >> <= force '1';
    << signal dut.d : std_logic >> <= force '1';
    << signal dut.v : std_logic_vector (3 downto 0) >> <= force "1010";
    << signal dut.n : natural >> <= force 7;
    s <= force '1';
    wait for 1 ns;
    assert a = '1' and b = '1' and s = '1' severity failure;
    assert r = "1111" and v = "1010" and n = 7 severity failure;

    a <= release;
    b <= release;
    << signal dut.c : std_logic >> <= release;
    << signal dut.d : std_logic >> <= release;
    << signal dut.v : std_logic_vector (3 downto 0) >> <= release;
    << signal dut.n : natural >> <= release;
    s <= release;
    wait for 1 ns;
    assert a = '0' and b = '0' severity failure;
    assert r = "0000" and v = "0000" and n = 1 severity failure;

    --  With an explicit mode: IN has no effect outside of the port.
    a <= force in '1';
    b <= force out '1';
    wait for 1 ns;
    assert a = '1' and b = '1' severity failure;
    assert r = "0100" severity failure;
    a <= release in;
    b <= release out;
    wait for 1 ns;
    assert a = '0' and b = '0' and r = "0000" severity failure;
    report "done";
    wait;
  end process;
end;
