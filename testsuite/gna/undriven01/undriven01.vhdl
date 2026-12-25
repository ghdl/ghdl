--  A port without driver is a source of its actual.
library ieee;
use ieee.std_logic_1164.all;

package undriven01_pkg is
  type rec is record
    a : std_logic;
    v : std_logic_vector (0 to 1);
  end record;
end;

library ieee;
use ieee.std_logic_1164.all;
use work.undriven01_pkg.all;

entity undriven01_leaf is
  generic (n : natural);
  port (o : out std_logic_vector (0 to 3);
        q : out std_logic;
        d : out std_logic := '0';
        z : out std_logic := 'Z';
        io : inout std_logic;
        r : out rec;
        p : out std_logic);
end;

architecture behav of undriven01_leaf is
begin
  o (n) <= '1';
  r.v (n) <= '0';
  process begin
    p <= '1';
    wait;
  end process;
end;

library ieee;
use ieee.std_logic_1164.all;
use work.undriven01_pkg.all;

entity undriven01_mid is
  generic (n : natural);
  port (o : out std_logic_vector (0 to 3);
        q : out std_logic;
        d : out std_logic := '0';
        z : out std_logic := 'Z';
        io : inout std_logic;
        r : out rec;
        p : out std_logic);
end;

architecture behav of undriven01_mid is
  component undriven01_leaf is
    generic (n : natural);
    port (o : out std_logic_vector (0 to 3);
          q : out std_logic;
          d : out std_logic := '0';
          z : out std_logic := 'Z';
          io : inout std_logic;
          r : out rec;
          p : out std_logic);
  end component;
begin
  u : undriven01_leaf
    generic map (n) port map (o, q, d, z, io, r, p);
end;

library ieee;
use ieee.std_logic_1164.all;
use work.undriven01_pkg.all;

entity undriven01 is
end;

architecture behav of undriven01 is
  type slv4_array is array (natural range <>) of std_logic_vector (0 to 3);
  type rec_array is array (natural range <>) of rec;
  signal o : slv4_array (0 to 1);
  signal q, d, z, io, p : std_logic_vector (0 to 1);
  signal r : rec_array (0 to 1);
begin
  g : for i in 0 to 1 generate
    direct : entity work.undriven01_leaf
      generic map (i)
      port map (o (0), q (0), d (0), z (0), io (0), r (0), p (0));
    nested : entity work.undriven01_mid
      generic map (i)
      port map (o (1), q (1), d (1), z (1), io (1), r (1), p (1));
  end generate;

  q <= "11";
  d <= "11";
  z <= "11";
  io <= "11";
  p <= "11";

  process
  begin
    wait for 1 ns;
    for i in 0 to 1 loop
      assert o (i) = "UUUU" severity failure;
      assert q (i) = 'U' severity failure;
      assert d (i) = 'X' severity failure;
      assert z (i) = '1' severity failure;
      assert io (i) = 'U' severity failure;
      assert r (i).a = 'U' and r (i).v = "UU" severity failure;
      assert p (i) = '1' severity failure;
    end loop;
    wait;
  end process;
end;
