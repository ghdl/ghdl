--  An indexed name whose index isn't static is an expression that isn't
--  globally static, so it can be associated with a port of mode in
--  (LRM08 6.5.6.3).
library ieee;
use ieee.std_logic_1164.all;

entity inertname01_sub is
  port (a : in std_logic;
        b : in std_logic_vector (1 downto 0);
        c : in natural range 0 to 15;
        oa : out std_logic;
        ob : out std_logic_vector (1 downto 0);
        oc : out natural range 0 to 15);
end inertname01_sub;

architecture behav of inertname01_sub is
begin
  oa <= a;
  ob <= b;
  oc <= c;
end behav;

library ieee;
use ieee.std_logic_1164.all;

entity inertname01 is
  port (v : in std_logic_vector (3 downto 0);
        w : in std_logic_vector (7 downto 0);
        i : in natural range 0 to 3;
        a1, a2 : out std_logic;
        b1, b2 : out std_logic_vector (1 downto 0);
        c1 : out natural range 0 to 15);
end inertname01;

architecture behav of inertname01 is
  type vec_arr is array (0 to 3) of std_logic_vector (1 downto 0);
  signal m : vec_arr;
  type rec is record
    x : natural range 0 to 15;
  end record;
  type rec_arr is array (0 to 3) of rec;
  signal r : rec_arr;
begin
  g : for k in 0 to 3 generate
    m (k) <= w (2 * k + 1 downto 2 * k);
    r (k).x <= 3 * k + 1;
  end generate;

  --  Element, vector and field of a record.
  dut1 : entity work.inertname01_sub
    port map (a => v (i), b => m (i), c => r (i).x,
              oa => a1, ob => b1, oc => c1);

  --  Individual association.
  dut2 : entity work.inertname01_sub
    port map (a => m (i)(0), b (0) => v (i), b (1) => '1', c => 0,
              oa => a2, ob => b2, oc => open);
end behav;
