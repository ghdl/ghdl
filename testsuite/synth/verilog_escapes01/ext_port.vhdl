library ieee;
use ieee.std_logic_1164.all;

entity ext_port is
  port (clk : in std_logic; q : out std_logic);
end entity;

architecture behav of ext_port is
  component bb is
    port (clk : in std_logic; \report\ : out std_logic);
  end component;
begin
  u : bb port map (clk => clk, \report\ => q);
end architecture;
