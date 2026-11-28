library ieee;
use ieee.std_logic_1164.all;

entity attr_quote is
  port (clk, d : in std_logic; q : out std_logic);
end entity;

architecture behav of attr_quote is
  signal meta : std_logic;
  attribute altera_attribute : string;
  attribute altera_attribute of meta : signal is
    "-name SYNCHRONIZER_IDENTIFICATION ""FORCED IF ASYNCHRONOUS""";
begin
  process (clk) begin
    if rising_edge(clk) then
      meta <= d;
      q <= meta;
    end if;
  end process;
end architecture;
