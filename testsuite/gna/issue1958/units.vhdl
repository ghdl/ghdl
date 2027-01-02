`if VHDL_VERSION >= "2008" then
library ieee;
`else
library unknown;
`end if
use ieee.std_logic_1164.all;
entity ent is
  port (a : std_logic := '0');
end ent;

`if VHDL_VERSION < "2008" then
this is skipped
`elsif TOOL_NAME = "GHDL" then
architecture behav of ent is
begin
  `if TOOL_NAME = "other" then
  so is this
  `end if
  assert false report "ent" severity note;
end behav;
`else
architecture behav of ent is
begin
  assert false report "wrong" severity failure;
end behav;
`end if

entity top is
end top;

architecture behav of top is
begin
  inst : entity work.ent;
  assert false report "top" severity note;
end behav;
