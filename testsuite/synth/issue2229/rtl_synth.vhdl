library ieee;
use ieee.std_logic_1164.all;

entity rtl_synth is
  port (is_sim : out std_logic);
end;

architecture behav of rtl_synth is
begin
  is_sim <= '0'
  -- RTL_SYNTHESIS OFF
       or '1'
  -- RTL_SYNTHESIS ON
       ;
end;
