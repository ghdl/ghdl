--  Shift operators of numeric_std with a count that can be negative.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity shift02 is
  port (v : in std_logic_vector (3 downto 0);
        n : in integer range -6 to 6;
        un_sll, un_srl, un_sla, un_sra : out unsigned (3 downto 0);
        sg_sll, sg_srl, sg_sla, sg_sra : out signed (3 downto 0));
end shift02;

architecture behav of shift02 is
begin
  un_sll <= unsigned (v) sll n;
  un_srl <= unsigned (v) srl n;
  un_sla <= unsigned (v) sla n;
  un_sra <= unsigned (v) sra n;
  sg_sll <= signed (v) sll n;
  sg_srl <= signed (v) srl n;
  sg_sla <= signed (v) sla n;
  sg_sra <= signed (v) sra n;
end behav;
