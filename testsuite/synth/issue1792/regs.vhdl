library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity regs is
  port (
    clk : in std_logic;
    sel : in std_logic;
    inp : in std_logic_vector (31 downto 0);
    o1 : out std_logic_vector (15 downto 0);
    o2 : out std_logic_vector (3 downto 0));
end entity;

architecture rtl of regs is
  type range_t is record
    msb : natural range 0 to 31;
    lsb : natural range 0 to 31;
  end record;

  type range_arr_t is array (0 to 1) of range_t;

  constant ranges : range_arr_t := (0 => (23, 16), 1 => (11, 4));
begin
  process (clk)
    variable r : range_t;
    variable msb, lsb : natural;
  begin
    if rising_edge(clk) then
      for i in ranges'range loop
        r := ranges (i);
        msb := r.msb;
        lsb := r.lsb;
        o1 (i * 8 + 7 downto i * 8) <= inp (msb downto lsb);
      end loop;

      --  Partial assignment.
      r := (31, 28);
      msb := r.msb;
      lsb := r.lsb;
      r.msb := 3;
      if sel = '1' then
        r.lsb := 1;
      end if;
      o2 <= inp (msb downto lsb);
      o2 (0) <= inp (r.lsb);
      o2 (1) <= inp (r.msb);
    end if;
  end process;
end architecture;
