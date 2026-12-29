library ieee;
use ieee.std_logic_1164.all;

entity undrivencase01 is
  port (s : std_logic_vector (1 downto 0);
        a, b : std_logic_vector (3 downto 0);
        o : out std_logic_vector (3 downto 0));
end undrivencase01;

architecture behav of undrivencase01 is
  --  Never assigned: they keep their initial value.
  signal spare0, spare1 : std_logic_vector (3 downto 0) := "0110";
begin
  process (all)
  begin
    case s is
      when "00"   => o <= a;
      when "01"   => o <= b;
      when "10"   => o <= spare0;
      when others => o <= spare1;
    end case;
  end process;
end behav;
