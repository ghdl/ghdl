library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity mre is
  port (
    clk : in  std_logic;
    rst : in std_logic
    );
end mre;

architecture rtl of mre is
  signal test: std_logic_vector(7 downto 0);
  signal mux: std_logic_vector(3 downto 0);
begin

  p_mux : process (clk) is
    constant C1 : std_logic_vector := x"0";
    constant C2 : std_logic_vector := x"1";
    constant C3 : std_logic_vector := x"2";
  begin
    if rising_edge(clk) then
      if rst = '1' then
        test <= (others => '0');
      else
        case mux is
          when C1 =>
            test <= (others => '0');
          when C2 | C3 =>
            test <= (others => '1');
          when others => null;
        end case;
      end if;
    end if;
  end process p_mux;

end architecture;
