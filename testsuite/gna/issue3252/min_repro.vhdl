library ieee;
use ieee.std_logic_1164.all;

entity min_repro is
    port (
        sel : in  std_logic_vector(1 downto 0);
        y   : out std_logic
    );
end entity;

architecture rtl of min_repro is
    -- Deferred-size constants initialized by string literals. (Legal in VHDL-1993 for constants.)
    -- Per LRM these should be locally static, but GHDL rejects them as case choices.
    constant C_A : std_logic_vector := "00";
    constant C_B : std_logic_vector := "01";
    constant C_C : std_logic_vector := "10";
begin
    process (sel)
    begin
        case sel is
            when C_A    => y <= '0';
            when C_B    => y <= '1';
            when C_C    => y <= '0';
            when others => y <= '0';
        end case;
    end process;
end architecture;
