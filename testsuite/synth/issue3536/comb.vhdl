library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity P_PC_OFFSET_MIN is
    port (
        CLK           : in  std_logic;
        IPIPE_FLUSH   : in  std_logic;
        PC_INC_I      : in  std_logic;
        PC_ADR_OFFSET : out std_logic_vector(7 downto 0)
    );
end entity;

architecture BEHAVIOR of P_PC_OFFSET_MIN is
begin

    P_PC_OFFSET: process(CLK, IPIPE_FLUSH, PC_INC_I)
        variable ADR_OFFSET : unsigned(6 downto 0);
    begin
        if CLK = '1' and CLK'event then
            if IPIPE_FLUSH = '1' then
                ADR_OFFSET := "0000000";
            elsif PC_INC_I = '1' then
                ADR_OFFSET := ADR_OFFSET + 1;
            end if;
        end if;

        PC_ADR_OFFSET <= std_logic_vector(ADR_OFFSET) & '0';
    end process P_PC_OFFSET;

end architecture;
