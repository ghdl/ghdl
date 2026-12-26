entity mwe is
end entity;

architecture rtl of mwe is
    signal a   : bit_vector(1 downto 0);
    signal b   : bit_vector(2 downto 0);
    signal ser : bit_vector(10 downto 0);
begin
    ser <= a & b;
end architecture;
