library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity cmp_boundary is
    generic (WORD_COUNT : integer := 4096);
    port (
        address : in std_logic_vector(11 downto 0);
        hit     : out std_logic
    );
end entity;

architecture rtl of cmp_boundary is
begin
    hit <= '1' when unsigned(address) >= WORD_COUNT else '0';
end architecture;
