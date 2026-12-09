-- The testbench does nothing except referencing the package.
use work.repro_pkg1.all;

entity repro_tb1 is
end entity repro_tb1;

architecture sim of repro_tb1 is
begin
    process
    begin
        report "hello";
        wait;
    end process;
end architecture sim;
