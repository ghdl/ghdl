-- The testbench does nothing except referencing the package.
use work.repro_pkg.all;

entity repro_tb is
end entity repro_tb;

architecture sim of repro_tb is
begin
    process
    begin
        report "hello";
        wait;
    end process;
end architecture sim;
