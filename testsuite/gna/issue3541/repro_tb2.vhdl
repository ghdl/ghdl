-- Testbench does nothing except referencing the package.
use work.repro_pkg2.all;

entity repro2_dummy is
end entity repro2_dummy;

architecture sim of repro2_dummy is
begin
    process begin wait; end process;
end architecture sim;

use work.repro_pkg.all;

entity repro_tb2 is
end entity repro_tb2;

architecture sim of repro_tb2 is
begin
    u : entity work.repro2_dummy;
end architecture sim;
