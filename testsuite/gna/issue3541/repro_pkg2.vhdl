library ieee;
use ieee.std_logic_1164.all;

package repro_pkg2 is
    -- protected type with a method that has a CONSTRAINED vector parameter
    type t_resp is protected
        procedure override_qp (qp : std_logic_vector(23 downto 0));
    end protected t_resp;

    -- function with CONSTRAINED vector parameters, defined in the package body
    function crc_update_8 (data : std_logic_vector(7 downto 0);
                           crc  : std_logic_vector(31 downto 0)) return std_logic_vector;
    function icrc return std_logic_vector;
end package repro_pkg2;

package body repro_pkg2 is
    function crc_update_8 (data : std_logic_vector(7 downto 0);
                           crc  : std_logic_vector(31 downto 0)) return std_logic_vector is
    begin
        return crc;
    end function crc_update_8;

    -- calls crc_update_8
    function icrc return std_logic_vector is
        variable crc : std_logic_vector(31 downto 0) := (others => '1');
    begin
        crc := crc_update_8(x"FF", crc);
        return crc;
    end function icrc;

    type t_resp is protected body
        variable qp_num : std_logic_vector(23 downto 0) := (others => '0');

        procedure override_qp (qp : std_logic_vector(23 downto 0)) is
        begin
            qp_num := qp;
        end procedure override_qp;
    end protected body t_resp;
end package body repro_pkg2;
