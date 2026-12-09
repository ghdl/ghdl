-- Minimal package: two protected types, one of them holds access types.
library ieee;
use ieee.std_logic_1164.all;

package repro_pkg1 is
    constant C_MAX_ID     : natural := 17;
    constant C_DATA_WIDTH : natural := 256;

    type t_action is protected
        procedure put (id : in natural; data : in std_logic_vector(C_DATA_WIDTH-1 downto 0));
    end protected t_action;

    type t_glob_cnt is protected
        procedure inc;
    end protected t_glob_cnt;
end package repro_pkg1;

package body repro_pkg1 is
    type t_action is protected body
        type t_queue;
        type t_queue_p is access t_queue;
        type t_queue is record
            data : std_logic_vector(C_DATA_WIDTH-1 downto 0);
            nxt  : t_queue_p;
        end record t_queue;
        type t_queue_array is array (0 to C_MAX_ID-1) of t_queue_p;
        variable v_top : t_queue_array;

        procedure put (id : in natural; data : in std_logic_vector(C_DATA_WIDTH-1 downto 0)) is
            variable v_tmp : t_queue_p;
        begin
            v_tmp := new t_queue;
            v_tmp.data := data;
            v_top(id) := v_tmp;
        end procedure put;
    end protected body t_action;

    type t_glob_cnt is protected body
        variable value : integer := 0;
        procedure inc is
        begin
            value := value + 1;
        end procedure inc;
    end protected body t_glob_cnt;
end package body repro_pkg1;
