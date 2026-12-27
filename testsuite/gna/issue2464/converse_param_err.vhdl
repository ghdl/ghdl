--  Error: the mode view of parameter B differs between the declaration and the body.
package converse_param_err is
  type bus_t is record
    req  : bit;
    data : bit_vector;
  end record;

  view master of bus_t is
    req  : out;
    data : in;
  end view;

  procedure send (
    signal a : view master'converse of bus_t(data(3 downto 0));
    signal b : view master'converse
  );
end package;

package body converse_param_err is
  procedure send (
    signal a : view master'converse of bus_t(data(3 downto 0));
    signal b : view master'converse'converse
  ) is
  begin
    a.data <= "1010";
    b.req  <= '1';
  end procedure;
end package body;
