--  Conformance of a subprogram declaration and its body, whose parameters have a converse mode view.
package converse_param is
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
    signal b : view master'converse'converse
  );
end package;

package body converse_param is
  procedure send (
    signal a : view master'converse of bus_t(data(3 downto 0));
    signal b : view master'converse'converse
  ) is
  begin
    a.data <= "1010";
    b.req  <= '1';
  end procedure;
end package body;
