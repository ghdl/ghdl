-- Author: Patrick Lehmann
--
-- VHDL-2019 mode views: simple/composite elements, multiple identifiers sharing one mode,
-- 'converse, aliases of mode views, and view-typed ports/parameters (record and array form).
package ModeViews is
	type InnerRecord is record
		x : bit;
		y : bit;
	end record;

	type OuterRecord is record
		a : bit;
		b : bit;
		c : InnerRecord;
	end record;

	view InnerView of InnerRecord is
		--! An output element.
		x : out;
		--! An input element.
		y : in;
	end view;

	view OuterView of OuterRecord is
		a, b : out;
		c    : view InnerView;
	end view;

	type InnerVector is array (natural range <>) of InnerRecord;

	type ArrayRecord is record
		v : InnerVector(1 downto 0);
		w : InnerVector(1 downto 0);
	end record;

	view ArrayView of ArrayRecord is
		v : view (InnerView);
		w : view (InnerView'converse);
	end view;

	alias OuterConverse is OuterView'converse;
	alias OuterAlias is OuterView;
end package ModeViews;

use work.ModeViews.all;

entity Consumer is
	port (
		p1 : view OuterView;
		p2 : view OuterView'converse
	);
end entity Consumer;

architecture rtl of Consumer is
	procedure proc(signal s : view OuterView) is
	begin
	end procedure;
begin
end architecture rtl;

use work.ModeViews.all;

entity Indications is
	port (
		p1     : view OuterView of OuterRecord;
		p2     : view (InnerView) of InnerVector(1 downto 0);
		p3, p4 : view InnerView
	);
end entity Indications;

architecture rtl of Indications is
	procedure proc(signal s : view InnerView of InnerRecord; signal t : view (InnerView'converse) of InnerVector) is
	begin
	end procedure;
begin
end architecture rtl;
