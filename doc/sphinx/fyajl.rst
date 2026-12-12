.. _fyajl:

The fYAJL parser
================

Petaca includes the pure Fortran fYAJL v2.0 parser in the
``fyajl_parser_type`` module. The parser delivers JSON events to application
callbacks. Petaca uses those callbacks to build JSON values and parameter lists.

The ``fyajl_parse_example`` program prints the events for a JSON file. Set
``BUILD_EXAMPLES=ON`` when configuring Petaca to build it.

See the `fYAJL user guide <https://fyajl.readthedocs.io/en/stable/user_guide.html>`_
for the parser API and the
`v2.0 release notes <https://github.com/nncarlson/fyajl/releases/tag/v2.0>`_
for migration from the previous parser interface.
