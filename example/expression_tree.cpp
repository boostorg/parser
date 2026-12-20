// Distributed under the Boost Software License, Version 1.0. (See
// accompanying file LICENSE_1_0.txt or copy at
// http://www.boost.org/LICENSE_1_0.txt)
//[ expression_tree_example
#include <boost/parser/parser.hpp>

#include <iostream>
#include <optional>
#include <string>
#include <variant>
#include <vector>


struct term;
using expression = std::vector<term>;

struct operand
{
    std::optional<char> sign;
    std::variant<unsigned, expression> value;
};

struct factor
{
    char op;
    operand value;
};

struct term
{
    char op;
    operand first;
    std::vector<factor> rest;
};

namespace bp = boost::parser;

bp::rule<struct expr_tag, expression> const expr = "expression";
bp::rule<struct operand_tag, operand> const operand_p = "operand";
bp::rule<struct factor_tag, factor> const next_factor = "next factor";
bp::rule<struct first_tag, term> const first_term = "first term";
bp::rule<struct next_tag, term> const next_term = "next term";

auto const add_op = bp::char_("+-");
auto const operand_p_def = -add_op >> (bp::uint_ | ('(' >> expr >> ')'));
auto const next_factor_def = bp::char_("*/") >> operand_p;
auto const product = operand_p >> *next_factor;

// Supply the first term's operator without consuming any input.
auto const first_term_def = bp::attr('+') >> product;
auto const next_term_def = add_op >> product;
auto const expr_def = first_term >> *next_term;

BOOST_PARSER_DEFINE_RULES(expr, operand_p, next_factor, first_term, next_term)

// Show how the operators group by folding each sequence from the left.
std::string show(expression const & e);

std::string show(operand const & x)
{
    auto n = std::get_if<unsigned>(&x.value);
    auto s = n ? std::to_string(*n) : show(std::get<expression>(x.value));
    if (x.sign)
        s = "(" + std::string(1, *x.sign) + s + ")";
    return s;
}

std::string show(expression const & e)
{
    std::string sum;
    for (auto const & t : e) {
        auto part = show(t.first);
        for (auto const & f : t.rest)
            part = "(" + part + f.op + show(f.value) + ")";
        sum = sum.empty() ? part : "(" + sum + t.op + part + ")";
    }
    return sum;
}

int main()
{
    auto tree = bp::parse("2 + 3 * 4 - (5 + 1) / -2", expr, bp::ws);
    if (!tree)
        return 1;
    auto text = show(*tree);
    std::cout << text << '\n';
    return text != "((2+(3*4))-((5+1)/(-2)))";
}
//]
