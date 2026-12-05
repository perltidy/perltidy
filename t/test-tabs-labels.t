# Test that -t (--tabs) indents with tabs although --outdent-labels is on by
# default: -t turns it off, since a label cannot be outdented by part of a
# tab.  Before, -t was ignored unless -nola was also given.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
for my $x (@a) {
LOOP: while (1) {
last LOOP;
}
}
EOS

my $expect_tabs =
    "for my \$x (\@a) {\n"
  . "\tLOOP: while (1) {\n"
  . "\t\tlast LOOP;\n" . "\t}\n" . "}\n";

my $expect_spaces = <<'EOS';
for my $x (@a) {
  LOOP: while (1) {
        last LOOP;
    }
}
EOS

plan tests => 5;

sub tidy {
    my ($params) = @_;
    my $output;
    my $stderr_string;
    Perl::Tidy::perltidy(
        argv        => "-npro $params",
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
    );
    return ( $output, $stderr_string );
} ## end sub tidy

my ( $output, $stderr_string ) = tidy('-t');
is( $output, $expect_tabs, '-t indents with tabs' );
ok( !$stderr_string, '-t gives no warning' );

( $output, $stderr_string ) = tidy('-t -nola');
is( $output, $expect_tabs, '-t -nola indents with tabs' );

# -t is still ignored, with a warning, with an incompatible option which is
# not a default
( $output, $stderr_string ) = tidy('-t -lp');
is( $output, $expect_spaces, '-t -lp indents with spaces' );
like(
    $stderr_string,
    qr/cannot be used with '--line-up-parentheses'/,
    '-t -lp gives a warning'
);
