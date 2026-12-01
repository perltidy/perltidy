# Test that the '~' added or removed by --heredoc-convert-to is counted in
# line lengths: the output must not exceed the maximum line length, nor
# break a line which fits, and a second run must not change it.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    [
        '-hct=indented -l=41',
        "my \$long_variable_name = lc(<<EOT) . \"x\";\nHello\nEOT\n",
        "my \$long_variable_name =\n  lc(<<~EOT) . \"x\";\nHello\nEOT\n",
    ],
    [
        '-hct=standard -l=41',
        "my \$long_variable_name = lc(<<~EOT) . \"x\";\nHello\nEOT\n",
        "my \$long_variable_name = lc(<<EOT) . \"x\";\nHello\nEOT\n",
    ],
);

plan tests => 2 * @cases;

sub run_perltidy {
    my ( $source, $argv ) = @_;
    my $output;
    Perl::Tidy::perltidy(
        argv        => "-npro -nmem $argv",
        source      => \$source,
        destination => \$output,
    );
    return $output;
}

foreach my $case (@cases) {
    my ( $argv, $source, $expect ) = @{$case};
    my $output = run_perltidy( $source, $argv );
    is( $output,                        $expect, "$argv: line length" );
    is( run_perltidy( $output, $argv ), $output, "$argv: stable" );
}
