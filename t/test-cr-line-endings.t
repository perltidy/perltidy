# Test that input with CR line endings is formatted as the same input with LF
# line endings: the empty lines at the end were lost, a file ending with a
# LF got an extra empty line, and a single line followed by empty lines was
# not converted.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @sources = (
    [ 'final empty line',           "my \$x = 1;\nprint \$x;\n\n" ],
    [ 'final empty lines',          "my \$x = 1;\nprint \$x;\n\n\n\n" ],
    [ 'inner empty lines',          "my \$x = 1;\n\n\n\nprint \$x;\n" ],
    [ 'no final newline',           "my \$x = 1;\nprint \$x" ],
    [ 'one line, then empty lines', "print 1;\n\n\n" ],
);

plan tests => 2 * @sources + 1;

sub tidy {
    my ( $source, $params ) = @_;
    my $output;
    my $stderr_string;
    Perl::Tidy::perltidy(
        argv        => "-npro -nmem $params",
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
    );
    return $output;
} ## end sub tidy

foreach my $case (@sources) {
    my ( $name, $source_lf ) = @{$case};
    ( my $source_cr = $source_lf ) =~ s/\n/\r/g;
    my $expect_lf = tidy( $source_lf, q{} );
    ( my $expect_cr = $expect_lf ) =~ s/\n/\r/g;
    is( tidy( $source_cr, '-ple' ), $expect_cr, "$name: -ple" );
    is( tidy( $source_cr, q{} ),    $expect_lf, "$name: converted to LF" );
}

# CR line endings, except for a final LF
is(
    tidy( "my \$x = 1;\rprint \$x;\n", '-ple' ),
    "my \$x = 1;\rprint \$x;\r",
    'final LF: no extra empty line'
);
