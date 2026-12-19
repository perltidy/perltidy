# Test that the code after a package BLOCK is in the enclosing package for
# --warn-mismatched-args (-wma), also after the last package statement of
# the file, as in
#    sub g ( $x, $y ) { ... }
#    package C { ... }
#    g( 1, 2, 3 );    # calls main::g
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 2;

sub get_report {
    my ($source) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', '-wma' ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );

    # Keep the lines of the reports
    if ( !defined($errorfile_string) ) { $errorfile_string = q{} }
    my @lines = grep { /^\d+:/ } split /\n/, $errorfile_string;
    return join( q{}, map { "$_\n" } @lines );
}

my $source = <<'EOS';
sub g ( $x, $y ) { return $x }
package C { sub m1 { return 1 } }
g( 1, 2, 3 );
EOS

my $expect = <<'EOS';
1:o:g:2:3:3: excess args passed at line 3
EOS

is( get_report($source), $expect, 'call after a package block' );

$source = <<'EOS';
package A;
sub g ( $x, $y ) { return $x }
package C { sub g ($x) { return $x } }
g( 1, 2, 3 );
EOS

$expect = <<'EOS';
2:o:g:2:3:3: excess args passed at line 4
EOS

is( get_report($source), $expect, 'call checked against the right sub' );
