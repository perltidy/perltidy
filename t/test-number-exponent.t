# Test numbers with underscores in their exponent, such as '1e+1_0', which
# perl accepts.  They must stay in one piece: '1e+1 _0' is a syntax error.
# There must also be no warning about an invalid number.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
my @n = (1e+1_0,1.5e-1_0,1E-1_000,-1e-0_1,1e1_0,1_2.3_4e1_0);
my @r = 1..1e+0_1;
my %h = (1e+0_1=>2);
EOS

my $expect = <<'EOS';
my @n = ( 1e+1_0, 1.5e-1_0, 1E-1_000, -1e-0_1, 1e1_0, 1_2.3_4e1_0 );
my @r = 1 .. 1e+0_1;
my %h = ( 1e+0_1 => 2 );
EOS

plan tests => 4;

foreach my $run ( 1, 2 ) {
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => ['-npro'],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    is( $output, $expect, "exponent with underscores, run $run" );
    my $warnings = defined($errorfile_string) ? $errorfile_string : q{};
    is( $warnings, q{}, "no warning, run $run" );
    $source = $output;
}
