# Test that a long ternary with '//' in a branch is broken like one with
# '||', in one run: '//' was missing from the bias tokens, so a first run
# broke the ternary but not after the '=', and a second run did.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 4;

sub run_perltidy {
    my ($source) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => '-npro',
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output;
}

foreach my $op ( '||', '//' ) {
    my $tail   = q{$callers_bitmask[0] } . $op . q{ $DEFAULT_VALUE_XX : 0;};
    my $source = q{my $callers_bitmask = @callers_bitmask ? } . "$tail\n";
    my $expect =
      "my \$callers_bitmask =\n" . q{  @callers_bitmask ? } . "$tail\n";

    my $output = run_perltidy($source);
    is( $output, $expect, "'$op' in a ternary: break after the '='" );
    is( run_perltidy($output), $expect, "'$op': a second run changes nothing" );
}
