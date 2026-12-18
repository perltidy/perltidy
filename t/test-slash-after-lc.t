# Test that a slash after 'lc', 'uc', 'fc', 'eval' or 'eof' starts a pattern,
# as perl reads it.  It used to be taken for a division, so that spaces were
# added inside the pattern: 'lc /2/ + 1' became 'lc / 2 / +1', which uses
# another pattern.  The defined-or operator after 'shift' is still recognized.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
my $x = lc /2/ + 1;
my $y = uc /a b/x ? 1 : 0;
my $z = eval /2/;
my $e = eof /2/;
my $s = shift // 1;
my $d = lc($x) / 2;
EOS

# This input is already tidy, so it must not change.
my $expect = $source;

plan tests => 2;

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
    is( $output, $expect, "slash after lc, run $run" );
    $source = $output;
}
