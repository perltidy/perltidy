# Test that --indent-only keeps the trailing whitespace of a line which ends
# inside a multi-line quote, since it belongs to the quote, and still removes
# it after code.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

# Each line ends with a '|', removed below, so that its trailing whitespace
# is visible here and kept by editors
my $source = <<'EOS';
my $s = "abc   |
def";|
my $q = q{x	|
y};   |
$text =~ s{a  |
}{b};|
if ($x) {|
my @w = qw(a b   |
c);|
}|
EOS

my $expect = <<'EOS';
my $s = "abc   |
def";|
my $q = q{x	|
y};|
$text =~ s{a  |
}{b};|
if ($x) {|
    my @w = qw(a b   |
      c);|
}|
EOS

$source =~ s/\|$//mg;
$expect =~ s/\|$//mg;

plan tests => 2;

sub tidy {
    my ($input) = @_;
    my $output;
    my $stderr_string;
    Perl::Tidy::perltidy(
        argv        => '-npro -io',
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
    );
    return $output;
} ## end sub tidy

my $output = tidy($source);
is( $output,       $expect, 'trailing whitespace kept inside quotes' );
is( tidy($output), $output, 'second run' );
