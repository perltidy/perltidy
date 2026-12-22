# Test that 'class NAME :ATTRIBUTES BLOCK' is seen as a BLOCK form, so that
# the code after it is in the enclosing package.  Only a VERSION was skipped
# before looking for the brace, so the code after such a class stayed in it
# until the next package statement, and --warn-mismatched-args (-wma), which
# matches calls and subs by package and name, did not check the calls to
# the subs of the enclosing package.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 1;

my $source = <<'EOS';
use v5.38;
use experimental 'class';
sub helper { my ($x) = @_; return $x }
class Wye :isa(Zed) {
    method m { return 1 }
}
my $r = helper( 1, 2 );
class Vee 1.0 :isa(Wye) {
    method n { return 1 }
}
my $s = helper( 1, 2, 3 );
EOS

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

# Keep the lines of the report
if ( !defined($errorfile_string) ) { $errorfile_string = q{} }
my @lines = grep { /^\d+:/ } split /\n/, $errorfile_string;

my $expect = <<'EOS';
3:o:helper:1:2:3: excess args passed at 2 of 2 calls (lines 7,11)
EOS

is( join( q{}, map { "$_\n" } @lines ), $expect, '-wma: calls checked' );
