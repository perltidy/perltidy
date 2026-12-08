# Test that the messages about the lines of a --line-range-tidy range give
# the numbers of these lines in the file, not in the range: the errors of
# the tokenizer and the warnings of the formatter.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 2;

sub run_perltidy {
    my ( $source, @args ) = @_;

    # Return the lines of the error output which give a line number
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @args ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    my @lines = grep { /^\d+:|\bline \d+/ } split /\n/, $errorfile_string;
    return join( q{}, map { "$_\n" } @lines );
} ## end sub run_perltidy

# Lines 4 to 7 have a syntax error
my $source = <<'EOS';
use strict;
my $a = 1;
my $b = 2;
sub f {
    my $x = shift;
    return (1,
}
print "end\n";
EOS

my $expect = <<'EOS';
4: sub f {
6: return (1,
7: }
Found 1 extra '(' between '{' on line 4 and '}' on line 7
    The most recent un-matched '(' is on line 6
7: final indentation level: 1
The most recent un-matched '(' is on line 6 .. did not find its closing ')'
6: return (1,
7: To save a full .LOG file rerun with -g
EOS

is( run_perltidy( $source, '-lrt=4:7' ),
    $expect, '-lrt: line numbers of tokenizer errors' );

# Lines 3 to 8 have issues for -wvt, -wcp and -wme
$source = <<'EOS';
# a comment
# another comment
sub f {
    my $x = shift;
    my $u;
    if ( $x > 1 ) { $x-- } elsif ( $x < 0 ) { $x++ }
    return defined $x;
}
EOS

$expect = <<'EOS';
5:u: my $u
7:defined $x: no call parens
6: No else block (use -ame to add one)
EOS

is( run_perltidy( $source, '-lrt=3:8', '-wvt=u', '-wcp=defined', '-wme' ),
    $expect, '-lrt: line numbers of formatter warnings' );
