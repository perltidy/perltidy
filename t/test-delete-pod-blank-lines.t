# Test the blank lines left where -dp deletes pod.  A blank line is forced
# after an =cut, which podchecker requires, and it was also written when the
# pod was deleted: with a blank line before the pod, the output had two blank
# lines in a row, and with -kbl=0 it kept a blank line.  A second run then
# removed one, so the output was not stable.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $pod    = "=head1 X\n\ntext\n\n=cut\n";
my %source = (
    'pod between blank lines' => "print 1;\n\n${pod}\nprint 2;\n",
    'pod between code lines'  => "print 1;\n${pod}print 2;\n",
);
my $one_blank = "print 1;\n\nprint 2;\n";
my $no_blank  = "print 1;\nprint 2;\n";

my @cases = (
    [ 'pod between blank lines', '-dp',        $one_blank ],
    [ 'pod between blank lines', '-dp -kbl=0', $no_blank ],
    [ 'pod between code lines',  '-dp',        $no_blank ],
    [ 'pod between code lines',  '-dp -kbl=0', $no_blank ],

    # without -dp, blank lines are still added before and after the pod
    [ 'pod between code lines', q{}, $source{'pod between blank lines'} ],
);

plan tests => 2 * @cases;

sub tidy {
    my ( $input, $args ) = @_;
    my ( $output, $stderr_string );
    my $err = Perl::Tidy::perltidy(
        argv        => "-npro -nmem $args",
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
    );
    die "perltidy failed with '$args': $stderr_string\n" if ($err);
    return $output;
} ## end sub tidy

foreach my $case (@cases) {
    my ( $name, $args, $expect ) = @{$case};
    my $output = tidy( $source{$name}, $args );
    is( $output, $expect, "$name, '$args'" );

    # a second run must not change the output
    is( tidy( $output, $args ), $output, "$name, '$args': second run" );
}
