# Test that no space or line break is put after the sign in 'print $fh -$x':
# perl would then read 'print $fh - $x', which prints $fh minus $x instead
# of printing -$x to $fh.  A second run must not change the output either.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'spaces wanted after unary signs',
        params => ['-wrs=m p'],
        source => <<'EOS',
print $fh -$x;
print $fh +$y;
my @s = sort $by -$x, 2, 1;
print $fh - $x;
my $z = -$x;
EOS
        expect => <<'EOS',
print $fh -$x;
print $fh +$y;
my @s = sort $by -$x, 2, 1;
print $fh - $x;
my $z = - $x;
EOS
    },
    {
        name   => 'line too long',
        params => ['-l=40'],
        source => <<'EOS',
if ($ok) {
    print $output_file_handle_for_the_report
      -$adjustment_of_the_current_balance_value;
}
EOS
        expect => <<'EOS',
if ($ok) {
    print $output_file_handle_for_the_report
      -$adjustment_of_the_current_balance_value;
}
EOS
    },
);

plan tests => 2 * @cases;

sub tidy {
    my ( $source, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output;
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my $first  = tidy( $case->{source}, @params );
    my $second = tidy( $first,          @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $first,          "$case->{name}: second run" );
}
